%% Copyright Amazon.com, Inc. or its affiliates. All Rights Reserved.
%% SPDX-License-Identifier: Apache-2.0
%% vim:ft=erlang:
%% -*- mode: erlang; -*-

%% Starts `aws_node_health_sup` under `aws_node_health_sup_sup` and starts it
%% again whenever it stops. The delay starts at `initial_delay_ms` and doubles
%% up to `max_delay_ms`, and goes back to `initial_delay_ms` once node health has
%% stayed up for `max_delay_ms`.
-module(aws_node_health_restarter).

-behaviour(gen_server).

-include("aws.hrl").

-export([start_link/1]).
-export([init/1, handle_continue/2, handle_call/3, handle_cast/2, handle_info/2]).

-export_type([opts/0]).

-type opts() :: #{initial_delay_ms => pos_integer(), max_delay_ms => pos_integer()}.

-define(INITIAL_DELAY_MS, 1_000).
-define(MAX_DELAY_MS, 300_000).

-record(state, {
    initial :: pos_integer(),
    max :: pos_integer(),
    delay :: pos_integer(),
    monitor :: reference() | undefined,
    started_at :: integer() | undefined,
    stopped = undefined :: term()
}).

-spec start_link(opts()) -> gen_server:start_ret().
start_link(Opts) ->
    gen_server:start_link({local, ?MODULE}, ?MODULE, Opts, []).

init(Opts) ->
    Initial = maps:get(initial_delay_ms, Opts, ?INITIAL_DELAY_MS),
    Max = maps:get(max_delay_ms, Opts, ?MAX_DELAY_MS),
    {ok, #state{initial = Initial, max = Max, delay = Initial}, {continue, start}}.

handle_continue(start, State) ->
    {noreply, start(State)}.

handle_call(_Request, _From, State) ->
    {reply, {error, unknown_request}, State}.

handle_cast(_Request, State) ->
    {noreply, State}.

handle_info({'DOWN', Ref, process, _Pid, Reason}, #state{monitor = Ref} = State) ->
    Up = erlang:monotonic_time(millisecond) - State#state.started_at,
    Delay =
        case Up >= State#state.max of
            true -> State#state.initial;
            false -> State#state.delay
        end,
    {noreply, schedule(State#state{delay = Delay, monitor = undefined, stopped = Reason})};
handle_info(restart, State) ->
    %% Logged here rather than on `DOWN`, because an orderly stop of the plugin
    %% stops `aws_node_health_sup` first and this process right after.
    ?AWS_LOG_WARNING("node_health: restarting after it stopped with reason ~ts", [
        aws_log:format_term(State#state.stopped)
    ]),
    {noreply, start(State)};
handle_info(_Info, State) ->
    {noreply, State}.

start(State) ->
    case aws_node_health_sup_sup:start_node_health_sup() of
        {ok, Pid} ->
            monitored(Pid, State);
        {error, {already_started, Pid}} ->
            monitored(Pid, State);
        {error, Reason} ->
            schedule(State#state{stopped = {failed_to_start, Reason}})
    end.

monitored(Pid, State) ->
    State#state{
        monitor = erlang:monitor(process, Pid),
        started_at = erlang:monotonic_time(millisecond)
    }.

schedule(#state{delay = Delay, max = Max} = State) ->
    _ = erlang:send_after(Delay, self(), restart),
    State#state{delay = min(2 * Delay, Max)}.
