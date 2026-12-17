%% Copyright Amazon.com, Inc. or its affiliates. All Rights Reserved.
%% SPDX-License-Identifier: Apache-2.0
%% vim:ft=erlang:
%% -*- mode: erlang; -*-

%% Holds `aws_node_health_sup` as a temporary child, started by
%% `aws_node_health_restarter`, so that when node health exhausts its own
%% restart intensity it is restarted after a growing delay instead of using up
%% the restart intensity of `aws_sup`.
-module(aws_node_health_sup_sup).

-behaviour(supervisor).

-export([start_link/0, start_link/1, start_node_health_sup/0, init/1]).

start_link() ->
    start_link(#{}).

-spec start_link(aws_node_health_restarter:opts()) -> supervisor:startlink_ret().
start_link(Opts) ->
    supervisor:start_link({local, ?MODULE}, ?MODULE, Opts).

-spec start_node_health_sup() -> supervisor:startchild_ret().
start_node_health_sup() ->
    supervisor:start_child(?MODULE, #{
        id => aws_node_health_sup,
        start => {aws_node_health_sup, start_link, []},
        restart => temporary,
        shutdown => infinity,
        type => supervisor,
        modules => [aws_node_health_sup]
    }).

init(Opts) ->
    SupFlags = #{
        strategy => one_for_one,
        intensity => 5,
        period => 10
    },
    Restarter = #{
        id => aws_node_health_restarter,
        start => {aws_node_health_restarter, start_link, [Opts]},
        restart => permanent,
        shutdown => 5_000,
        type => worker,
        modules => [aws_node_health_restarter]
    },
    {ok, {SupFlags, [Restarter]}}.
