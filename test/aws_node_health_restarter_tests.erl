%% Copyright Amazon.com, Inc. or its affiliates. All Rights Reserved.
%% SPDX-License-Identifier: Apache-2.0
%% vim:ft=erlang:
%% -*- mode: erlang; -*-

-module(aws_node_health_restarter_tests).

-include_lib("eunit/include/eunit.hrl").

-define(INITIAL, 100).
-define(MAX, 800).

with_sup_sup(Body) ->
    {ok, Sup} = aws_node_health_sup_sup:start_link(#{
        initial_delay_ms => ?INITIAL, max_delay_ms => ?MAX
    }),
    unlink(Sup),
    try
        Body(Sup)
    after
        Ref = erlang:monitor(process, Sup),
        exit(Sup, shutdown),
        receive
            {'DOWN', Ref, process, Sup, _} -> ok
        end
    end.

%% Kills the worker until `aws_node_health_sup` exceeds its intensity, then
%% returns the time from the last kill until a new worker is registered.
crash_loop_restart_ms() ->
    NodeHealthSup = wait_for(aws_node_health_sup, undefined),
    Ref = erlang:monitor(process, NodeHealthSup),
    LastKill = crash_loop(Ref, undefined, undefined),
    _ = wait_for(aws_node_health_worker, undefined),
    erlang:monotonic_time(millisecond) - LastKill.

crash_loop(Ref, Previous, LastKill) ->
    receive
        {'DOWN', Ref, process, _, _} -> LastKill
    after 0 ->
        case whereis(aws_node_health_worker) of
            Pid when is_pid(Pid), Pid =/= Previous ->
                Now = erlang:monotonic_time(millisecond),
                exit(Pid, kill),
                crash_loop(Ref, Pid, Now);
            _ ->
                timer:sleep(1),
                crash_loop(Ref, Previous, LastKill)
        end
    end.

wait_for(Name, Previous) ->
    wait_for(Name, Previous, 5_000).

wait_for(Name, Previous, Ms) when Ms > 0 ->
    case whereis(Name) of
        Pid when is_pid(Pid), Pid =/= Previous ->
            Pid;
        _ ->
            timer:sleep(5),
            wait_for(Name, Previous, Ms - 5)
    end;
wait_for(Name, _Previous, _Ms) ->
    error({timed_out_waiting_for, Name}).

crash_loop_restarts_node_health_test() ->
    with_sup_sup(fun(Sup) ->
        Ms = crash_loop_restart_ms(),
        ?assert(Ms >= ?INITIAL),
        ?assert(is_process_alive(Sup))
    end).

restart_delay_grows_and_is_capped_test() ->
    with_sup_sup(fun(_Sup) ->
        [Ms1, Ms2, Ms3, Ms4, Ms5] = [crash_loop_restart_ms() || _ <- lists:seq(1, 5)],
        ?assert(Ms1 >= 100),
        ?assert(Ms2 >= 200),
        ?assert(Ms3 >= 400),
        ?assert(Ms4 >= 800),
        ?assert(Ms5 >= 800 andalso Ms5 < 1_600)
    end).

restart_delay_resets_after_a_stable_period_test() ->
    with_sup_sup(fun(_Sup) ->
        [_, _, _] = [crash_loop_restart_ms() || _ <- lists:seq(1, 3)],
        timer:sleep(?MAX),
        Ms = crash_loop_restart_ms(),
        ?assert(Ms >= ?INITIAL andalso Ms < 4 * ?INITIAL)
    end).

restarter_restart_keeps_node_health_running_test() ->
    with_sup_sup(fun(_Sup) ->
        NodeHealthSup = wait_for(aws_node_health_sup, undefined),
        Restarter = whereis(aws_node_health_restarter),
        exit(Restarter, kill),
        _ = wait_for(aws_node_health_restarter, Restarter),
        ?assertEqual(NodeHealthSup, whereis(aws_node_health_sup)),
        ?assert(crash_loop_restart_ms() >= ?INITIAL)
    end).
