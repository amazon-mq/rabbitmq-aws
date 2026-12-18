%% Copyright Amazon.com, Inc. or its affiliates. All Rights Reserved.
%% SPDX-License-Identifier: Apache-2.0
%% vim:ft=erlang:
%% -*- mode: erlang; -*-

%% End-to-end CT suite for the node-health feature on a REAL broker node.
%%
%% The eunit suites cover the pure scorer, the worker gen_server, and the
%% metric sample builders in isolation. This suite adds the integration layer
%% those cannot: it boots an actual broker with the plugin, lets aws_sup start
%% the worker and register the Prometheus collector from configuration, and
%% then verifies the wiring end to end -- the toggle, the live collector
%% rendering the (aws-namespaced) metric families through prometheus, and the
%% worker's verdict driven through its public API.
%%
%% node-health is a cluster feature, but a single node cannot exercise cross-
%% node attribution on its own. Rather than stand up a multi-node cluster (no
%% other suite here does, and real per-node faults are not reproducible in CT),
%% the verdict paths are driven deterministically by casting synthetic peer
%% rows into the running worker and calling refresh/0. The worker only scores
%% rows from cluster members, so those cases run against a worker whose
%% `peers_fun` lists the synthetic observers. The feature is booted with
%% window = 1, confirm_ticks = 1 and clear_ticks = 1 so a single injected
%% snapshot decides the verdict. `stale_ticks` is 3 so one periodic tick between
%% the casts and the checked refresh/0 cannot prune the injected rows, even in
%% a case that runs an extra cycle itself, and each case starts with four
%% cycles that prune the rows of the case before.
-module(aws_node_health_SUITE).

-include_lib("common_test/include/ct.hrl").
-include_lib("eunit/include/eunit.hrl").

-compile(export_all).
-compile(nowarn_export_all).

%% Synthetic peer/observer node names used to build injected matrices. They are
%% never real nodes -- only data keys the scorer reasons over.
-define(FAULTY, fake(nh_faulty)).
-define(OBS_A, fake(nh_a)).
-define(OBS_B, fake(nh_b)).
-define(OBS_C, fake(nh_c)).
-define(FAKE_MEMBERS_CASES, [
    injected_suspect_via_p2, injected_cluster_wide, renamed_families_render
]).

%%====================================================================
%% CT callbacks
%%====================================================================

all() ->
    [
        {group, feature_enabled},
        {group, feature_disabled}
    ].

groups() ->
    [
        {feature_enabled, [], [
            worker_and_collector_running,
            baseline_clean,
            injected_suspect_via_p2,
            injected_cluster_wide,
            renamed_families_render,
            worker_crash_loop_leaves_aws_sup_running
        ]},
        {feature_disabled, [], [
            disabled_no_worker_no_metrics
        ]}
    ].

init_per_suite(Config) ->
    rabbit_ct_helpers:log_environment(),
    Config.

end_per_suite(Config) ->
    Config.

init_per_group(feature_enabled, Config) ->
    Config1 = setup_broker(Config, [
        {node_health_enabled, true},
        {node_health_window, 1},
        {node_health_stale_ticks, 3},
        {node_health_confirm_ticks, 1},
        {node_health_clear_ticks, 1},
        {node_health_interval_ms, 60000}
    ]),
    case Config1 of
        {skip, _} = Skip ->
            Skip;
        _ ->
            ok = rabbit_ct_broker_helpers:add_code_path_to_all_nodes(Config1, ?MODULE),
            Config1
    end;
init_per_group(feature_disabled, Config) ->
    setup_broker(Config, [{node_health_enabled, false}]).

end_per_group(_Group, Config) ->
    rabbit_ct_helpers:run_teardown_steps(
        Config,
        rabbit_ct_broker_helpers:teardown_steps()
    ).

init_per_testcase(TC, Config) ->
    rabbit_ct_helpers:testcase_started(Config, TC),
    case rpc(Config, erlang, whereis, [aws_node_health_worker]) of
        undefined -> ok;
        _ -> [refresh(Config) || _ <- lists:seq(1, 4)]
    end,
    case lists:member(TC, ?FAKE_MEMBERS_CASES) of
        true ->
            Members = [?FAULTY, ?OBS_A, ?OBS_B, ?OBS_C],
            ok = rpc(Config, ?MODULE, start_worker_with_members, [Members]);
        false ->
            ok
    end,
    Config.

end_per_testcase(TC, Config) ->
    case lists:member(TC, ?FAKE_MEMBERS_CASES) of
        true -> ok = rpc(Config, ?MODULE, restore_supervised_worker, []);
        false -> ok
    end,
    rabbit_ct_helpers:testcase_finished(Config, TC),
    Config.

setup_broker(Config0, ExtraEnv) ->
    Config1 = rabbit_ct_helpers:set_config(Config0, [{rmq_nodename_suffix, ?MODULE}]),
    Config2 = rabbit_ct_helpers:merge_app_env(Config1, {aws, ExtraEnv}),
    rabbit_ct_helpers:run_setup_steps(
        Config2,
        rabbit_ct_broker_helpers:setup_steps()
    ).

%%====================================================================
%% feature_enabled
%%====================================================================

%% The toggle brings the worker and the collector online.
worker_and_collector_running(Config) ->
    ?assertNotEqual(undefined, rpc(Config, erlang, whereis, [aws_node_health_worker])),
    Collectors = rpc(Config, prometheus_registry, collectors, [default]),
    ?assert(lists:member(aws_node_health_metrics, Collectors)).

%% A healthy node (no peers, empty own row) yields a clean verdict.
baseline_clean(Config) ->
    #{verdict := Verdict} = refresh(Config),
    ?assertEqual(clean, Verdict).

%% Two independent observers seeing one node extreme -> that node is the
%% attributed suspect (P2: extreme for the whole window and dominating).
injected_suspect_via_p2(Config) ->
    cast_faulty_rows(Config),
    %% A cycle between the casts and the checked `refresh/0` must not prune
    %% the rows.
    _ = refresh(Config),
    #{verdict := Verdict, scores := Scores} = refresh(Config),
    ?assertEqual({suspect, ?FAULTY}, Verdict),
    ?assertEqual(1, maps:get(suspected, maps:get(?FAULTY, Scores))).

%% Every node elevated and bidirectional with none dominating -> the symmetric
%% condition is reported cluster-wide and no single node is blamed.
injected_cluster_wide(Config) ->
    cast_row(Config, ?OBS_A, #{?OBS_B => 0.9, ?OBS_C => 0.9}),
    cast_row(Config, ?OBS_B, #{?OBS_A => 0.9, ?OBS_C => 0.9}),
    cast_row(Config, ?OBS_C, #{?OBS_A => 0.9, ?OBS_B => 0.9}),
    #{verdict := Verdict} = refresh(Config),
    ?assertEqual(cluster_wide, Verdict).

%% The live collector renders exactly the aws-namespaced family names through
%% the real prometheus text format, and none of the pre-rename names.
renamed_families_render(Config) ->
    %% Drive a suspect first so the suspected/confidence families carry samples.
    cast_faulty_rows(Config),
    _ = refresh(Config),
    Text = iolist_to_binary(rpc(Config, prometheus_text_format, format, [])),
    [
        ?assertNotEqual(nomatch, binary:match(Text, N))
     || N <- [
            <<"rabbitmq_aws_node_health_peer_down_probability">>,
            <<"rabbitmq_aws_node_health_peer_down_suspected">>,
            <<"rabbitmq_aws_node_health_peer_down_confidence">>,
            <<"rabbitmq_aws_node_health_cluster_congested">>
        ]
    ],
    [
        ?assertEqual(nomatch, binary:match(Text, N))
     || N <- [
            <<"rabbitmq_peer_down_probability">>,
            <<"rabbitmq_peer_down_suspected">>,
            <<"rabbitmq_peer_down_confidence">>,
            <<"rabbitmq_cluster_congested">>
        ]
    ].

%% A crash-looping worker takes only node health offline, and node health comes
%% back after the restart delay.
worker_crash_loop_leaves_aws_sup_running(Config) ->
    AwsSup = rpc(Config, erlang, whereis, [aws_sup]),
    ?assert(is_pid(AwsSup)),
    kill_worker_for(Config, 10_000),
    ?assertEqual(AwsSup, rpc(Config, erlang, whereis, [aws_sup])),
    ?assert(wait_for_worker(Config, 30_000)).

kill_worker_for(Config, Ms) when Ms > 0 ->
    case rpc(Config, erlang, whereis, [aws_node_health_worker]) of
        Pid when is_pid(Pid) -> rpc(Config, erlang, exit, [Pid, kill]);
        undefined -> ok
    end,
    timer:sleep(200),
    kill_worker_for(Config, Ms - 200);
kill_worker_for(_Config, _Ms) ->
    ok.

wait_for_worker(Config, Ms) when Ms > 0 ->
    case rpc(Config, erlang, whereis, [aws_node_health_worker]) of
        Pid when is_pid(Pid) ->
            true;
        undefined ->
            timer:sleep(100),
            wait_for_worker(Config, Ms - 100)
    end;
wait_for_worker(_Config, _Ms) ->
    false.

%%====================================================================
%% feature_disabled
%%====================================================================

%% With the toggle off, the worker is not started and no node-health metric
%% families are rendered. (The collector module may still be discoverable in the
%% registry, but with the worker down collect_mf/2 reports unavailable and emits
%% nothing, so none of the aws-namespaced families appear in a scrape -- that is
%% the observable that matters.)
disabled_no_worker_no_metrics(Config) ->
    ?assertEqual(undefined, rpc(Config, erlang, whereis, [aws_node_health_worker])),
    Text = iolist_to_binary(rpc(Config, prometheus_text_format, format, [])),
    ?assertEqual(nomatch, binary:match(Text, <<"rabbitmq_aws_node_health_">>)).

%%====================================================================
%% Helpers (run against node 0)
%%====================================================================

rpc(Config, M, F, A) ->
    rabbit_ct_broker_helpers:rpc(Config, 0, M, F, A).

%% The synthetic nodes are on the CT node's host, so a gossip send to one fails
%% at once.
fake(Name) ->
    [_, Host] = string:split(atom_to_list(node()), "@"),
    list_to_atom(atom_to_list(Name) ++ "@" ++ Host).

%% Runs on the broker: replaces the supervised worker with one whose members
%% are the synthetic nodes.
start_worker_with_members(Members) ->
    ok = supervisor:terminate_child(aws_node_health_sup, aws_node_health_worker),
    {ok, Pid} = aws_node_health_worker:start_link(#{peers_fun => fun() -> Members end}),
    unlink(Pid),
    ok.

restore_supervised_worker() ->
    ok = gen_server:stop(aws_node_health_worker),
    {ok, _} = supervisor:restart_child(aws_node_health_sup, aws_node_health_worker),
    ok.

%% Record a synthetic observer row in the running worker. The cast is queued
%% before the subsequent refresh call in the worker's mailbox, so the row is in
%% place when refresh/0 runs its cycle.
cast_row(Config, Observer, View) ->
    ok = rpc(Config, gen_server, cast, [aws_node_health_worker, {peer_row, Observer, View}]).

%% The observers also report the broker, whose score would otherwise be unknown.
cast_faulty_rows(Config) ->
    Broker = rabbit_ct_broker_helpers:get_node_config(Config, 0, nodename),
    cast_row(Config, ?OBS_A, #{Broker => 0.0, ?OBS_B => 0.0, ?FAULTY => 1.0}),
    cast_row(Config, ?OBS_B, #{Broker => 0.0, ?OBS_A => 0.0, ?FAULTY => 1.0}).

refresh(Config) ->
    rpc(Config, aws_node_health_worker, refresh, []).
