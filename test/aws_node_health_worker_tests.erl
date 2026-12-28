%% Copyright Amazon.com, Inc. or its affiliates. All Rights Reserved.
%% SPDX-License-Identifier: Apache-2.0
%% vim:ft=erlang:
%% -*- mode: erlang; -*-

-module(aws_node_health_worker_tests).

-include_lib("eunit/include/eunit.hrl").

%%--------------------------------------------------------------------
%% Pure helpers
%%--------------------------------------------------------------------

record_row_overwrites_with_latest_tick_test() ->
    R1 = aws_node_health_worker:record_row(#{}, rmq1, #{rmq0 => 1.0}, 5),
    ?assertEqual({5, #{rmq0 => 1.0}}, maps:get(rmq1, R1)),
    R2 = aws_node_health_worker:record_row(R1, rmq1, #{rmq0 => 0.5}, 7),
    ?assertEqual({7, #{rmq0 => 0.5}}, maps:get(rmq1, R2)).

strip_ticks_yields_observer_views_test() ->
    %% strip_ticks drops the record-tick, leaving observer -> view. Staleness
    %% filtering is prune_stale_rows/3's job (tested below); the cycle prunes
    %% first, then strips the pruned map.
    Rows = #{
        rmq0 => {10, #{rmq1 => 0.0, rmq2 => 0.0}},
        rmq1 => {10, #{rmq0 => 1.0, rmq2 => 0.0}}
    },
    Snapshot = aws_node_health_worker:strip_ticks(Rows),
    ?assertEqual([rmq0, rmq1], lists:sort(maps:keys(Snapshot))),
    ?assertEqual(#{rmq1 => 0.0, rmq2 => 0.0}, maps:get(rmq0, Snapshot)),
    ?assertEqual(#{rmq0 => 1.0, rmq2 => 0.0}, maps:get(rmq1, Snapshot)).

prune_stale_rows_drops_stale_entries_test() ->
    Rows = #{
        rmq0 => {10, #{rmq1 => 0.0, rmq2 => 0.0}},
        rmq1 => {10, #{rmq0 => 1.0, rmq2 => 0.0}},
        %% last refreshed at tick 3; at tick 12 with stale_ticks 5 this is dropped
        rmq2 => {3, #{rmq0 => 1.0, rmq1 => 0.0}}
    },
    Pruned = aws_node_health_worker:prune_stale_rows(Rows, 12, 5),
    ?assertEqual([rmq0, rmq1], lists:sort(maps:keys(Pruned))).

valid_row_accepts_numeric_and_rejects_others_test() ->
    ?assert(aws_node_health_worker:valid_row(#{})),
    ?assert(aws_node_health_worker:valid_row(#{rmq0 => 0.5, rmq1 => 1})),
    %% One non-number invalidates the row (would otherwise crash median/1).
    ?assertNot(aws_node_health_worker:valid_row(#{rmq0 => 0.5, rmq1 => busy})),
    ?assertNot(aws_node_health_worker:valid_row(#{rmq0 => <<"0.5">>})).

%% valid_row rejects values outside [0,1] and non-node (non-atom) keys, so a
%% version-skewed or buggy peer cannot inflate a median past the thresholds or
%% inject a phantom node into the scores.
valid_row_rejects_out_of_range_and_bad_keys_test() ->
    %% Out-of-range values invalidate the row.
    ?assertNot(aws_node_health_worker:valid_row(#{rmq0 => 1.5})),
    ?assertNot(aws_node_health_worker:valid_row(#{rmq0 => -0.1})),
    %% The boundary values are accepted.
    ?assert(aws_node_health_worker:valid_row(#{rmq0 => 0.0, rmq1 => 1.0})),
    %% Non-atom keys invalidate the row.
    ?assertNot(aws_node_health_worker:valid_row(#{<<"rmq0">> => 0.5})),
    ?assertNot(aws_node_health_worker:valid_row(#{{rmq, 0} => 0.5})).

note_arrival_weights_a_stall_by_how_late_it_is_test() ->
    Note = fun(From, Now, {A, S}) ->
        aws_node_health_worker:note_arrival(From, Now, 2000, A, S)
    end,
    S1 = Note(b, 1000, {#{}, #{}}),
    S2 = Note(b, 3000, S1),
    S3 = Note(b, 5001, S2),
    S4 = Note(b, 11001, S3),
    S5 = Note(c, 12000, S4),
    ?assertEqual({#{b => {1000, 2000}}, #{}}, S1),
    ?assertEqual({#{b => {3000, 2000}}, #{}}, S2),
    ?assertEqual({#{b => {5001, 2000}}, #{b => [{5001, 1}]}}, S3),
    ?assertEqual({#{b => {11001, 2000}}, #{b => [{11001, 3}, {5001, 1}]}}, S4),
    ?assertEqual(
        {#{b => {11001, 2000}, c => {12000, 2000}}, #{b => [{11001, 3}, {5001, 1}]}}, S5
    ).

own_stall_row_counts_stalls_in_the_window_test() ->
    Arrivals = #{b => {50000, 2000}, c => {44000, 2000}, d => {49500, 2000}},
    Stalls = #{b => [{49000, 2}, {4000, 1}], c => [{30000, 1}]},
    ?assertEqual(
        {#{b => 2, c => 4, d => 0}, Arrivals, #{b => [{49000, 2}], c => [{30000, 1}]}},
        aws_node_health_worker:own_stall_row(50000, 45000, Arrivals, Stalls)
    ).

%% A peer that stops sending stall counts but stays a member, such as one
%% rolled back to a version without them, stalls only for the window.
own_stall_row_drops_a_peer_silent_for_the_window_test() ->
    Arrivals = #{b => {4000, 2000}, c => {49000, 2000}},
    ?assertEqual(
        {#{c => 0}, #{c => {49000, 2000}}, #{}},
        aws_node_health_worker:own_stall_row(50000, 45000, Arrivals, #{})
    ).

nodedown_forgets_the_peer_arrivals_test() ->
    Pid = stall_worker(3600000),
    try
        gen_server:cast(aws_node_health_worker, {peer_stalls, rmq2, #{}, 1}),
        timer:sleep(300),
        gen_server:cast(aws_node_health_worker, {peer_stalls, rmq2, #{}, 1}),
        _ = sys:get_state(Pid),
        ?assertMatch(#{rmq2 := _}, element(29, sys:get_state(Pid))),
        ?assertMatch(#{rmq2 := _}, element(30, sys:get_state(Pid))),
        Pid ! {nodedown, rmq2},
        ?assertEqual(#{}, element(29, sys:get_state(Pid))),
        ?assertEqual(#{}, element(30, sys:get_state(Pid)))
    after
        gen_server:stop(Pid)
    end.

valid_stall_row_test() ->
    ?assert(aws_node_health_worker:valid_stall_row(#{b => 0, c => 3})),
    ?assertNot(aws_node_health_worker:valid_stall_row(#{b => -1})),
    ?assertNot(aws_node_health_worker:valid_stall_row(#{b => 0.5})),
    ?assertNot(aws_node_health_worker:valid_stall_row(#{"b" => 1})).

push_window_keeps_most_recent_first_and_trims_test() ->
    Snap = fun(N) -> #{tag => N} end,
    Window = lists:foldl(
        fun(N, Acc) -> aws_node_health_worker:push_window(Acc, Snap(N), 3) end,
        [],
        [1, 2, 3, 4]
    ),
    ?assertEqual([Snap(4), Snap(3), Snap(2)], Window).

%% A present confirmed suspect is published as {suspect, N} with its held
%% confidence, taking precedence over a held cluster_wide.
resolve_published_present_suspect_takes_precedence_test() ->
    Scores = #{
        rmq0 => #{inbound => 0.9, confidence => 0.0, suspected => 0},
        rmq1 => #{inbound => 0.6, confidence => 0.0, suspected => 0}
    },
    Result = aws_node_health_worker:resolve_published(rmq0, 0.8, true, Scores),
    ?assertEqual({suspect, rmq0}, maps:get(verdict, Result)),
    Rmq0 = maps:get(rmq0, maps:get(scores, Result)),
    ?assertEqual(1, maps:get(suspected, Rmq0)),
    ?assertEqual(0.8, maps:get(confidence, Rmq0)).

%%--------------------------------------------------------------------
%% gen_server integration (injected sampler and peers; no real cluster)
%%--------------------------------------------------------------------

worker_config(SampleFun) ->
    #{
        self_node => rmq0,
        peers_fun => fun() -> [rmq1, rmq2] end,
        sample_fun => SampleFun,
        %% window_max = 1 keeps the window always "full" (one snapshot), so the
        %% tests that keep it exercise the gen_server plumbing and the debounce
        %% without the extreme-fraction warmup. `published_results/1` uses the
        %% default window, and the warmup is tested through it.
        window_max => 1,
        stale_ticks => 100,
        %% large so the periodic timer never fires during the test
        interval_ms => 3600000,
        analysis => aws_node_health:default_config()
    }.

with_worker(SampleFun, Body) ->
    {ok, Pid} = aws_node_health_worker:start_link(worker_config(SampleFun)),
    try
        Body()
    after
        gen_server:stop(Pid)
    end.

fresh_worker_is_clean_test() ->
    with_worker(fun() -> #{} end, fun() ->
        {_OwnRow, Latest} = aws_node_health_worker:report(),
        ?assertEqual(#{verdict => clean, scores => #{}}, Latest)
    end).

worker_attributes_single_fault_test() ->
    %% rmq0 is faulty (egress loss): both peers see rmq0 down, rmq0 sees peers
    %% fine, and the peers see each other cleanly.
    SampleFun = fun() -> #{rmq1 => 0.0, rmq2 => 0.0} end,
    with_worker(SampleFun, fun() ->
        gen_server:cast(aws_node_health_worker, {peer_row, rmq1, #{rmq0 => 1.0, rmq2 => 0.0}}),
        gen_server:cast(aws_node_health_worker, {peer_row, rmq2, #{rmq0 => 1.0, rmq1 => 0.0}}),
        _ = aws_node_health_worker:refresh(),
        _ = aws_node_health_worker:refresh(),
        Latest = aws_node_health_worker:refresh(),
        ?assertEqual({suspect, rmq0}, maps:get(verdict, Latest)),
        #{scores := Scores} = Latest,
        ?assertEqual(1, maps:get(suspected, maps:get(rmq0, Scores))),
        ?assertEqual(0, maps:get(suspected, maps:get(rmq1, Scores)))
    end).

worker_stays_clean_when_peers_healthy_test() ->
    SampleFun = fun() -> #{rmq1 => 0.0, rmq2 => 0.0} end,
    with_worker(SampleFun, fun() ->
        gen_server:cast(aws_node_health_worker, {peer_row, rmq1, #{rmq0 => 0.0, rmq2 => 0.0}}),
        gen_server:cast(aws_node_health_worker, {peer_row, rmq2, #{rmq0 => 0.0, rmq1 => 0.0}}),
        Latest = aws_node_health_worker:refresh(),
        ?assertEqual(clean, maps:get(verdict, Latest))
    end).

%% Hysteresis: even with the raw verdict pointing at rmq0 every tick, the
%% published `suspected` must not flip until the suspect has held for
%% confirm_ticks consecutive ticks. Here confirm_ticks=3: ticks 1 and 2 stay
%% clean (armed but not confirmed); tick 3 publishes the suspect.
worker_debounces_suspect_until_confirm_ticks_test() ->
    SampleFun = fun() -> #{rmq1 => 0.0, rmq2 => 0.0} end,
    Cfg = (worker_config(SampleFun))#{confirm_ticks => 3, clear_ticks => 3},
    {ok, Pid} = aws_node_health_worker:start_link(Cfg),
    try
        gen_server:cast(aws_node_health_worker, {peer_row, rmq1, #{rmq0 => 1.0, rmq2 => 0.0}}),
        gen_server:cast(aws_node_health_worker, {peer_row, rmq2, #{rmq0 => 1.0, rmq1 => 0.0}}),
        ?assertEqual(clean, maps:get(verdict, aws_node_health_worker:refresh())),
        ?assertEqual(clean, maps:get(verdict, aws_node_health_worker:refresh())),
        L3 = aws_node_health_worker:refresh(),
        ?assertEqual({suspect, rmq0}, maps:get(verdict, L3)),
        ?assertEqual(1, maps:get(suspected, maps:get(rmq0, maps:get(scores, L3))))
    after
        gen_server:stop(Pid)
    end.

%% Hysteresis for the cluster_wide verdict: uniform congestion (every node sees
%% every peer elevated) must not publish cluster_wide until it has held for
%% confirm_ticks consecutive ticks. With confirm_ticks=3, ticks 1 and 2 stay
%% clean (armed but not confirmed); tick 3 publishes cluster_wide.
worker_debounces_cluster_wide_until_confirm_ticks_test() ->
    SampleFun = fun() -> #{rmq1 => 0.9, rmq2 => 0.9} end,
    Cfg = (worker_config(SampleFun))#{confirm_ticks => 3, clear_ticks => 3},
    {ok, Pid} = aws_node_health_worker:start_link(Cfg),
    try
        gen_server:cast(aws_node_health_worker, {peer_row, rmq1, #{rmq0 => 0.9, rmq2 => 0.9}}),
        gen_server:cast(aws_node_health_worker, {peer_row, rmq2, #{rmq0 => 0.9, rmq1 => 0.9}}),
        ?assertEqual(clean, maps:get(verdict, aws_node_health_worker:refresh())),
        ?assertEqual(clean, maps:get(verdict, aws_node_health_worker:refresh())),
        ?assertEqual(cluster_wide, maps:get(verdict, aws_node_health_worker:refresh()))
    after
        gen_server:stop(Pid)
    end.

%% Once published, cluster_wide must hold until clear_ticks consecutive
%% non-cluster_wide ticks. With clear_ticks=3, the first two healthy ticks after
%% congestion clears still read cluster_wide; the third clears to clean.
worker_holds_cluster_wide_until_clear_ticks_test() ->
    T = ets:new(nh_sampler, [set, public]),
    ets:insert(T, {row, #{rmq1 => 0.9, rmq2 => 0.9}}),
    SampleFun = fun() ->
        [{row, R}] = ets:lookup(T, row),
        R
    end,
    Cfg = (worker_config(SampleFun))#{confirm_ticks => 2, clear_ticks => 3},
    {ok, Pid} = aws_node_health_worker:start_link(Cfg),
    try
        %% Phase 1: uniform congestion -> confirm cluster_wide.
        gen_server:cast(aws_node_health_worker, {peer_row, rmq1, #{rmq0 => 0.9, rmq2 => 0.9}}),
        gen_server:cast(aws_node_health_worker, {peer_row, rmq2, #{rmq0 => 0.9, rmq1 => 0.9}}),
        _ = aws_node_health_worker:refresh(),
        ?assertEqual(cluster_wide, maps:get(verdict, aws_node_health_worker:refresh())),
        %% Phase 2: congestion clears -> hold until clear_ticks misses.
        ets:insert(T, {row, #{rmq1 => 0.0, rmq2 => 0.0}}),
        gen_server:cast(aws_node_health_worker, {peer_row, rmq1, #{rmq0 => 0.0, rmq2 => 0.0}}),
        gen_server:cast(aws_node_health_worker, {peer_row, rmq2, #{rmq0 => 0.0, rmq1 => 0.0}}),
        ?assertEqual(cluster_wide, maps:get(verdict, aws_node_health_worker:refresh())),
        ?assertEqual(cluster_wide, maps:get(verdict, aws_node_health_worker:refresh())),
        ?assertEqual(clean, maps:get(verdict, aws_node_health_worker:refresh()))
    after
        gen_server:stop(Pid),
        ets:delete(T)
    end.

%% With window_max = 1 each snapshot alone decides the raw verdict: `a` makes
%% rmq0 the raw suspect, `b` makes rmq1 the raw suspect, `cw` is uniform
%% congestion, `p3` names rmq0 through P3 with a confidence below 1.0, `x` names
%% rmq3, which has no own row, and `ok` is a quiet cluster.
snapshot(a) ->
    #{
        rmq0 => #{rmq1 => 0.0, rmq2 => 0.0},
        rmq1 => #{rmq0 => 1.0, rmq2 => 0.0},
        rmq2 => #{rmq0 => 1.0, rmq1 => 0.0}
    };
snapshot(b) ->
    #{
        rmq0 => #{rmq1 => 1.0, rmq2 => 0.0},
        rmq1 => #{rmq0 => 0.0, rmq2 => 0.0},
        rmq2 => #{rmq0 => 0.0, rmq1 => 1.0}
    };
snapshot(cw) ->
    #{
        rmq0 => #{rmq1 => 0.9, rmq2 => 0.9},
        rmq1 => #{rmq0 => 0.9, rmq2 => 0.9},
        rmq2 => #{rmq0 => 0.9, rmq1 => 0.9}
    };
snapshot(p3) ->
    #{
        rmq0 => #{rmq1 => 0.6, rmq2 => 0.6},
        rmq1 => #{rmq0 => 0.6, rmq2 => 0.0},
        rmq2 => #{rmq0 => 0.6, rmq1 => 0.0}
    };
snapshot(x) ->
    #{
        rmq0 => #{rmq1 => 0.0, rmq2 => 0.0, rmq3 => 1.0},
        rmq1 => #{rmq0 => 0.0, rmq2 => 0.0, rmq3 => 1.0},
        rmq2 => #{rmq0 => 0.0, rmq1 => 0.0, rmq3 => 1.0}
    };
snapshot(ok) ->
    #{
        rmq0 => #{rmq1 => 0.0, rmq2 => 0.0},
        rmq1 => #{rmq0 => 0.0, rmq2 => 0.0},
        rmq2 => #{rmq0 => 0.0, rmq1 => 0.0}
    }.

raw_verdicts_test() ->
    ?assertEqual(
        [{suspect, rmq0}, {suspect, rmq1}, cluster_wide, {suspect, rmq0}, {suspect, rmq3}, clean],
        [
            maps:get(verdict, aws_node_health:analyze(#{window => 1}, [snapshot(K)]))
         || K <- [a, b, cw, p3, x, ok]
        ]
    ),
    #{scores := #{rmq0 := #{confidence := P3Conf}}} =
        aws_node_health:analyze(#{window => 1}, [snapshot(p3)]),
    ?assert(P3Conf < 1.0).

%% Feed one snapshot per tick and return the published result after each tick.
published_results(Keys, Confirm, Clear) ->
    T = ets:new(nh_sampler, [set, public]),
    ets:insert(T, {row, #{}}),
    SampleFun = fun() ->
        [{row, R}] = ets:lookup(T, row),
        R
    end,
    %% rmq3 is a member that `snapshot(x)` shows without a row.
    Cfg = (worker_config(SampleFun))#{
        peers_fun => fun() -> [rmq1, rmq2, rmq3] end,
        confirm_ticks => Confirm,
        clear_ticks => Clear
    },
    {ok, Pid} = aws_node_health_worker:start_link(Cfg),
    try
        [
            begin
                #{rmq0 := Own, rmq1 := R1, rmq2 := R2} = snapshot(K),
                ets:insert(T, {row, Own}),
                gen_server:cast(aws_node_health_worker, {peer_row, rmq1, R1}),
                gen_server:cast(aws_node_health_worker, {peer_row, rmq2, R2}),
                aws_node_health_worker:refresh()
            end
         || K <- Keys
        ]
    after
        gen_server:stop(Pid),
        ets:delete(T)
    end.

%% A failed sample leaves the last good row in place to age out through
%% `stale_ticks`, so the probability gauges don't empty on one slow sample.
failed_sample_keeps_the_last_own_row_test() ->
    T = ets:new(nh_sampler, [set, public]),
    ets:insert(T, {row, #{rmq1 => 0.2, rmq2 => 0.0}}),
    SampleFun = fun() ->
        [{row, R}] = ets:lookup(T, row),
        R
    end,
    Cfg = (worker_config(SampleFun))#{stale_ticks => 1},
    {ok, Pid} = aws_node_health_worker:start_link(Cfg),
    try
        _ = aws_node_health_worker:refresh(),
        ets:insert(T, {row, unavailable}),
        _ = aws_node_health_worker:refresh(),
        ?assertMatch({#{rmq1 := 0.2, rmq2 := +0.0}, _}, aws_node_health_worker:report()),
        _ = aws_node_health_worker:refresh(),
        ?assertEqual(0, map_size(element(1, aws_node_health_worker:report())))
    after
        gen_server:stop(Pid),
        ets:delete(T)
    end.

%% A sample that times out or raises is `unavailable`, not an empty row that
%% would replace this node's last good row on its peers.
failed_default_sample_is_unavailable_test() ->
    ?assertEqual(undefined, whereis(aten_sink)),
    ?assertEqual(unavailable, aws_node_health_worker:sample_failure_probabilities()),
    Silent = spawn(fun() ->
        receive
            stop -> ok
        end
    end),
    try
        register(aten_sink, Silent),
        ?assertEqual(unavailable, aws_node_health_worker:sample_failure_probabilities())
    after
        Silent ! stop
    end.

%% Rows from a node that isn't a cluster member, views of such a node, and rows
%% from a `From` that isn't a node name are never scored or exported as a peer.
rows_from_non_members_are_not_scored_test() ->
    Cfg = (worker_config(fun() -> #{rmq1 => 0.0, rmq2 => 0.0} end))#{confirm_ticks => 1},
    {ok, Pid} = aws_node_health_worker:start_link(Cfg),
    try
        gen_server:cast(
            aws_node_health_worker, {peer_row, rmq1, #{rmq0 => 1.0, rmq2 => 0.0, rmq9 => 1.0}}
        ),
        gen_server:cast(aws_node_health_worker, {peer_row, rmq2, #{rmq0 => 1.0, rmq1 => 0.0}}),
        gen_server:cast(aws_node_health_worker, {peer_row, rmq9, #{}}),
        gen_server:cast(aws_node_health_worker, {peer_row, {rmq9, <<"v2">>}, #{rmq0 => 0.0}}),
        #{verdict := Verdict, scores := Scores} = aws_node_health_worker:refresh(),
        ?assertEqual({suspect, rmq0}, Verdict),
        ?assertEqual([rmq0, rmq1, rmq2], lists:sort(maps:keys(Scores)))
    after
        gen_server:stop(Pid)
    end.

%% With Khepri a failed member read returns no members, which must not read as
%% a cluster of one.
cluster_peers_test() ->
    ?assertEqual([rmq1], aws_node_health_worker:cluster_peers([node(), rmq1])),
    ?assertError(this_node_not_in_members, aws_node_health_worker:cluster_peers([])).

%% A `peers_fun` that fails after a good read keeps the last member list.
failed_member_read_uses_the_last_member_list_test() ->
    T = ets:new(nh_peers, [set, public]),
    ets:insert(T, {peers, {ok, [rmq1, rmq2]}}),
    Cfg = (worker_config(fun() -> #{rmq1 => 0.0, rmq2 => 0.0} end))#{
        peers_fun => fun() ->
            case ets:lookup(T, peers) of
                [{peers, {ok, P}}] -> P;
                [{peers, raise}] -> error(metadata_store_unavailable)
            end
        end
    },
    {ok, Pid} = aws_node_health_worker:start_link(Cfg),
    unlink(Pid),
    try
        _ = aws_node_health_worker:refresh(),
        ets:insert(T, {peers, raise}),
        gen_server:cast(aws_node_health_worker, {peer_row, rmq9, #{rmq0 => 0.0}}),
        #{scores := Scores} = aws_node_health_worker:refresh(),
        ?assertEqual([rmq0, rmq1, rmq2], lists:sort(maps:keys(Scores)))
    after
        catch gen_server:stop(Pid),
        ets:delete(T)
    end.

%% Until a member list has been read, a row from a `From` that isn't a node
%% name is still dropped.
row_from_a_non_atom_is_dropped_test() ->
    Cfg = (worker_config(fun() -> #{} end))#{
        peers_fun => fun() -> error(metadata_store_unavailable) end
    },
    {ok, Pid} = aws_node_health_worker:start_link(Cfg),
    unlink(Pid),
    try
        gen_server:cast(aws_node_health_worker, {peer_row, {rmq9, <<"v2">>}, #{rmq0 => 0.0}}),
        #{scores := Scores} = aws_node_health_worker:refresh(),
        ?assertEqual([rmq0], maps:keys(Scores))
    after
        catch gen_server:stop(Pid)
    end.

%% Each tick is `{OwnRow, [{Observer, Row}]}`. Runs the ticks through a worker
%% with the default window and debounce, and returns the published verdicts.
published_verdicts(Ticks) ->
    [maps:get(verdict, R) || R <- published_results(Ticks)].

published_results(Ticks) ->
    T = ets:new(nh_sampler, [set, public]),
    SampleFun = fun() ->
        [{row, R}] = ets:lookup(T, row),
        R
    end,
    %% Every node in the ticks is a member, as a replaced node is until it is
    %% removed from the cluster.
    Peers = lists:usort([O || {_, Rows} <- Ticks, {O, _} <- Rows]),
    Cfg = (worker_config(SampleFun))#{
        peers_fun => fun() -> Peers end,
        window_max => 30,
        stale_ticks => 3,
        confirm_ticks => 3,
        clear_ticks => 3
    },
    {ok, Pid} = aws_node_health_worker:start_link(Cfg),
    unlink(Pid),
    try
        [
            begin
                ets:insert(T, {row, Own}),
                [gen_server:cast(aws_node_health_worker, {peer_row, O, R}) || {O, R} <- Rows],
                aws_node_health_worker:refresh()
            end
         || {Own, Rows} <- Ticks
        ]
    after
        catch gen_server:stop(Pid),
        ets:delete(T)
    end.

%% A stopping node's heartbeats end before its connections close, so its peers
%% see it at 1.0 until `nodedown`, after which `aten_sink` drops it and it is
%% absent until it is back. It reads 0.0 from its first tick back, so the stop
%% is its only crossing.
ticks(N, Peers) ->
    ticks(N, Peers, none).

ticks(N, Peers, Stopping) ->
    All = [rmq0 | Peers],
    View = fun(Self) ->
        maps:from_list([
            {P,
                case P of
                    Stopping -> 1.0;
                    _ -> 0.0
                end}
         || P <- All, P =/= Self
        ])
    end,
    lists:duplicate(N, {View(rmq0), [{P, View(P)} || P <- Peers]}).

rolling_restart_never_names_a_node_test() ->
    Ticks =
        ticks(10, [rmq1, rmq2]) ++
            ticks(3, [rmq1, rmq2], rmq1) ++
            ticks(5, [rmq2]) ++
            ticks(10, [rmq1, rmq2]) ++
            ticks(3, [rmq1, rmq2], rmq2) ++
            ticks(5, [rmq1]) ++
            ticks(30, [rmq1, rmq2]),
    ?assertEqual(lists:duplicate(66, clean), published_verdicts(Ticks)).

replaced_node_is_never_named_test() ->
    Ticks =
        ticks(10, [rmq1, rmq2]) ++
            ticks(3, [rmq1, rmq2], rmq2) ++
            ticks(5, [rmq1]) ++
            ticks(45, [rmq1, rmq3]),
    Results = published_results(Ticks),
    ?assertEqual(lists:duplicate(63, clean), [maps:get(verdict, R) || R <- Results]),
    ?assertEqual([rmq0, rmq1, rmq3], lists:sort(maps:keys(maps:get(scores, lists:last(Results))))).

%% A pruned row is dropped from the worker's state, not only from the snapshot.
pruned_rows_leave_the_worker_state_test() ->
    Cfg = (worker_config(fun() -> #{rmq1 => 0.0} end))#{stale_ticks => 1},
    {ok, Pid} = aws_node_health_worker:start_link(Cfg),
    unlink(Pid),
    try
        gen_server:cast(aws_node_health_worker, {peer_row, rmq2, #{rmq0 => 0.0}}),
        _ = aws_node_health_worker:refresh(),
        ?assert(maps:is_key(rmq2, element(5, sys:get_state(Pid)))),
        _ = aws_node_health_worker:refresh(),
        _ = aws_node_health_worker:refresh(),
        ?assertNot(maps:is_key(rmq2, element(5, sys:get_state(Pid))))
    after
        catch gen_server:stop(Pid)
    end.

gossip_casts_the_own_row_to_peers_test() ->
    Row = #{rmq1 => 0.0, rmq2 => 0.0},
    Cfg = (worker_config(fun() -> Row end))#{peers_fun => fun() -> [node()] end},
    {ok, Pid} = aws_node_health_worker:start_link(Cfg),
    unlink(Pid),
    try
        erlang:trace(Pid, true, [send]),
        _ = aws_node_health_worker:refresh(),
        Peer = node(),
        receive
            {trace, Pid, send, {'$gen_cast', {peer_row, rmq0, Row}}, To} ->
                ?assertEqual({aws_node_health_worker, Peer}, To)
        after 1000 -> error(no_gossip)
        end,
        receive
            {trace, Pid, send, {'$gen_cast', {peer_row, _, _}}, Other} ->
                error({extra_gossip, Other})
        after 100 -> ok
        end
    after
        catch erlang:trace(Pid, false, [send]),
        catch gen_server:stop(Pid)
    end.

%% rmq1 leads by P2's margin, as under uniform loss.
leader_rows() ->
    {#{rmq1 => 1.0, rmq2 => 0.5}, #{rmq0 => 1.0, rmq2 => 1.0}, #{rmq1 => 1.0, rmq0 => 0.5}}.

stall_worker(IntervalMs) ->
    stall_worker(IntervalMs, #{}).

stall_worker(IntervalMs, Extra) ->
    {Own, _, _} = leader_rows(),
    Cfg = maps:merge(
        (worker_config(fun() -> Own end))#{
            interval_ms => IntervalMs, stall_ms => 200, stall_window_ms => 45000
        },
        Extra
    ),
    {ok, Pid} = aws_node_health_worker:start_link(Cfg),
    Pid.

cast_rows(Peers) ->
    cast_rows(Peers, 1000).

cast_rows(Peers, PeerIntervalMs) ->
    {_, Rmq1, Rmq2} = leader_rows(),
    Rows = #{rmq1 => Rmq1, rmq2 => Rmq2},
    [
        begin
            gen_server:cast(aws_node_health_worker, {peer_row, P, maps:get(P, Rows)}),
            gen_server:cast(aws_node_health_worker, {peer_stalls, P, #{}, PeerIntervalMs})
        end
     || P <- Peers
    ].

published() ->
    [aws_node_health_worker:refresh() || _ <- lists:seq(1, 4)],
    {_, Latest} = aws_node_health_worker:report(),
    maps:get(verdict, Latest).

gossiped_stalls_between_the_other_nodes_stop_a_suspect_test() ->
    Pid = stall_worker(3600000),
    try
        cast_rows([rmq1, rmq2]),
        ?assertEqual({suspect, rmq1}, published()),
        gen_server:cast(
            aws_node_health_worker, {peer_stalls, rmq2, #{rmq0 => 2, rmq1 => 0}, 3600000}
        ),
        ?assertEqual(cluster_wide, published())
    after
        gen_server:stop(Pid)
    end.

late_rows_between_the_other_nodes_stop_a_suspect_test() ->
    Pid = stall_worker(100),
    Send = fun(Peers, Ms) ->
        [
            begin
                cast_rows(Peers, 400),
                timer:sleep(50)
            end
         || _ <- lists:seq(1, Ms div 50)
        ]
    end,
    try
        Send([rmq1, rmq2], 500),
        ?assertEqual({suspect, rmq1}, published()),
        Send([rmq1], 1500),
        Send([rmq1, rmq2], 200),
        Send([rmq1], 1500),
        Send([rmq1, rmq2], 500),
        ?assertEqual(cluster_wide, published())
    after
        gen_server:stop(Pid)
    end.

gossiped_stalls_are_kept_for_the_stall_window_test() ->
    {_, Rmq1, Rmq2} = leader_rows(),
    Pid = stall_worker(3600000, #{stale_ticks => 5, stall_window_ms => 36000000}),
    try
        cast_rows([rmq1, rmq2], 3600000),
        gen_server:cast(aws_node_health_worker, {peer_stalls, rmq2, #{rmq0 => 2}, 3600000}),
        ?assertEqual(cluster_wide, published()),
        gen_server:cast(aws_node_health_worker, {peer_row, rmq1, Rmq1}),
        gen_server:cast(aws_node_health_worker, {peer_row, rmq2, Rmq2}),
        ?assertEqual(cluster_wide, published())
    after
        gen_server:stop(Pid)
    end.

%% rmq2 ticks every 1000 ms, so its rows are not late by its own interval,
%% though they are by this node's.
late_is_judged_by_the_peer_interval_test() ->
    Pid = stall_worker(100),
    try
        [
            begin
                cast_rows([rmq1, rmq2], 1000),
                timer:sleep(350)
            end
         || _ <- lists:seq(1, 6)
        ],
        ?assertEqual({suspect, rmq1}, published())
    after
        gen_server:stop(Pid)
    end.

failed_sample_still_gossips_stalls_test() ->
    Cfg = (worker_config(fun() -> unavailable end))#{
        peers_fun => fun() -> [node()] end, stall_ms => 200, stall_window_ms => 45000
    },
    {ok, Pid} = aws_node_health_worker:start_link(Cfg),
    unlink(Pid),
    try
        erlang:trace(Pid, true, [send]),
        _ = aws_node_health_worker:refresh(),
        receive
            {trace, Pid, send, {'$gen_cast', {peer_stalls, rmq0, #{}, 3600000}}, To} ->
                ?assertEqual({aws_node_health_worker, node()}, To)
        after 1000 -> error(no_stalls_gossip)
        end,
        receive
            {trace, Pid, send, {'$gen_cast', {peer_row, _, _}}, Dest} ->
                error({row_gossiped_to, Dest})
        after 100 -> ok
        end
    after
        catch erlang:trace(Pid, false, [send]),
        catch gen_server:stop(Pid)
    end.

gossip_skips_this_node_test() ->
    Cfg = (worker_config(fun() -> #{} end))#{
        self_node => node(), peers_fun => fun() -> [node()] end
    },
    {ok, Pid} = aws_node_health_worker:start_link(Cfg),
    unlink(Pid),
    try
        erlang:trace(Pid, true, [send]),
        _ = aws_node_health_worker:refresh(),
        receive
            {trace, Pid, send, {'$gen_cast', {peer_row, _, _}}, To} -> error({gossiped_to, To})
        after 100 -> ok
        end
    after
        catch erlang:trace(Pid, false, [send]),
        catch gen_server:stop(Pid)
    end.

%% A `peers_fun` that raises costs one gossip round, not the worker.
raising_peers_fun_does_not_stop_the_cycle_test() ->
    Cfg = (worker_config(fun() -> #{rmq1 => 0.0, rmq2 => 0.0} end))#{
        peers_fun => fun() -> error(metadata_store_unavailable) end,
        confirm_ticks => 1
    },
    {ok, Pid} = aws_node_health_worker:start_link(Cfg),
    unlink(Pid),
    try
        gen_server:cast(aws_node_health_worker, {peer_row, rmq1, #{rmq0 => 1.0, rmq2 => 0.0}}),
        gen_server:cast(aws_node_health_worker, {peer_row, rmq2, #{rmq0 => 1.0, rmq1 => 0.0}}),
        ?assertEqual({suspect, rmq0}, maps:get(verdict, aws_node_health_worker:refresh()))
    after
        catch gen_server:stop(Pid)
    end.

%% An `aten_sink` that never replies costs the 500 ms sample bound per tick, well
%% below the 5 s timeout of `aten_sink:get_failure_probabilities/0`, and the cycle
%% still publishes from the peers' rows.
silent_aten_sink_is_bounded_test() ->
    Sink = spawn_link(fun Loop() ->
        receive
            stop -> ok;
            _ -> Loop()
        end
    end),
    Cfg = (maps:remove(sample_fun, worker_config(undefined)))#{confirm_ticks => 1},
    try
        true = register(aten_sink, Sink),
        {ok, Pid} = aws_node_health_worker:start_link(Cfg),
        unlink(Pid),
        try
            gen_server:cast(aws_node_health_worker, {peer_row, rmq1, #{rmq0 => 1.0, rmq2 => 0.0}}),
            gen_server:cast(aws_node_health_worker, {peer_row, rmq2, #{rmq0 => 1.0, rmq1 => 0.0}}),
            {Us, Latest} = timer:tc(fun() ->
                gen_server:call(aws_node_health_worker, refresh, 2000)
            end),
            ?assertEqual({suspect, rmq0}, maps:get(verdict, Latest)),
            ?assertMatch(#{rmq0 := #{inbound := 1.0}}, maps:get(scores, Latest)),
            ?assert(Us >= 500_000),
            ?assert(Us < 1_000_000)
        after
            catch gen_server:stop(Pid)
        end
    after
        Sink ! stop
    end.

%% P2 needs `extreme_frac` of half the configured window in extreme samples, so
%% a worker that has just started doesn't attribute through P2 from its first
%% few ticks.
fresh_worker_does_not_attribute_via_p2_from_its_first_ticks_test() ->
    Fault = {
        #{rmq1 => 0.0, rmq2 => 0.0},
        [{rmq1, #{rmq0 => 1.0, rmq2 => 0.0}}, {rmq2, #{rmq0 => 1.0, rmq1 => 0.0}}]
    },
    ?assertEqual(lists:duplicate(10, clean), published_verdicts(lists:duplicate(10, Fault))).

%% The published suspect is in the scores and reads `suspected` 1 with a
%% positive confidence, and every other node reads 0 with confidence 0.0.
published(Keys, Confirm, Clear) ->
    [
        begin
            case V of
                {suspect, Suspect} -> ?assert(maps:is_key(Suspect, Scores));
                _ -> ok
            end,
            maps:foreach(
                fun
                    (N, S) when V =:= {suspect, N} ->
                        ?assertMatch(
                            #{suspected := 1, confidence := C} when is_float(C) andalso C > 0.0, S
                        );
                    (_N, S) ->
                        ?assertMatch(#{suspected := 0, confidence := +0.0}, S)
                end,
                Scores
            ),
            V
        end
     || #{verdict := V, scores := Scores} <- published_results(Keys, Confirm, Clear)
    ].

-define(A, {suspect, rmq0}).
-define(B, {suspect, rmq1}).
-define(X, {suspect, rmq3}).

%% #255: one noisy cluster_wide tick during a single-node fault counts as a miss.
held_suspect_survives_one_cluster_wide_tick_test() ->
    ?assertEqual(
        [clean, clean, ?A, ?A, ?A, ?A, ?A, ?A, ?A],
        published([a, a, a, a, cw, a, a, a, a], 3, 3)
    ).

cluster_wide_tick_counts_towards_clear_ticks_test() ->
    ?assertEqual(
        [clean, clean, ?A, ?A, ?A, clean, clean],
        published([a, a, a, cw, ok, ok, ok], 3, 3)
    ).

held_suspect_keeps_its_confidence_through_a_cluster_wide_tick_test() ->
    [_, _, Held, OnCw | _] = published_results([a, a, a, cw], 3, 3),
    Conf = maps:get(confidence, maps:get(rmq0, maps:get(scores, Held))),
    ?assert(is_float(Conf) andalso Conf > 0.0),
    ?assertEqual(?A, maps:get(verdict, OnCw)),
    ?assertMatch(
        #{suspected := 1, confidence := Conf}, maps:get(rmq0, maps:get(scores, OnCw))
    ).

held_suspect_survives_clear_ticks_minus_one_clean_ticks_test() ->
    ?assertEqual(
        [clean, clean, ?A, ?A, ?A, clean, clean],
        published([a, a, a, ok, ok, ok, a], 3, 3)
    ).

%% A held suspect that recurs within every `clear_ticks` ticks stays published
%% while the ticks between are `clean`.
held_suspect_recurring_between_clean_ticks_stays_published_test() ->
    ?assertEqual(
        [clean, clean, ?A, ?A, ?A, ?A, ?A, ?A, ?A],
        published([a, a, a, ok, a, ok, a, ok, a], 3, 3)
    ).

%% A single tick naming the held suspect doesn't reset its `cluster_wide` count.
held_suspect_recurring_between_cluster_wide_ticks_is_dropped_test() ->
    ?assertEqual(
        [clean, clean, ?A, ?A, ?A, ?A, ?A, clean, clean],
        published([a, a, a, cw, a, cw, a, cw, a], 3, 3)
    ).

%% A suspect confirmed while `cluster_wide` is held can't hide it for longer than
%% `confirm_ticks` raw `cluster_wide` ticks by recurring for fewer than
%% `confirm_ticks` ticks.
held_suspect_recurring_under_a_held_cluster_wide_is_dropped_test() ->
    ?assertEqual(
        [clean, cluster_wide, cluster_wide, ?A, ?A, ?A, cluster_wide, cluster_wide, cluster_wide],
        published([cw, cw, a, a, cw, a, cw, a, cw], 2, 10)
    ).

%% A tick naming another node that isn't armed yet doesn't count towards the
%% `cluster_wide` drop.
unarmed_other_suspect_is_not_counted_as_cluster_wide_test() ->
    ?assertEqual([clean, ?A, ?A, ?A], published([a, a, b, cw], 2, 4)).

%% The node handed off to carries its own confidence and fresh counts.
hand_off_takes_the_new_suspects_confidence_test() ->
    Results = published_results([p3, p3, cw, b, b, cw], 2, 4),
    ?assertEqual([clean, ?A, ?A, ?A, ?B, ?B], [V || #{verdict := V} <- Results]),
    [#{scores := #{rmq1 := #{confidence := C5}}}, #{scores := #{rmq1 := #{confidence := C6}}}] =
        lists:nthtail(4, Results),
    ?assertEqual({1.0, 1.0}, {C5, C6}),
    ?assertEqual(?B, lists:last(published([p3, p3, ok, b, b, ok], 2, 3))).

%% #255: when the held suspect clears, a node that has been the raw suspect for
%% `confirm_ticks` consecutive ticks takes over on the same tick.
hand_off_between_suspects_publishes_no_clean_tick_test() ->
    ?assertEqual(
        [clean, clean, ?A, ?A, ?A, ?A, ?B, ?B],
        published([a, a, a, a, b, b, b, b], 3, 3)
    ).

no_hand_off_to_a_partly_armed_suspect_test() ->
    ?assertEqual(
        [clean, clean, ?A, ?A, ?A, clean],
        published([a, a, a, ok, b, b], 3, 3)
    ).

%% A node that has been the raw suspect for `confirm_ticks` consecutive ticks
%% takes over before the held suspect's misses reach `clear_ticks`.
hand_off_before_clear_ticks_test() ->
    ?assertEqual(
        [clean, ?A, ?A, ?A, ?B, ?B, ?B, ?B],
        published([a, a, a, b, b, b, b, b], 2, 4)
    ).

%% A held suspect that leaves the scores is dropped, so it has to be confirmed
%% again when it comes back.
held_suspect_that_leaves_the_scores_is_dropped_test() ->
    ?assertEqual(
        [clean, ?X, clean, clean, ?X],
        published([x, x, ok, x, x], 2, 3)
    ).

%% A held cluster_wide is published once a held suspect leaves the scores.
held_cluster_wide_outlasts_a_suspect_that_leaves_the_scores_test() ->
    ?assertEqual(
        [clean, cluster_wide, cluster_wide, ?X, cluster_wide],
        published([cw, cw, x, x, ok], 2, 10)
    ).

%% Naming the held suspect for `confirm_ticks` consecutive ticks restarts its
%% `cluster_wide` count.
renamed_held_suspect_restarts_its_cluster_wide_count_test() ->
    ?assertEqual(
        [clean, clean, ?A, ?A, ?A, ?A, ?A, ?A, ?A, ?A],
        published([a, a, a, cw, cw, a, a, a, cw, cw], 3, 3)
    ).

held_suspect_named_once_takes_that_confidence_test() ->
    #{scores := #{rmq0 := #{confidence := Raw}}} =
        aws_node_health:analyze(#{window => 1}, [snapshot(p3)]),
    Last = lists:last(published_results([a, a, a, ok, p3], 3, 3)),
    ?assertMatch(#{verdict := ?A, scores := #{rmq0 := #{confidence := Raw}}}, Last).

%% The published confidence follows the raw suspect's confidence.
held_suspect_takes_the_latest_raw_confidence_test() ->
    #{scores := #{rmq0 := #{confidence := Raw}}} =
        aws_node_health:analyze(#{window => 1}, [snapshot(p3)]),
    Last = lists:last(published_results([a, a, a, p3], 3, 3)),
    ?assertMatch(#{verdict := ?A, scores := #{rmq0 := #{confidence := Raw}}}, Last).

no_hand_off_when_confirm_ticks_exceeds_clear_ticks_test() ->
    ?assertEqual(
        [clean, clean, clean, ?A, ?A, ?A, clean, ?B],
        published([a, a, a, a, b, b, b, b], 4, 3)
    ).

%% The held suspect is dropped once raw cluster_wide has lasted `confirm_ticks`
%% ticks, before `clear_ticks` misses would drop it.
confirmed_cluster_wide_drops_held_suspect_test() ->
    ?assertEqual(
        [clean, ?A, ?A, cluster_wide, cluster_wide],
        published([a, a, cw, cw, cw], 2, 10)
    ).

%% Raw cluster_wide ticks count toward dropping the held suspect even when clean
%% ticks fall between them.
alternating_cluster_wide_drops_the_held_suspect_test() ->
    ?assertEqual(
        [
            clean,
            clean,
            cluster_wide,
            cluster_wide,
            cluster_wide,
            ?A,
            ?A,
            ?A,
            ?A,
            ?A,
            cluster_wide,
            cluster_wide
        ],
        published([cw, cw, cw, a, a, a, cw, ok, cw, ok, cw, ok], 3, 6)
    ).

cluster_wide_already_held_drops_a_later_suspect_after_confirm_ticks_test() ->
    ?assertEqual(
        [clean, cluster_wide, cluster_wide, ?A, ?A, cluster_wide, cluster_wide],
        published([cw, cw, a, a, cw, cw, cw], 2, 10)
    ).
