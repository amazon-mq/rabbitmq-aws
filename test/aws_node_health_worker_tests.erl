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
    %% Same input assemble_snapshot uses, but here we assert the persistent
    %% rows map is filtered in place (memory hygiene, not just per-tick view).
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
        peers_fun => fun() -> [] end,
        sample_fun => SampleFun,
        %% window_max = 1 keeps the window always "full" (one snapshot), so these
        %% integration tests exercise the gen_server plumbing and the debounce in
        %% isolation, without the extreme-fraction warmup (which needs the window
        %% to fill). The windowing/fraction math is covered by aws_node_health's
        %% own unit tests, which use full 30-sample windows.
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
    Cfg = (worker_config(SampleFun))#{confirm_ticks => Confirm, clear_ticks => Clear},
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
