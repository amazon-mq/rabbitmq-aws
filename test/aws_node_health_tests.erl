%% Copyright Amazon.com, Inc. or its affiliates. All Rights Reserved.
%% SPDX-License-Identifier: Apache-2.0
%% vim:ft=erlang:
%% -*- mode: erlang; -*-

%% Tests for aws_node_health, driven by captured peer-down probability samples
%% (see aws_node_health_fixtures) and synthetic windows.

-module(aws_node_health_tests).

-include_lib("eunit/include/eunit.hrl").

%% Replays a capture through the worker with the default window and debounce,
%% holding each snapshot for Ticks ticks, and returns each phase's published
%% verdicts as runs of `{Verdict, Ticks}`. Every observer's row comes from the
%% same snapshot, where a live cluster gossips rows a cycle apart.
%%
%% The captures don't record their sample rate. In `run2/0` and `run3/0` each
%% probability is an aten sample count over a total that grows by about 28
%% heartbeats per snapshot until it reaches aten's 1000-sample window. That is
%% about 2.8 s at aten's default 100 ms heartbeat, so those replay at three 1 s
%% ticks per snapshot. In `run1/0` and `oscillating_fault/0` the window is
%% already full, so their rate is unknown and they replay at one tick per
%% snapshot.
replay(Run) ->
    replay(Run, 1).

replay(Run, Ticks) ->
    T = ets:new(nh_replay, [set, public]),
    ets:insert(T, {row, #{}}),
    Peers =
        lists:usort(
            lists:append([[O | maps:keys(V)] || {_, Ss} <- Run, S <- Ss, O := V <- S])
        ) -- [rmq0],
    {ok, Pid} = aws_node_health_worker:start_link(#{
        self_node => rmq0,
        peers_fun => fun() -> Peers end,
        sample_fun => fun() ->
            [{row, R}] = ets:lookup(T, row),
            R
        end,
        interval_ms => 3600000,
        window_max => 30,
        stale_ticks => 5,
        confirm_ticks => 3,
        clear_ticks => 3
    }),
    unlink(Pid),
    try
        [
            {Name, runs([publish(T, S) || S <- Snapshots, _ <- lists:seq(1, Ticks)])}
         || {Name, Snapshots} <- Run
        ]
    after
        catch gen_server:stop(Pid),
        ets:delete(T)
    end.

publish(T, Snapshot) ->
    ets:insert(T, {row, maps:get(rmq0, Snapshot, #{})}),
    [
        gen_server:cast(aws_node_health_worker, {peer_row, O, R})
     || {O, R} <- maps:to_list(Snapshot), O =/= rmq0
    ],
    maps:get(verdict, aws_node_health_worker:refresh()).

runs(Verdicts) ->
    lists:reverse(
        lists:foldl(
            fun
                (V, [{V, N} | Acc]) -> [{V, N + 1} | Acc];
                (V, Acc) -> [{V, 1} | Acc]
            end,
            [],
            Verdicts
        )
    ).

-define(RMQ0, {suspect, rmq0}).

single_node_fault_replay_test() ->
    ?assertEqual(
        [{single_fault_periodic, [{clean, 13}, {?RMQ0, 73}]}],
        replay(aws_node_health_fixtures:run1())
    ).

%% Known gap: the fault lasts the whole capture, but is published for 48 of its
%% 99 ticks.
oscillating_fault_replay_test() ->
    ?assertEqual(
        [
            {oscillating_single_fault, [
                {clean, 13}, {?RMQ0, 39}, {clean, 8}, {?RMQ0, 9}, {clean, 30}
            ]}
        ],
        replay(aws_node_health_fixtures:oscillating_fault())
    ).

%% Known gaps: rmq0 is named at the onset of each uniform loss phase, the faults
%% under background loss are named late and only for part of the fault, and in
%% run3 rmq0 is named after its fault has ended. The second `cluster_wide` run in
%% run2's clear phase comes from rmq0's 0.994 reading of rmq2 in its fifth
%% snapshot, which decides rmq2's median once its lower readings leave the
%% window.
uniform_loss_then_fault_replay_test() ->
    ?assertEqual(
        [
            {baseline, [{clean, 15}]},
            {uniform_8pct, [
                {clean, 17},
                {?RMQ0, 12},
                {clean, 12},
                {cluster_wide, 5},
                {clean, 4},
                {cluster_wide, 11},
                {clean, 7},
                {cluster_wide, 7}
            ]},
            {rmq0_40pct, [
                {cluster_wide, 22}, {clean, 4}, {?RMQ0, 21}, {clean, 27}, {cluster_wide, 4}
            ]},
            {clear, [{cluster_wide, 20}, {clean, 21}, {cluster_wide, 5}, {clean, 20}]}
        ],
        replay(aws_node_health_fixtures:run2(), 3)
    ),
    ?assertEqual(
        [
            {baseline, [{clean, 12}]},
            {uniform_4pct, [{clean, 23}, {?RMQ0, 3}, {clean, 31}]},
            {rmq0_25pct, [{clean, 22}, {?RMQ0, 41}]},
            {clear, [{?RMQ0, 5}, {clean, 25}]}
        ],
        replay(aws_node_health_fixtures:run3(), 3)
    ).

%% P2 needs `extreme_frac` of the window at or above `extreme`.
p2_extreme_fraction_boundary_test() ->
    Snapshot = fun(P) ->
        #{
            rmq0 => #{rmq1 => 0.0, rmq2 => 0.0},
            rmq1 => #{rmq0 => P, rmq2 => 0.0},
            rmq2 => #{rmq0 => P, rmq1 => 0.0}
        }
    end,
    W = fun(High) ->
        lists:duplicate(High, Snapshot(0.92)) ++ lists:duplicate(30 - High, Snapshot(0.6))
    end,
    ?assertEqual(?RMQ0, maps:get(verdict, aws_node_health:analyze(#{}, W(24)))),
    ?assertEqual(clean, maps:get(verdict, aws_node_health:analyze(#{}, W(23)))).

%% Score-shape checks: the boolean and confidence must agree with the verdict.

attributed_node_scores_are_consistent_test() ->
    Snapshot = #{
        rmq0 => #{rmq1 => 0.0, rmq2 => 0.0},
        rmq1 => #{rmq0 => 0.95, rmq2 => 0.0},
        rmq2 => #{rmq0 => 0.95, rmq1 => 0.0}
    },
    #{verdict := ?RMQ0, scores := Scores} =
        aws_node_health:analyze(#{}, lists:duplicate(30, Snapshot)),
    #{
        rmq0 := #{suspected := S0, confidence := C0},
        rmq1 := #{suspected := S1},
        rmq2 := #{suspected := S2}
    } = Scores,
    ?assertEqual(1, S0),
    ?assertEqual(0, S1),
    ?assertEqual(0, S2),
    ?assert(C0 > 0.0).

cluster_wide_suspects_no_node_test() ->
    A = #{
        rmq0 => #{rmq1 => 0.55, rmq2 => 0.60},
        rmq1 => #{rmq0 => 0.58, rmq2 => 0.62},
        rmq2 => #{rmq0 => 0.57, rmq1 => 0.59}
    },
    #{verdict := cluster_wide, scores := Scores} =
        aws_node_health:analyze(#{}, lists:duplicate(30, A)),
    lists:foreach(
        fun({_Node, #{suspected := Susp, confidence := Conf}}) ->
            ?assertEqual(0, Susp),
            ?assertEqual(0.0, Conf)
        end,
        maps:to_list(Scores)
    ).

%% Precedence invariant: the dominant-single-node paths (P2, P3) are evaluated
%% BEFORE the cluster-wide guard, so a dominating node is attributed even when
%% enough nodes are elevated to satisfy the cluster-wide condition. The
%% debounce's instant clear of a held suspect on a raw cluster_wide verdict
%% relies on this (see aws_node_health_worker:debounce/2): a raw cluster_wide is
%% emitted only when no node dominates. These tests pin the order so a future
%% reordering that let cluster_wide pre-empt P2/P3 is caught.

%% P2 (sustained-extreme, wide margin) wins over a co-occurring cluster-wide
%% condition: rmq0 is extreme while rmq1/rmq2 are elevated enough that all three
%% count toward cluster_min_nodes.
p2_dominant_suspect_takes_precedence_over_cluster_wide_test() ->
    Snapshot = #{
        rmq0 => #{rmq1 => 0.5, rmq2 => 0.5},
        rmq1 => #{rmq0 => 1.0, rmq2 => 0.5},
        rmq2 => #{rmq0 => 1.0, rmq1 => 0.5}
    },
    Window = lists:duplicate(30, Snapshot),
    ?assertEqual({suspect, rmq0}, maps:get(verdict, aws_node_health:analyze(#{}, Window))).

%% P3 (masked bidirectional fault) wins over a co-occurring cluster-wide
%% condition: rmq0's margin is too small for P2, but it dominates its own
%% outbound row while all three nodes are elevated.
p3_dominant_suspect_takes_precedence_over_cluster_wide_test() ->
    Snapshot = #{
        rmq0 => #{rmq1 => 0.7, rmq2 => 0.7},
        rmq1 => #{rmq0 => 0.6, rmq2 => 0.4},
        rmq2 => #{rmq0 => 0.6, rmq1 => 0.4}
    },
    Window = lists:duplicate(30, Snapshot),
    ?assertEqual({suspect, rmq0}, maps:get(verdict, aws_node_health:analyze(#{}, Window))).

empty_window_is_clean_test() ->
    ?assertEqual(
        #{verdict => clean, scores => #{}},
        aws_node_health:analyze(#{}, [])
    ).

%% A non-empty window whose snapshots carry no observers must not crash.
observerless_window_is_clean_test() ->
    ?assertEqual(
        #{verdict => clean, scores => #{}},
        aws_node_health:analyze(#{}, [#{}, #{}])
    ).

%% A peer seen in only 2 of 30 snapshots, both extreme, must not be attributed:
%% the sustained/extreme fractions are over the whole window, so 2/30 is far
%% below the thresholds.
sparsely_observed_peer_is_not_attributed_test() ->
    Seen = #{rmq1 => #{rmq0 => 1.0, rmq2 => 0.0}, rmq2 => #{rmq0 => 1.0, rmq1 => 0.0}},
    Unseen = #{rmq1 => #{rmq2 => 0.0}, rmq2 => #{rmq1 => 0.0}},
    Window = [Seen, Seen] ++ lists:duplicate(28, Unseen),
    ?assertEqual(clean, maps:get(verdict, aws_node_health:analyze(#{}, Window))).

%% Regression for the "P1 flap counted on argmax-median" bug: an intermittent
%% low-duty-cycle fault has near-zero median (mostly-zero series with a few
%% high spikes), so choosing by median would not name the faulty node and the
%% flap-based P1 path used to miss the exact case it exists to catch. The fix
%% picks the P1 candidate by flap count, independently of median.
p1_low_duty_cycle_fault_is_attributed_by_flap_count_test() ->
    %% The fault is on rmq2, which does not win the median tie, so choosing the
    %% candidate by median would name rmq0. Three bursts give rmq2 three crossings.
    ExtremeView = #{
        rmq0 => #{rmq1 => 0.0, rmq2 => 1.0},
        rmq1 => #{rmq0 => 0.0, rmq2 => 1.0}
    },
    QuietView = #{
        rmq0 => #{rmq1 => 0.0, rmq2 => 0.0},
        rmq1 => #{rmq0 => 0.0, rmq2 => 0.0}
    },
    Window =
        [QuietView, ExtremeView, QuietView, ExtremeView, QuietView, ExtremeView] ++
            lists:duplicate(24, QuietView),
    ?assertEqual({suspect, rmq2}, maps:get(verdict, aws_node_health:analyze(#{}, Window))).

%% Regression for the "flap count uses window order" bug: the window is stored
%% newest-first (push_window/3 prepends), so counting up-crossings in list order
%% tallies falling edges and undercounts by one when the newest sample is still
%% extreme (a burst active at the window end). A fault with exactly flap_min(2)
%% bursts whose newest sample is extreme then counts 1 and P1 never fires. This
%% window ends (chronologically) extreme, exercising the order the symmetric
%% p1_low_duty_cycle window above cannot.
p1_flap_count_uses_chronological_order_test() ->
    ExtremeView = #{
        rmq1 => #{rmq0 => 1.0, rmq2 => 0.0},
        rmq2 => #{rmq0 => 1.0, rmq1 => 0.0}
    },
    QuietView = #{
        rmq1 => #{rmq0 => 0.0, rmq2 => 0.0},
        rmq2 => #{rmq0 => 0.0, rmq1 => 0.0}
    },
    %% Newest-first window: newest sample is extreme (fault active at window end).
    %% Chronological series for rmq0 (oldest->newest) is [0 x27, 1, 0, 1] -> two
    %% rising edges, so rmq0 flaps 2 >= flap_min while rmq1/rmq2 stay pristine.
    Window =
        [ExtremeView, QuietView, ExtremeView] ++ lists:duplicate(27, QuietView),
    ?assertEqual({suspect, rmq0}, maps:get(verdict, aws_node_health:analyze(#{}, Window))).

%% Regression for the "P3 dominance relies on absent-row zeros" bug: during real
%% cluster-wide congestion gossip rows may be delayed or evicted, leaving some
%% peers' own_outbound_min at the "row never arrived" default of 0.0. Before
%% the guard, a still-elevated candidate would spuriously dominate that zero
%% and P3 would fire {suspect, N} instead of cluster_wide. P3 must not attribute
%% when any *other* node lacks a present own row.
p3_requires_all_other_nodes_own_rows_present_test() ->
    %% rmq1's inbound is high (rmq0 and rmq2 see it as 0.9 in their own rows).
    %% rmq1's own row is present with every peer high (would satisfy the raw P3
    %% gates). But rmq2's own row is ABSENT from every snapshot - so its
    %% own_outbound_min is 0.0 by the "absent row" default, and letting P3 fire
    %% would misattribute the cluster-wide condition to rmq1. The guard must
    %% keep P3 out here (the verdict must not be {suspect, rmq1}).
    Snapshot = #{
        rmq0 => #{rmq1 => 0.9, rmq2 => 0.15},
        rmq1 => #{rmq0 => 0.7, rmq2 => 0.7}
        %% rmq2 has no own row anywhere in the window
    },
    Window = lists:duplicate(30, Snapshot),
    ?assertNotEqual({suspect, rmq1}, maps:get(verdict, aws_node_health:analyze(#{}, Window))).

%% Regression for the "present-but-empty own row satisfies the P3 guard" bug: a
%% just-restarted node can gossip an empty own row (#{}) before it observes any
%% peer. A presence-only guard treats that as present, but own_outbound_min
%% still reads 0.0 (no peer views), so an elevated candidate could dominate the
%% zero and P3 would fire {suspect, N}. The guard must treat a present-but-empty
%% row like an absent one.
p3_requires_other_nodes_own_rows_nonempty_test() ->
    %% rmq1 is bidirectionally elevated (inbound 0.6, own outbound 0.45 to both
    %% peers). rmq2's own row is PRESENT but EMPTY, so its own_outbound_min is
    %% 0.0 - the same "no data" zero as an absent row. Before the fix rmq1 would
    %% dominate that zero and P3 would misattribute the congestion to rmq1.
    Snapshot = #{
        rmq0 => #{rmq1 => 0.6, rmq2 => 0.1},
        rmq1 => #{rmq0 => 0.45, rmq2 => 0.45},
        rmq2 => #{}
    },
    Window = lists:duplicate(30, Snapshot),
    ?assertNotEqual({suspect, rmq1}, maps:get(verdict, aws_node_health:analyze(#{}, Window))).

%% Regression for the "attribute at <3 observed nodes" hazard: the scorer's
%% cross-check majority relies on at least 3 nodes, so during a rolling restart
%% (matrix transiently drops to 2 observed nodes) any attribution is unreliable.
%% Return clean rather than emit a nonsense verdict.
under_three_nodes_returns_clean_test() ->
    TwoNode = #{
        rmq0 => #{rmq1 => 1.0},
        rmq1 => #{rmq0 => 1.0}
    },
    Window = lists:duplicate(30, TwoNode),
    ?assertEqual(clean, maps:get(verdict, aws_node_health:analyze(#{}, Window))).

%% Behaviour pin above the calibrated three-node topology (see NODE_HEALTH.md):
%% the detector is designed for three-node clusters, but a clear single-node
%% fault on a four-node cluster is still attributed via P2, which needs only a
%% wide margin over the next node rather than the P1/P3 all-other-nodes gates.
%% A regression guard for >3-node behaviour, not a support guarantee.
four_node_clear_fault_is_attributed_test() ->
    Snapshot = #{
        rmq1 => #{rmq0 => 1.0, rmq2 => 0.0, rmq3 => 0.0},
        rmq2 => #{rmq0 => 1.0, rmq1 => 0.0, rmq3 => 0.0},
        rmq3 => #{rmq0 => 1.0, rmq1 => 0.0, rmq2 => 0.0}
    },
    Window = lists:duplicate(30, Snapshot),
    ?assertEqual({suspect, rmq0}, maps:get(verdict, aws_node_health:analyze(#{}, Window))).

%% When the verdict is clean, no peer's confidence may be non-zero, even if the
%% candidate was mildly elevated (below the sustained fraction).
clean_verdict_reports_zero_confidence_test() ->
    Elevated = #{rmq1 => #{rmq0 => 0.6, rmq2 => 0.0}, rmq2 => #{rmq0 => 0.6, rmq1 => 0.0}},
    Quiet = #{rmq1 => #{rmq0 => 0.0, rmq2 => 0.0}, rmq2 => #{rmq0 => 0.0, rmq1 => 0.0}},
    Window = lists:duplicate(3, Elevated) ++ lists:duplicate(7, Quiet),
    #{verdict := Verdict, scores := Scores} = aws_node_health:analyze(#{}, Window),
    ?assertEqual(clean, Verdict),
    ?assertEqual(0.0, maps:get(confidence, maps:get(rmq0, Scores))).

%% P3 (bidirectional): under cluster-wide masking the suspect's inbound hovers at
%% the extreme threshold (so P2's fraction starves) and a background-elevated peer
%% compresses the margin (so P2's margin fails) -- yet rmq0 sees EVERY peer
%% degraded in its own row (bidirectional), which a healthy node would not. P3
%% must attribute rmq0. Mirrors the in-vivo node1@42%-over-6% case.
bidirectional_masked_fault_is_attributed_via_p3_test() ->
    %% rmq0 is the faulty node: both healthy peers see it high (inbound) and it
    %% sees BOTH peers degraded in its own row (bidirectional), while the two
    %% healthy nodes each see the culprit high but each other low -- so rmq0's own
    %% outbound clearly dominates.
    A = #{
        rmq1 => #{rmq0 => 0.96, rmq2 => 0.12},
        rmq0 => #{rmq1 => 0.60, rmq2 => 0.65},
        rmq2 => #{rmq0 => 0.94, rmq1 => 0.12}
    },
    B = #{
        rmq1 => #{rmq0 => 0.84, rmq2 => 0.12},
        rmq0 => #{rmq1 => 0.60, rmq2 => 0.65},
        rmq2 => #{rmq0 => 0.85, rmq1 => 0.12}
    },
    Window = lists:duplicate(15, A) ++ lists:duplicate(15, B),
    ?assertEqual({suspect, rmq0}, maps:get(verdict, aws_node_health:analyze(#{}, Window))).

%% Uniform cluster-wide congestion: every node sees every peer degraded, so all
%% are roughly equally bidirectional and none dominates. P3 must NOT single out a
%% node -- the verdict is cluster_wide. This is the regression for the in-vivo
%% uniform-loss false positive that the relative (dominance) test fixes.
uniform_congestion_all_bidirectional_is_not_attributed_test() ->
    A = #{
        rmq0 => #{rmq1 => 0.55, rmq2 => 0.60},
        rmq1 => #{rmq0 => 0.58, rmq2 => 0.62},
        rmq2 => #{rmq0 => 0.57, rmq1 => 0.59}
    },
    B = #{
        rmq0 => #{rmq1 => 0.62, rmq2 => 0.56},
        rmq1 => #{rmq0 => 0.60, rmq2 => 0.58},
        rmq2 => #{rmq0 => 0.61, rmq1 => 0.57}
    },
    Window = lists:duplicate(15, A) ++ lists:duplicate(15, B),
    ?assertEqual(cluster_wide, maps:get(verdict, aws_node_health:analyze(#{}, Window))).

%% A congestion-elevated but healthy node reads high inbound (same as the mild
%% fault above) but sees its own peers normally -- its own row is low, so it is
%% not bidirectional and P3 must NOT fire. This is the false positive that simply
%% lowering the inbound thresholds would cause.
congestion_elevated_healthy_node_is_not_attributed_test() ->
    A = #{
        rmq1 => #{rmq0 => 0.95, rmq2 => 0.16},
        rmq0 => #{rmq1 => 0.17, rmq2 => 0.17},
        rmq2 => #{rmq0 => 0.93, rmq1 => 0.16}
    },
    B = #{
        rmq1 => #{rmq0 => 0.86, rmq2 => 0.16},
        rmq0 => #{rmq1 => 0.17, rmq2 => 0.17},
        rmq2 => #{rmq0 => 0.87, rmq1 => 0.16}
    },
    Window = lists:duplicate(15, A) ++ lists:duplicate(15, B),
    ?assertEqual(clean, maps:get(verdict, aws_node_health:analyze(#{}, Window))).

%% P3 needs the suspect's own gossiped row to confirm bidirectionality. When that
%% row is absent (its gossip never arrived) P3 cannot fire, and with the other
%% paths also not firing the verdict is clean rather than a guess.
p3_requires_suspect_own_row_test() ->
    A = #{rmq1 => #{rmq0 => 0.96, rmq2 => 0.10}, rmq2 => #{rmq0 => 0.94, rmq1 => 0.10}},
    B = #{rmq1 => #{rmq0 => 0.84, rmq2 => 0.10}, rmq2 => #{rmq0 => 0.85, rmq1 => 0.10}},
    Window = lists:duplicate(15, A) ++ lists:duplicate(15, B),
    ?assertEqual(clean, maps:get(verdict, aws_node_health:analyze(#{}, Window))).

%% Continuous-loss hand-off, part 1 of 2 (sustained phase). In vivo a continuous
%% ~50% loss fault pins the failure-detector probability high: the inbound series
%% is extreme across the whole window with no oscillation, so the flap count
%% decays to zero and P1 can no longer fire. P2 must keep holding the suspect on
%% the sustained-extreme fraction alone - this is the regression for the tail
%% under-attribution scare (a degraded node reading `clean` once its flaps age
%% out), which measurement showed does not happen. The fault is also unidirectional
%% at the detector (single-interface egress loss): rmq0 still sees its own peers
%% normally, so its own-outbound row is low and P3 correctly abstains. The
%% confidence equals the extreme fraction (1.0), P2's signature - not the flap
%% ratio (P1) or an own-outbound value (P3) - which pins the attributing path
%% through the public result.
sustained_egress_fault_is_held_via_p2_without_flaps_test() ->
    Snapshot = #{
        rmq1 => #{rmq0 => 1.0, rmq2 => 0.0},
        rmq2 => #{rmq0 => 1.0, rmq1 => 0.0},
        %% rmq0's own row: it sees both peers fine (egress-only, not bidirectional).
        rmq0 => #{rmq1 => 0.1, rmq2 => 0.1}
    },
    Window = lists:duplicate(30, Snapshot),
    #{verdict := Verdict, scores := Scores} = aws_node_health:analyze(#{}, Window),
    ?assertEqual({suspect, rmq0}, Verdict),
    ?assertEqual(1.0, maps:get(confidence, maps:get(rmq0, Scores))).

%% Continuous-loss hand-off, part 2 of 2 (onset phase). Packet loss is stochastic,
%% so at the onset of a continuous fault the probability oscillates across the
%% extreme threshold before it pins high. Those crossings trip P1 within a few
%% seconds - well before the extreme fraction can fill P2's gate. Here rmq0
%% crosses twice (flap_min) while the extreme fraction is far below extreme_frac,
%% so P2 cannot fire yet; P1 attributes the onset. The confidence equals the flap
%% ratio (flaps / (2 * flap_min) = 0.5), P1's signature, distinct from the P2
%% fraction the sustained phase above reports - together the two tests pin the
%% onset -> sustained hand-off with no attribution gap.
continuous_loss_onset_is_attributed_via_p1_test() ->
    ExtremeView = #{
        rmq1 => #{rmq0 => 1.0, rmq2 => 0.0},
        rmq2 => #{rmq0 => 1.0, rmq1 => 0.0}
    },
    QuietView = #{
        rmq1 => #{rmq0 => 0.0, rmq2 => 0.0},
        rmq2 => #{rmq0 => 0.0, rmq1 => 0.0}
    },
    %% Newest-first window; chronological rmq0 series is [0 x27, 1, 0, 1] - two
    %% upward crossings (flap_min), extreme fraction 2/30, far below extreme_frac.
    Window = [ExtremeView, QuietView, ExtremeView] ++ lists:duplicate(27, QuietView),
    #{verdict := Verdict, scores := Scores} = aws_node_health:analyze(#{}, Window),
    ?assertEqual({suspect, rmq0}, Verdict),
    ?assertEqual(0.5, maps:get(confidence, maps:get(rmq0, Scores))).
