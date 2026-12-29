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
%% snapshot. No stall counts are sent, so the stall check never stops P2 or
%% P3.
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

%% The faulty node F sees its peers at 1.0, and they see it at 0.5 and each other
%% at 0.0.
bidirectional(F, [P, Q]) ->
    #{F => #{P => 1.0, Q => 1.0}, P => #{F => 0.5, Q => 0.0}, Q => #{F => 0.5, P => 0.0}}.

%% F and G tie on the highest median, and F's own outbound leads.
p3_candidate_does_not_depend_on_node_names_test() ->
    [
        ?assertEqual(
            {suspect, F},
            verdict(
                lists:duplicate(30, #{
                    F => #{G => 1.0, H => 1.0},
                    G => #{F => 0.5, H => 0.0},
                    H => #{F => 0.5, G => 0.5}
                })
            )
        )
     || [F, G, H] <- permutations([rmq0, rmq1, rmq2])
    ].

%% Until it has samples from half the window, a dominant node is not named,
%% whichever name it has.
p3_waits_for_half_the_window_test() ->
    [
        begin
            W = fun(N) -> lists:duplicate(N, bidirectional(F, Ps)) end,
            V = fun(N) -> maps:get(verdict, aws_node_health:analyze(#{window => 30}, W(N))) end,
            ?assertEqual([clean, clean, clean, {suspect, F}], [V(1), V(10), V(14), V(15)])
        end
     || {F, Ps} <- [{rmq0, [rmq1, rmq2]}, {rmq1, [rmq0, rmq2]}, {rmq2, [rmq0, rmq1]}]
    ].

verdict(Window) ->
    verdict(#{}, Window).

verdict(Config, Window) ->
    maps:get(verdict, aws_node_health:analyze(Config#{window => 30}, Window)).

%% F's view of its peers must not make a fault that P3 does not name read as
%% `cluster_wide`, whichever name F has.
unnamed_bidirectional_fault_is_not_cluster_wide_test() ->
    [
        ?assertEqual(
            clean,
            maps:get(
                verdict,
                aws_node_health:analyze(
                    #{window => 30, bidir_inbound => 0.6},
                    lists:duplicate(30, bidirectional(F, Ps))
                )
            )
        )
     || {F, Ps} <- [{rmq0, [rmq1, rmq2]}, {rmq1, [rmq0, rmq2]}, {rmq2, [rmq0, rmq1]}]
    ].

%% rmq2's row is present but empty, as after a failed sample, so only rmq1
%% reports rmq0.
an_empty_row_does_not_count_as_an_observer_test() ->
    Snapshot = #{
        rmq0 => #{rmq1 => 0.0, rmq2 => 0.0},
        rmq1 => #{rmq0 => 1.0, rmq2 => 0.0},
        rmq2 => #{}
    },
    ?assertEqual(clean, verdict(lists:duplicate(30, Snapshot))).

%% rmq0 has the highest inbound, so P3 is not tried on rmq1, whose own outbound
%% leads.
p3_names_only_the_most_degraded_node_test() ->
    Snapshot = #{
        rmq0 => #{rmq1 => 0.6, rmq2 => 0.45},
        rmq1 => #{rmq0 => 0.95, rmq2 => 0.95},
        rmq2 => #{rmq0 => 0.6, rmq1 => 0.55}
    },
    ?assertEqual(cluster_wide, verdict(lists:duplicate(30, Snapshot))).

%% rmq0 has an egress-only fault and sees its peers as healthy, while rmq1 and
%% rmq2 see each other at 0.6.
egress_fault_with_a_congested_background_is_named_test() ->
    Snapshot = #{
        rmq0 => #{rmq1 => 0.0, rmq2 => 0.0},
        rmq1 => #{rmq0 => 1.0, rmq2 => 0.6},
        rmq2 => #{rmq0 => 1.0, rmq1 => 0.6}
    },
    ?assertEqual({suspect, rmq0}, verdict(lists:duplicate(30, Snapshot))).

%% rmq0 sees rmq1 as degraded, which must not narrow rmq0's own margin.
the_faulty_node_view_does_not_narrow_its_margin_test() ->
    Snapshot = #{
        rmq0 => #{rmq1 => 1.0, rmq2 => 0.0},
        rmq1 => #{rmq0 => 1.0, rmq2 => 0.0},
        rmq2 => #{rmq0 => 1.0, rmq1 => 0.2}
    },
    ?assertEqual({suspect, rmq0}, verdict(lists:duplicate(30, Snapshot))).

%% Only rmq1 reports rmq0 as degraded. rmq2's row appears in one snapshot, where
%% it sees rmq0 as healthy.
a_second_observer_in_one_snapshot_does_not_name_a_node_test() ->
    One = #{rmq0 => #{rmq1 => 0.0, rmq2 => 0.0}, rmq1 => #{rmq0 => 1.0, rmq2 => 0.0}},
    Two = One#{rmq2 => #{rmq0 => 0.0, rmq1 => 0.0}},
    ?assertEqual(clean, verdict(lists:duplicate(29, One) ++ [Two])).

%% Only rmq1 sees rmq0, and that view flaps or shows a fault in both directions.
one_observer_never_names_a_node_through_p1_or_p3_test() ->
    Row = fun(P) ->
        #{
            rmq0 => #{rmq1 => 0.8, rmq2 => 0.8},
            rmq1 => #{rmq0 => P, rmq2 => 0.1},
            rmq2 => #{rmq1 => 0.1}
        }
    end,
    ?assertEqual(clean, verdict([Row(1.0), Row(0.0), Row(1.0)] ++ lists:duplicate(27, Row(0.0)))),
    ?assertEqual(clean, verdict(lists:duplicate(30, Row(0.8)))).

%% rmq3 is in rmq0's row only, so it cannot be named and must not hide rmq1.
a_node_with_one_observer_does_not_change_the_verdict_test() ->
    Snapshot = #{
        rmq0 => #{rmq1 => 1.0, rmq2 => 0.0},
        rmq1 => #{rmq0 => 0.0, rmq2 => 0.0},
        rmq2 => #{rmq0 => 0.0, rmq1 => 1.0}
    },
    ?assertEqual({suspect, rmq1}, verdict(lists:duplicate(30, Snapshot))),
    Extra = Snapshot#{rmq0 => #{rmq1 => 1.0, rmq2 => 0.0, rmq3 => 1.0}},
    ?assertEqual({suspect, rmq1}, verdict(lists:duplicate(30, Extra))).

%% rmq1's median is 0.6000000000000001 and rmq0's is 0.6, which is a tie, so P3
%% is tried on rmq0, whose own outbound leads.
p3_treats_medians_within_rounding_as_tied_test() ->
    S = fun(P) ->
        #{
            rmq0 => #{rmq1 => 1.0, rmq2 => 1.0},
            rmq1 => #{rmq0 => 0.6, rmq2 => 0.0},
            rmq2 => #{rmq0 => 0.6, rmq1 => P}
        }
    end,
    ?assertEqual({suspect, rmq0}, verdict(lists:append(lists:duplicate(15, [S(0.8), S(0.4)])))).

%% The window is full, but only 10 of its snapshots carry two views of rmq0.
p3_waits_for_samples_of_the_candidate_test() ->
    Fault = bidirectional(rmq0, [rmq1, rmq2]),
    Sparse = Fault#{rmq2 => #{rmq1 => 0.0}},
    ?assertEqual(clean, verdict(lists:duplicate(10, Fault) ++ lists:duplicate(20, Sparse))).

%% The healthy nodes see each other at 0.001 rather than exactly 0.0.
p3_names_a_bidirectional_fault_over_a_noisy_background_test() ->
    [
        ?assertEqual(
            {suspect, F},
            verdict(
                lists:duplicate(
                    30,
                    maps:map(
                        fun
                            (O, V) when O =:= F -> V;
                            (_, V) ->
                                maps:map(
                                    fun
                                        (T, X) when T =:= F -> X;
                                        (_, _) -> 0.001
                                    end,
                                    V
                                )
                        end,
                        bidirectional(F, Ps)
                    )
                )
            )
        )
     || {F, Ps} <- [{rmq0, [rmq1, rmq2]}, {rmq1, [rmq0, rmq2]}, {rmq2, [rmq0, rmq1]}]
    ].

%% rmq0 bursts twice and sees its peers at 0.0, while rmq1 and rmq2 see each
%% other at 0.06.
p1_names_an_egress_flapper_over_a_quiet_background_test() ->
    S = fun(In) ->
        #{
            rmq0 => #{rmq1 => 0.0, rmq2 => 0.0},
            rmq1 => #{rmq0 => In, rmq2 => 0.06},
            rmq2 => #{rmq0 => In, rmq1 => 0.06}
        }
    end,
    ?assertEqual({suspect, rmq0}, verdict([S(1.0), S(0.0), S(1.0)] ++ lists:duplicate(27, S(0.0)))).

%% rmq0 bursts at the newest snapshot and the third newest. Others is the
%% background between all three nodes in the newest Span snapshots, and Older
%% the background in the snapshot after those.
p1_span_window(Others, Span, Older) ->
    S = fun(In, Bg) ->
        #{
            rmq0 => #{rmq1 => Bg, rmq2 => Bg},
            rmq1 => #{rmq0 => In, rmq2 => Bg},
            rmq2 => #{rmq0 => In, rmq1 => Bg}
        }
    end,
    Newest = [S(1.0, Others), S(0.0, Others), S(1.0, Others), S(0.0, Others)],
    lists:sublist(Newest, Span) ++ [S(0.0, Older)] ++ lists:duplicate(29 - Span, S(0.0, 0.0)).

%% The other nodes are judged over the span, so an elevated background there is
%% not diluted by quiet history, and the span reaches the sample the oldest
%% crossing starts from.
p1_judges_the_other_nodes_over_the_crossing_span_test() ->
    Strict = #{pristine_extreme_max => 0},
    ?assertEqual({suspect, rmq0}, verdict(p1_span_window(0.0, 3, 0.0))),
    ?assertEqual(clean, verdict(p1_span_window(0.3, 4, 0.0))),
    ?assertEqual(clean, verdict(Strict, p1_span_window(0.0, 3, 0.95))).

%% Light background loss puts a few of the other nodes' samples at `extreme`.
p1_allows_a_few_extreme_samples_of_the_other_nodes_test() ->
    ?assertEqual({suspect, rmq0}, verdict(p1_span_window(0.0, 3, 0.95))),
    ?assertEqual(clean, verdict(p1_span_window(0.95, 3, 0.0))).

%% A snapshot with no views of rmq0 sits inside its oldest crossing.
p1_span_bridges_a_snapshot_without_views_test() ->
    S = fun(In, Bg) ->
        #{
            rmq0 => #{rmq1 => Bg, rmq2 => Bg},
            rmq1 => #{rmq0 => In, rmq2 => Bg},
            rmq2 => #{rmq0 => In, rmq1 => Bg}
        }
    end,
    Gap = #{rmq0 => #{rmq1 => 0.0, rmq2 => 0.0}, rmq1 => #{}, rmq2 => #{}},
    ?assertEqual(
        clean,
        verdict(
            #{pristine_extreme_max => 0},
            [S(1.0, 0.0), S(0.0, 0.0), S(1.0, 0.0), Gap, S(0.0, 0.95)] ++
                lists:duplicate(25, S(0.0, 0.0))
        )
    ).

%% A bad link between rmq0 and rmq1, while rmq2's row is in only two snapshots.
a_sparse_third_row_does_not_name_one_end_of_a_bad_link_test() ->
    Link = #{rmq0 => #{rmq1 => 0.95, rmq2 => 0.0}, rmq1 => #{rmq0 => 1.0, rmq2 => 0.0}},
    Full = Link#{rmq2 => #{rmq0 => 0.0, rmq1 => 0.0}},
    ?assertEqual(clean, verdict(lists:duplicate(28, Link) ++ [Full, Full])).

path(Window) ->
    maps:get(path, aws_node_health:analyze(#{window => 30}, Window)).

firing_path_is_reported_test() ->
    Sustained = #{
        rmq0 => #{rmq1 => 0.0, rmq2 => 0.0},
        rmq1 => #{rmq0 => 1.0, rmq2 => 0.0},
        rmq2 => #{rmq0 => 1.0, rmq1 => 0.0}
    },
    Flapping =
        [onset(1.0, 0.0), onset(0.0, 0.0), onset(1.0, 0.0)] ++
            lists:duplicate(27, onset(0.0, 0.0)),
    ?assertEqual(
        [p2, p3, p1, none, none],
        [
            path(lists:duplicate(30, Sustained)),
            path(lists:duplicate(30, bidirectional(rmq0, [rmq1, rmq2]))),
            path(Flapping),
            path(lists:duplicate(30, onset(0.0, 0.0))),
            path(lists:duplicate(30, uniform(0.9)))
        ]
    ),
    ?assertEqual(cluster_wide, verdict(lists:duplicate(30, uniform(0.9)))).

%% rmq0 leads every other node by P2's margin, as under uniform loss when
%% one node's links happen to stall the most.
uniform_leader() ->
    #{
        rmq0 => #{rmq1 => 1.0, rmq2 => 1.0},
        rmq1 => #{rmq0 => 1.0, rmq2 => 0.5},
        rmq2 => #{rmq0 => 1.0, rmq1 => 0.5}
    }.

stalled_verdict(Stalls) ->
    Config = #{window => 30, stalls => Stalls},
    maps:get(verdict, aws_node_health:analyze(Config, lists:duplicate(30, uniform_leader()))).

stalls_between_the_other_nodes_stop_p2_and_p3_test() ->
    ?assertEqual({suspect, rmq0}, stalled_verdict(#{})),
    ?assertEqual({suspect, rmq0}, stalled_verdict(#{rmq1 => #{rmq2 => 1}})),
    ?assertEqual(
        {suspect, rmq0}, stalled_verdict(#{rmq0 => #{rmq1 => 5}, rmq1 => #{rmq0 => 5}})
    ),
    ?assertEqual(
        {suspect, rmq0}, stalled_verdict(#{rmq1 => #{rmq2 => 1}, rmq2 => #{rmq1 => 1}})
    ),
    ?assertEqual(cluster_wide, stalled_verdict(#{rmq2 => #{rmq1 => 2}})),
    ?assertEqual(cluster_wide, stalled_verdict(#{rmq1 => #{rmq2 => 2}})),
    ?assertEqual(
        cluster_wide,
        stalled_verdict(#{
            rmq0 => #{rmq1 => 3, rmq2 => 3}, rmq1 => #{rmq0 => 3, rmq2 => 2}, rmq2 => #{rmq0 => 2}
        })
    ).

%% A single faulty node on a congested background stalls each direction of its
%% own links more than the background stalls the others.
stalls_on_every_link_of_the_suspect_keep_p2_and_p3_test() ->
    ?assertEqual(
        {suspect, rmq0},
        stalled_verdict(#{
            rmq0 => #{rmq1 => 3, rmq2 => 3}, rmq1 => #{rmq0 => 3, rmq2 => 2}, rmq2 => #{rmq0 => 3}
        })
    ).

uniform(P) ->
    #{
        rmq0 => #{rmq1 => P, rmq2 => P},
        rmq1 => #{rmq0 => P, rmq2 => P},
        rmq2 => #{rmq0 => P, rmq1 => P}
    }.

%% With rmq0's row empty, P2 scores rmq1 and rmq2 from one view each, at 0.95,
%% so rmq0 doesn't lead them. The cluster-wide guard doesn't count them, so the
%% congestion reads `clean`.
an_empty_row_does_not_give_p2_its_margin_test() ->
    Snapshot = #{
        rmq0 => #{}, rmq1 => #{rmq0 => 0.95, rmq2 => 0.95}, rmq2 => #{rmq0 => 0.95, rmq1 => 0.95}
    },
    ?assertEqual(clean, verdict(lists:duplicate(30, Snapshot))).

%% rmq2's row is empty in 7 of 30 snapshots, which leaves rmq0 with 23 samples,
%% all extreme.
gaps_in_one_row_do_not_drop_a_p2_fault_test() ->
    Full = #{
        rmq0 => #{rmq1 => 0.0, rmq2 => 0.0},
        rmq1 => #{rmq0 => 1.0, rmq2 => 0.0},
        rmq2 => #{rmq0 => 1.0, rmq1 => 0.0}
    },
    Gap = Full#{rmq2 => #{}},
    ?assertEqual({suspect, rmq0}, verdict(lists:duplicate(7, Gap) ++ lists:duplicate(23, Full))).

%% In five nodes a sample needs three views, so two observers can't name a node.
five_nodes_need_three_observers_test() ->
    Nodes = [rmq0, rmq1, rmq2, rmq3, rmq4],
    Quiet = #{O => #{N => 0.0 || N <- Nodes, N =/= O} || O <- Nodes},
    Faulty = Quiet#{
        rmq1 => #{N => 1.0 || N <- Nodes, N =/= rmq1},
        rmq3 => (maps:get(rmq3, Quiet))#{rmq0 => 1.0}
    },
    TwoLinks = Quiet#{
        rmq0 => (maps:get(rmq0, Quiet))#{rmq1 => 1.0, rmq2 => 1.0},
        rmq1 => (maps:get(rmq1, Quiet))#{rmq0 => 1.0},
        rmq2 => (maps:get(rmq2, Quiet))#{rmq0 => 1.0}
    },
    ?assertEqual(clean, verdict(lists:duplicate(30, Faulty))),
    ?assertEqual(clean, verdict(lists:duplicate(30, TwoLinks))).

%% rmq0 sees both peers at 1.0, so rmq2 is the only other observer of rmq1, and
%% rmq1's flaps in rmq2's row alone don't name it.
a_saturated_row_does_not_give_p1_a_second_view_test() ->
    S = fun(P) ->
        #{
            rmq0 => #{rmq1 => 1.0, rmq2 => 1.0},
            rmq1 => #{rmq0 => 0.0, rmq2 => 0.0},
            rmq2 => #{rmq0 => 0.0, rmq1 => P}
        }
    end,
    ?assertEqual(clean, verdict([S(1.0), S(0.0), S(1.0)] ++ lists:duplicate(27, S(0.0)))),
    Swap = fun(P) ->
        #{
            rmq1 => #{rmq0 => 1.0, rmq2 => 1.0},
            rmq0 => #{rmq1 => 0.0, rmq2 => 0.0},
            rmq2 => #{rmq1 => 0.0, rmq0 => P}
        }
    end,
    ?assertEqual(
        clean, verdict([Swap(1.0), Swap(0.0), Swap(1.0)] ++ lists:duplicate(27, Swap(0.0)))
    ).

%% rmq3 appears in one row of one snapshot and has no row of its own, so it
%% doesn't stop P3.
a_node_without_a_row_does_not_veto_p3_test() ->
    B = bidirectional(rmq0, [rmq1, rmq2]),
    Extra = B#{rmq1 => (maps:get(rmq1, B))#{rmq3 => 0.0}},
    ?assertEqual({suspect, rmq0}, verdict([Extra | lists:duplicate(29, B)])).

quiet3() ->
    #{
        rmq0 => #{rmq1 => 0.0, rmq2 => 0.0},
        rmq1 => #{rmq0 => 0.0, rmq2 => 0.0},
        rmq2 => #{rmq0 => 0.0, rmq1 => 0.0}
    }.

fault3() ->
    #{
        rmq0 => #{rmq1 => 0.0, rmq2 => 0.0},
        rmq1 => #{rmq0 => 1.0, rmq2 => 0.0},
        rmq2 => #{rmq0 => 1.0, rmq1 => 0.0}
    }.

%% Samples of rmq1 and rmq2 from before rmq0's row emptied don't give P2 its
%% margin.
older_samples_do_not_give_p2_its_margin_test() ->
    Empty = #{
        rmq0 => #{}, rmq1 => #{rmq0 => 0.95, rmq2 => 0.95}, rmq2 => #{rmq0 => 0.95, rmq1 => 0.95}
    },
    [
        ?assertNotMatch({suspect, _}, verdict(lists:duplicate(K, Empty) ++ [quiet3()]))
     || K <- [24, 25, 27, 29]
    ].

p2_names_a_fault_whose_own_row_is_missing_test() ->
    Fault = maps:remove(rmq0, fault3()),
    ?assertEqual({suspect, rmq0}, verdict(lists:duplicate(30, Fault))),
    ?assertEqual({suspect, rmq0}, verdict(lists:duplicate(30, Fault#{rmq0 => #{}}))).

%% rmq2's row is empty after rmq0 recovers, so rmq0 has one observer, which sees
%% it at 0.0.
recovery_seen_by_one_observer_counts_against_p2_test() ->
    Recovered = (quiet3())#{rmq2 => #{}},
    ?assertEqual(clean, verdict(lists:duplicate(18, Recovered) ++ lists:duplicate(12, fault3()))).

%% Y's second crossing rests on R's saturated row. X flaps on its own and is
%% named, whatever names the four nodes have.
p1_does_not_lower_a_sample_by_dropping_a_saturated_row_test() ->
    Names = [rmq0, rmq1, rmq2, rmq3],
    [
        begin
            Quiet = #{O => #{N => 0.0 || N <- Names, N =/= O} || O <- Names},
            See = fun(Snap, Observers, N) ->
                lists:foldl(
                    fun(O, Acc) -> Acc#{O => (maps:get(O, Acc))#{N => 1.0}} end, Snap, Observers
                )
            end,
            Tick = fun(T) ->
                S0 =
                    case T >= 11 andalso T =< 15 of
                        true -> See(Quiet, [R, S], Y);
                        false -> Quiet
                    end,
                S1 =
                    case T of
                        12 -> S0#{R => #{N => 1.0 || N <- Names, N =/= R}};
                        _ -> S0
                    end,
                case T of
                    25 -> See(S1, [Y, S], X);
                    27 -> See(S1, [Y, S], X);
                    _ -> S1
                end
            end,
            ?assertEqual({suspect, X}, verdict([Tick(T) || T <- lists:seq(30, 1, -1)]))
        end
     || [X, Y, R, S] <- permutations(Names)
    ].

permutations([]) -> [[]];
permutations(L) -> [[H | T] || H <- L, T <- permutations(L -- [H])].

%% rmq0 and rmq2 are elevated and P3 holds for rmq0 but waits for samples, so
%% P1 must not name rmq1 meanwhile.
p1_does_not_name_a_node_while_p3_waits_test() ->
    New = fun(I) ->
        {R, Q} =
            case I rem 2 of
                1 -> {1.0, 1.0};
                0 -> {0.8, 0.0}
            end,
        #{
            rmq0 => #{rmq1 => R, rmq2 => 0.8},
            rmq1 => #{rmq0 => 0.0, rmq2 => 0.0},
            rmq2 => #{rmq0 => 0.7, rmq1 => Q}
        }
    end,
    Old = #{
        rmq0 => #{rmq1 => 0.8, rmq2 => 0.8},
        rmq1 => #{rmq0 => 0.7, rmq2 => 0.55},
        rmq2 => #{rmq0 => 0.7, rmq1 => 0.0}
    },
    W = fun(K) -> [New(I) || I <- lists:seq(1, 4)] ++ lists:duplicate(K, Old) end,
    [?assertEqual(clean, verdict(W(K))) || K <- [6, 10]],
    [?assertEqual({suspect, rmq0}, verdict(W(K))) || K <- [11, 26]].

%% rmq1 and rmq2 see rmq0 at In and each other at 0.0.
seen(In) ->
    (quiet3())#{rmq1 => #{rmq0 => In, rmq2 => 0.0}, rmq2 => #{rmq0 => In, rmq1 => 0.0}}.

%% A crossing that rests on a saturated row doesn't stretch P1's span back to
%% rmq2's extreme sample there.
p1_span_skips_a_crossing_on_a_saturated_row_test() ->
    Sat = #{
        rmq0 => #{rmq1 => 0.95, rmq2 => 0.95},
        rmq1 => #{rmq0 => 0.95, rmq2 => 0.95},
        rmq2 => #{rmq0 => 0.95, rmq1 => 0.0}
    },
    ?assertEqual(
        {suspect, rmq0},
        verdict([seen(1.0), seen(0.0), seen(1.0), seen(0.0), Sat | lists:duplicate(25, seen(0.0))])
    ).

%% rmq1's flaps rest on rmq2's saturated row, but they still count against P1
%% naming rmq0.
p1_others_flaps_count_saturated_rows_test() ->
    T = fun(In) ->
        #{
            rmq0 => #{rmq1 => In, rmq2 => 0.0},
            rmq1 => #{rmq0 => 0.0, rmq2 => 0.0},
            rmq2 => #{rmq0 => 0.95, rmq1 => 0.95}
        }
    end,
    Flaps = [seen(1.0), seen(0.0), seen(1.0), seen(0.0)],
    ?assertEqual(
        clean,
        verdict(
            Flaps ++ lists:duplicate(10, seen(0.0)) ++ [T(1.0), T(0.0), T(1.0), T(0.0)] ++
                lists:duplicate(12, seen(0.0))
        )
    ).

%% Two departed nodes in the oldest snapshot don't raise the views a sample
%% needs in the others.
departed_nodes_do_not_raise_the_views_needed_test() ->
    Nodes = [rmq0, rmq1, rmq2, rmq3, rmq4],
    Older = #{O => #{N => 0.0 || N <- Nodes, N =/= O} || O <- Nodes},
    ?assertEqual({suspect, rmq0}, verdict(lists:duplicate(29, fault3()) ++ [Older])).

%% rmq2 has left, and its last row stays in the oldest snapshots after the
%% snapshots in which it had samples have left the window.
a_departed_nodes_stale_row_does_not_stop_p2_test() ->
    F = #{
        rmq0 => #{rmq1 => 0.0, rmq3 => 0.0},
        rmq1 => #{rmq0 => 1.0, rmq3 => 0.0},
        rmq3 => #{rmq0 => 1.0, rmq1 => 0.0}
    },
    Stale = F#{rmq2 => #{rmq0 => 1.0, rmq1 => 0.0}},
    ?assertEqual({suspect, rmq0}, verdict(lists:duplicate(25, F) ++ lists:duplicate(5, Stale))).

%% rmq2 left while rmq1 saw rmq0 recover, and has just come back.
recovery_seen_while_a_node_was_away_counts_against_p2_test() ->
    Gone = #{rmq0 => #{rmq1 => 0.0}, rmq1 => #{rmq0 => 0.0}},
    ?assertEqual(
        clean,
        verdict(
            lists:duplicate(3, quiet3()) ++ lists:duplicate(15, Gone) ++
                lists:duplicate(12, fault3())
        )
    ).

%% F and G tie on the highest median while F's sample times out, and only F
%% leads by P2's margin.
p2_is_tried_on_every_tied_node_test() ->
    [
        begin
            P = #{
                F => #{G => 1.0, H => 0.0}, G => #{F => 1.0, H => 0.0}, H => #{F => 1.0, G => 1.0}
            },
            M = #{F => #{}, G => #{F => 1.0, H => 0.0}, H => #{F => 1.0, G => 0.0}},
            ?assertEqual({suspect, F}, verdict(lists:duplicate(10, P) ++ lists:duplicate(20, M)))
        end
     || {F, G, H} <- [{rmq0, rmq1, rmq2}, {rmq1, rmq0, rmq2}]
    ].

p3_ignores_a_departed_nodes_stale_row_test() ->
    B = bidirectional(rmq0, [rmq1, rmq2]),
    Stale = B#{rmq3 => #{rmq0 => 0.85, rmq1 => 0.85, rmq2 => 0.85}},
    ?assertEqual({suspect, rmq0}, verdict(lists:duplicate(25, B) ++ lists:duplicate(5, Stale))).

%% P3 holds for rmq0 and waits for samples, with rmq0 the only elevated node.
p1_does_not_name_another_node_while_p3_waits_test() ->
    New = fun(I) ->
        {R, Q} =
            case I rem 2 of
                1 -> {1.0, 1.0};
                0 -> {0.8, 0.0}
            end,
        #{
            rmq0 => #{rmq1 => R, rmq2 => 0.8},
            rmq1 => #{rmq0 => 0.0, rmq2 => 0.0},
            rmq2 => #{rmq0 => 0.7, rmq1 => Q}
        }
    end,
    Old = #{
        rmq0 => #{rmq1 => 0.8, rmq2 => 0.8},
        rmq1 => #{rmq0 => 0.7, rmq2 => 0.3},
        rmq2 => #{rmq0 => 0.7, rmq1 => 0.0}
    },
    ?assertEqual(clean, verdict([New(I) || I <- lists:seq(1, 4)] ++ lists:duplicate(6, Old))).

%% rmq3's row in the newest snapshot gives it an unknown score, which stops P2
%% but doesn't make the window `cluster_wide`.
p2_waiting_on_an_unknown_score_is_not_cluster_wide_test() ->
    S3 = #{
        rmq0 => #{rmq1 => 0.5, rmq2 => 0.5},
        rmq1 => #{rmq0 => 1.0, rmq2 => 0.5},
        rmq2 => #{rmq0 => 1.0, rmq1 => 0.5}
    },
    New = S3#{rmq3 => #{rmq0 => 1.0, rmq1 => 0.5, rmq2 => 0.5}},
    ?assertEqual(clean, verdict([New | lists:duplicate(29, S3)])).

%% rmq0's row lacks rmq2, so P2 scores rmq2 from rmq1's view.
p2_names_a_fault_whose_own_row_lacks_a_peer_test() ->
    W = (fault3())#{rmq0 => #{rmq1 => 0.0}},
    ?assertEqual({suspect, rmq0}, verdict(lists:duplicate(30, W))).

%% rmq1 has a row but no samples, so P2 can't name rmq0 for leading it.
p2_waits_for_a_present_nodes_score_test() ->
    W = (fault3())#{rmq2 => #{rmq0 => 1.0}},
    ?assertEqual(clean, verdict(lists:duplicate(30, W))).

%% rmq2 has left, so the window's older samples don't keep it `cluster_wide`.
two_nodes_left_in_the_newest_snapshot_are_clean_test() ->
    U = #{
        rmq0 => #{rmq1 => 0.9, rmq2 => 0.9},
        rmq1 => #{rmq0 => 0.9, rmq2 => 0.9},
        rmq2 => #{rmq0 => 0.9, rmq1 => 0.9}
    },
    Gone = #{rmq0 => #{rmq1 => 0.9}, rmq1 => #{rmq0 => 0.9}},
    ?assertEqual(cluster_wide, verdict(lists:duplicate(30, U))),
    ?assertEqual(clean, verdict([Gone | lists:duplicate(29, U)])).

%% rmq0's sample times out while it flaps under background loss, so P1 judges
%% rmq1 and rmq2 from one view each.
p1_judges_the_others_when_the_candidates_row_is_empty_test() ->
    S = fun(In, Row) ->
        #{rmq0 => Row, rmq1 => #{rmq0 => In, rmq2 => 0.3}, rmq2 => #{rmq0 => In, rmq1 => 0.3}}
    end,
    Old = S(0.0, #{rmq1 => 0.3, rmq2 => 0.3}),
    ?assertNotMatch(
        {suspect, _},
        verdict([S(1.0, #{}), S(0.0, #{}), S(1.0, #{}), S(0.0, #{}) | lists:duplicate(26, Old)])
    ).

%% rmq3 is a node that only rmq1 reports, in one snapshot.
a_node_with_one_observer_is_left_out_of_p3_test() ->
    S = #{
        rmq0 => #{rmq1 => 0.7, rmq2 => 0.7},
        rmq1 => #{rmq0 => 0.6, rmq2 => 0.6},
        rmq2 => #{rmq0 => 0.6, rmq1 => 0.45}
    },
    Stray = S#{rmq1 => (maps:get(rmq1, S))#{rmq3 => 0.0}},
    ?assertEqual(cluster_wide, verdict(lists:duplicate(30, S))),
    ?assertEqual(cluster_wide, verdict([Stray | lists:duplicate(29, S)])).

a_node_with_one_observer_doesnt_unsaturate_a_row_test() ->
    S = fun(P) ->
        #{
            rmq0 => #{rmq1 => 1.0, rmq2 => 1.0, rmq3 => 0.0},
            rmq1 => #{rmq0 => 0.0, rmq2 => 0.0},
            rmq2 => #{rmq0 => 0.0, rmq1 => P}
        }
    end,
    ?assertEqual(clean, verdict([S(1.0), S(0.0), S(1.0)] ++ lists:duplicate(27, S(0.0)))).

%% rmq1's row is missing and rmq3, which only rmq0 reports, doesn't hide it.
a_node_with_one_observer_doesnt_hide_a_p2_fault_test() ->
    W = #{rmq0 => #{rmq1 => 1.0, rmq2 => 0.0, rmq3 => 1.0}, rmq2 => #{rmq0 => 0.0, rmq1 => 1.0}},
    ?assertEqual({suspect, rmq1}, verdict(lists:duplicate(30, W))).

%% rmq2 was faulty and has been replaced by rmq3.
a_replaced_faulty_node_is_not_named_test() ->
    Fault = #{
        rmq0 => #{rmq1 => 0.0, rmq2 => 1.0},
        rmq1 => #{rmq0 => 0.0, rmq2 => 1.0},
        rmq2 => #{rmq0 => 0.0, rmq1 => 0.0}
    },
    New = #{
        rmq0 => #{rmq1 => 0.0, rmq3 => 0.0},
        rmq1 => #{rmq0 => 0.0, rmq3 => 0.0},
        rmq3 => #{rmq0 => 0.0, rmq1 => 0.0}
    },
    [
        ?assertNotMatch(
            {suspect, rmq2}, verdict(lists:duplicate(K, New) ++ lists:duplicate(30 - K, Fault))
        )
     || K <- [1, 5, 12]
    ].

%% rmq2's score is unknown, so P2 waits for rmq0, and rmq1's flaps in the
%% newest snapshots must not be named meanwhile.
p1_does_not_name_another_node_while_p2_waits_test() ->
    Old = #{
        rmq0 => #{rmq1 => 0.0, rmq2 => 0.0},
        rmq1 => #{rmq0 => 1.0},
        rmq2 => #{rmq0 => 1.0, rmq1 => 0.0}
    },
    New = fun(X) ->
        #{
            rmq0 => #{rmq1 => X, rmq2 => 0.0},
            rmq1 => #{rmq0 => 1.0},
            rmq2 => #{rmq0 => 0.0, rmq1 => X}
        }
    end,
    ?assertNotMatch(
        {suspect, rmq1},
        verdict([New(1.0), New(0.0), New(1.0), New(0.0) | lists:duplicate(26, Old)])
    ).

%% In the older snapshots of five nodes rmq0 has left and only rmq4 reports
%% rmq1, which doesn't make a sample of rmq1 for P2.
p2_fallback_counts_the_candidate_in_the_views_needed_test() ->
    Nodes = [rmq0, rmq1, rmq2, rmq3, rmq4],
    Quiet = #{O => #{N => 0.0 || N <- Nodes, N =/= O} || O <- Nodes},
    Seen = maps:map(
        fun
            (rmq0, V) -> V#{rmq1 => 1.0};
            (rmq4, V) -> V#{rmq0 => 1.0};
            (_, V) -> V#{rmq0 => 1.0, rmq1 => 1.0}
        end,
        Quiet
    ),
    Away = #{
        rmq1 => #{rmq2 => 0.0, rmq3 => 0.0, rmq4 => 0.0},
        rmq2 => #{rmq3 => 0.0, rmq4 => 0.0},
        rmq3 => #{rmq2 => 0.0, rmq4 => 0.0},
        rmq4 => #{rmq1 => 0.0, rmq2 => 0.0, rmq3 => 0.0}
    },
    ?assertNotMatch(
        {suspect, rmq0}, verdict(lists:duplicate(15, Seen) ++ lists:duplicate(15, Away))
    ).

%% rmq2's saturated row and rmq3's view at ticks 5 and 9 are rmq1's only high
%% views, so P1 doesn't name rmq1 from rmq3 alone.
p1_sample_needs_its_backing_views_at_the_sample_test() ->
    Nodes = [rmq0, rmq1, rmq2, rmq3],
    Quiet = #{O => #{N => 0.0 || N <- Nodes, N =/= O} || O <- Nodes},
    Burst = Quiet#{
        rmq2 => #{N => 1.0 || N <- Nodes, N =/= rmq2},
        rmq3 => (maps:get(rmq3, Quiet))#{rmq1 => 1.0}
    },
    W = [
        case T of
            5 -> Burst;
            9 -> Burst;
            _ -> Quiet
        end
     || T <- lists:seq(30, 1, -1)
    ],
    ?assertEqual(clean, verdict(W)).

%% Above three nodes P2's fallback takes the higher of two views, so one
%% elevated link between healthy nodes hides a fault whose own row is missing.
p2_fallback_in_four_nodes_takes_the_higher_view_test() ->
    W = fun(P) ->
        #{
            rmq1 => #{rmq0 => 1.0, rmq2 => P, rmq3 => 0.0},
            rmq2 => #{rmq0 => 1.0, rmq1 => 0.0, rmq3 => 0.0},
            rmq3 => #{rmq0 => 1.0, rmq1 => 0.0, rmq2 => 0.0}
        }
    end,
    ?assertEqual(clean, verdict(lists:duplicate(30, W(0.6)))),
    ?assertEqual({suspect, rmq0}, verdict(lists:duplicate(30, W(0.5)))).

p2_needs_at_least_half_an_odd_window_test() ->
    ?assertEqual(clean, maps:get(verdict, aws_node_health:analyze(#{window => 3}, [fault3()]))).

%% rmq1 and rmq2 see rmq0 at In and see each other at 0.0, and rmq0 sees them at
%% Out.
onset(In, Out) ->
    #{
        rmq0 => #{rmq1 => Out, rmq2 => Out},
        rmq1 => #{rmq0 => In, rmq2 => 0.0},
        rmq2 => #{rmq0 => In, rmq1 => 0.0}
    }.

%% At the onset of a fault in both directions, rmq0's view of its peers must not
%% stop P1 from naming it.
p1_names_a_bidirectional_fault_at_onset_test() ->
    [
        ?assertEqual(
            {suspect, rmq0},
            verdict(
                [onset(1.0, Out), onset(0.0, 0.0), onset(1.0, Out)] ++
                    lists:duplicate(27, onset(0.0, 0.0))
            )
        )
     || Out <- [0.2, 0.5, 1.0]
    ].

%% One node bursts at ticks 2 and 4 and the other at ticks 10 and 14, so both
%% flap as often and neither is named, whichever name sorts first.
equal_flappers_are_not_named_test() ->
    [
        begin
            Burst = fun(N) ->
                #{O => #{P => 0.0 || P <- Ns -- [O]}#{N => 1.0} || O <- Ns -- [N]}#{
                    N => #{P => 0.0 || P <- Ns -- [N]}
                }
            end,
            Quiet = #{O => #{P => 0.0 || P <- Ns -- [O]} || O <- Ns},
            Tick = fun
                (T) when T =:= 2; T =:= 4 -> Burst(First);
                (T) when T =:= 10; T =:= 14 -> Burst(Second);
                (_) -> Quiet
            end,
            ?assertEqual(clean, verdict(lists:reverse([Tick(T) || T <- lists:seq(1, 20)])))
        end
     || {First, Second, Ns} <- [{rmq1, rmq0, [rmq0, rmq1, rmq2]}, {rmq0, rmq1, [rmq0, rmq1, rmq2]}]
    ].

%% One bad link between rmq0 and rmq1, with rmq2 seeing both clean, is neither
%% a single-node fault nor congestion across the cluster.
one_bad_link_is_not_cluster_wide_test() ->
    Snapshot = #{
        rmq0 => #{rmq1 => 1.0, rmq2 => 0.02},
        rmq1 => #{rmq0 => 1.0, rmq2 => 0.02},
        rmq2 => #{rmq0 => 0.02, rmq1 => 0.02}
    },
    ?assertEqual(
        clean,
        maps:get(verdict, aws_node_health:analyze(#{window => 30}, lists:duplicate(30, Snapshot)))
    ).

%% With only rmq0's row in the window, rmq0's view alone must not name rmq1.
one_observer_does_not_name_a_node_test() ->
    Window = lists:duplicate(30, #{rmq0 => #{rmq1 => 1.0, rmq2 => 0.0}}),
    ?assertEqual(clean, maps:get(verdict, aws_node_health:analyze(#{window => 30}, Window))).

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

%% Known gaps: rmq0 is named for 8 ticks at the onset of uniform 8% loss, the
%% faults under background loss are named late and only for part of the fault,
%% rmq0 is named after its fault has ended, and no uniform loss phase is
%% published as `cluster_wide`.
uniform_loss_then_fault_replay_test() ->
    ?assertEqual(
        [
            {baseline, [{clean, 15}]},
            {uniform_8pct, [{clean, 17}, {?RMQ0, 8}, {clean, 50}]},
            {rmq0_40pct, [{clean, 34}, {?RMQ0, 7}, {clean, 37}]},
            {clear, [{clean, 1}, {?RMQ0, 17}, {clean, 48}]}
        ],
        replay(aws_node_health_fixtures:run2(), 3)
    ),
    ?assertEqual(
        [
            {baseline, [{clean, 12}]},
            {uniform_4pct, [{clean, 57}]},
            {rmq0_25pct, [{clean, 25}, {?RMQ0, 38}]},
            {clear, [{?RMQ0, 5}, {clean, 25}]}
        ],
        replay(aws_node_health_fixtures:run3(), 3)
    ).

%% Known gap: under background loss rmq0 is named for 38 of the 57 fault
%% ticks, and named after its fault has ended in both runs.
live_batch_fault_replay_test() ->
    ?assertEqual(
        [
            {baseline, [{clean, 28}]},
            {fault, [{clean, 9}, {?RMQ0, 5}, {clean, 4}, {?RMQ0, 31}, {clean, 6}, {?RMQ0, 2}]},
            {clear, [{?RMQ0, 16}, {clean, 22}]}
        ],
        replay(aws_node_health_fixtures:background_loss_fault())
    ),
    ?assertEqual(
        [
            {baseline, [{clean, 29}]},
            {fault, [{clean, 4}, {?RMQ0, 53}]},
            {clear, [{?RMQ0, 24}, {clean, 11}]}
        ],
        replay(aws_node_health_fixtures:pinned_bidir_fault())
    ).

%% A fault that pins rmq0 at 1.0 from its onset crosses once.
p1_names_a_node_pinned_since_one_crossing_test() ->
    S = fun(In) ->
        #{
            rmq0 => #{rmq1 => 0.0, rmq2 => 0.0},
            rmq1 => #{rmq0 => In, rmq2 => 0.0},
            rmq2 => #{rmq0 => In, rmq1 => 0.0}
        }
    end,
    Gap = #{rmq0 => #{rmq1 => 0.0, rmq2 => 0.0}, rmq1 => #{rmq2 => 0.0}, rmq2 => #{rmq1 => 0.0}},
    Pinned = fun(N) -> lists:duplicate(N, S(1.0)) ++ lists:duplicate(30 - N, S(0.0)) end,
    ?assertEqual({suspect, rmq0}, verdict(Pinned(3))),
    ?assertMatch(
        #{path := p1, scores := #{rmq0 := #{confidence := 0.5}}},
        aws_node_health:analyze(#{window => 30}, Pinned(3))
    ),
    ?assertEqual(clean, verdict(Pinned(2))),
    ?assertEqual(clean, verdict([S(1.0), Gap, S(1.0), S(1.0)] ++ lists:duplicate(26, S(0.0)))).

%% A node that flapped once elsewhere in the window does not hide one pinned
%% since its crossing, whichever name sorts first.
p1_prefers_the_node_pinned_since_one_crossing_test() ->
    S = fun(A, B) ->
        #{
            rmq0 => #{rmq1 => 0.0, rmq2 => B},
            rmq1 => #{rmq0 => A, rmq2 => B},
            rmq2 => #{rmq0 => A, rmq1 => 0.0}
        }
    end,
    W =
        lists:duplicate(4, S(0.0, 1.0)) ++ lists:duplicate(5, S(0.0, 0.0)) ++
            [S(0.95, 0.0)] ++ lists:duplicate(20, S(0.0, 0.0)),
    ?assertEqual({suspect, rmq2}, verdict(W)).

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
    Path = fun(High) -> maps:get(path, aws_node_health:analyze(#{}, W(High))) end,
    ?assertEqual(p2, Path(24)),
    ?assertEqual(p1, Path(23)).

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
%% enough nodes are elevated to satisfy the cluster-wide condition, and a raw
%% cluster_wide is emitted only when no node dominates. These tests pin the
%% order so a future reordering that let cluster_wide pre-empt P2/P3 is caught.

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
        rmq0 => #{rmq1 => 0.75, rmq2 => 0.75},
        rmq1 => #{rmq0 => 0.8, rmq2 => 0.5},
        rmq2 => #{rmq0 => 0.8, rmq1 => 0.5}
    },
    ?assertEqual({suspect, rmq0}, verdict(lists:duplicate(30, Snapshot))),
    ?assertEqual(clean, verdict(lists:duplicate(10, Snapshot))).

empty_window_is_clean_test() ->
    ?assertEqual(
        #{verdict => clean, scores => #{}, path => none},
        aws_node_health:analyze(#{}, [])
    ).

%% A non-empty window whose snapshots carry no observers must not crash.
observerless_window_is_clean_test() ->
    ?assertEqual(
        #{verdict => clean, scores => #{}, path => none},
        aws_node_health:analyze(#{}, [#{}, #{}])
    ).

%% A peer seen in only 2 of 30 snapshots, both extreme, must not be attributed:
%% P2's extreme fraction is over at least half the window, so 2 samples are far
%% below it.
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
%% when another node that has samples lacks its own row.
p3_requires_all_other_nodes_own_rows_present_test() ->
    ?assertEqual(clean, verdict(lists:duplicate(30, maps:remove(rmq3, four_node_p3(#{}))))).

%% Regression for the "present-but-empty own row satisfies the P3 guard" bug: a
%% just-restarted node can gossip an empty own row (#{}) before it observes any
%% peer. A presence-only guard treats that as present, but own_outbound_min
%% still reads 0.0 (no peer views), so an elevated candidate could dominate the
%% zero and P3 would fire {suspect, N}. The guard must treat a present-but-empty
%% row like an absent one.
p3_requires_other_nodes_own_rows_nonempty_test() ->
    ?assertEqual(clean, verdict(lists:duplicate(30, four_node_p3(#{})))).

%% rmq0 sees every peer at 0.6 and rmq1 and rmq2 see it at 0.85, so it dominates
%% their own outbound. rmq3's own row is Rmq3Row.
four_node_p3(Rmq3Row) ->
    #{
        rmq0 => #{rmq1 => 0.6, rmq2 => 0.6, rmq3 => 0.6},
        rmq1 => #{rmq0 => 0.85, rmq2 => 0.1, rmq3 => 0.1},
        rmq2 => #{rmq0 => 0.85, rmq1 => 0.1, rmq3 => 0.1},
        rmq3 => Rmq3Row
    }.

p3_names_a_four_node_fault_once_every_row_is_present_test() ->
    Row = #{rmq0 => 0.85, rmq1 => 0.1, rmq2 => 0.1},
    ?assertEqual({suspect, rmq0}, verdict(lists:duplicate(30, four_node_p3(Row)))).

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
    ?assertMatch(#{verdict := clean, path := none}, aws_node_health:analyze(#{}, Window)).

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

%% rmq1 was named, restarted and came back healthy. While it was away no other
%% node listed it, for the last five ticks next to its stale row.
a_restarted_named_node_is_not_named_again_test() ->
    Fault = #{
        rmq0 => #{rmq1 => 1.0, rmq2 => 0.0},
        rmq1 => #{rmq0 => 0.0, rmq2 => 0.0},
        rmq2 => #{rmq0 => 0.0, rmq1 => 1.0}
    },
    Down = #{rmq0 => #{rmq2 => 0.0}, rmq2 => #{rmq0 => 0.0}},
    StaleDown = Down#{rmq1 => #{rmq0 => 0.0, rmq2 => 0.0}},
    ?assertEqual({suspect, rmq1}, verdict(lists:duplicate(30, Fault))),
    ?assertEqual(
        clean,
        verdict(
            [uniform(0.0)] ++ lists:duplicate(5, Down) ++ lists:duplicate(5, StaleDown) ++
                lists:duplicate(19, Fault)
        )
    ).

%% rmq3 has replaced rmq2, and the survivors' older views of rmq2 don't make
%% rmq3 dominate under uniform congestion.
uniform_congestion_after_a_replacement_is_cluster_wide_test() ->
    U = #{
        rmq0 => #{rmq1 => 1.0, rmq3 => 1.0},
        rmq1 => #{rmq0 => 1.0, rmq3 => 1.0},
        rmq3 => #{rmq0 => 1.0, rmq1 => 1.0}
    },
    ?assertEqual(
        cluster_wide, verdict(lists:duplicate(20, U) ++ lists:duplicate(10, uniform(0.0)))
    ).

%% rmq1 flaps while rmq2 restarts. Its peers see rmq2 at 1.0 for three ticks
%% before it leaves every row.
a_restart_does_not_hide_a_p1_fault_test() ->
    Tick = fun(T) ->
        In1 =
            case T rem 6 of
                R when R =:= 1; R =:= 2 -> 1.0;
                _ -> 0.0
            end,
        if
            T >= 12, T =< 18 ->
                #{rmq0 => #{rmq1 => In1}, rmq1 => #{rmq0 => 0.0}};
            T >= 9, T =< 11 ->
                #{
                    rmq0 => #{rmq1 => In1, rmq2 => 1.0},
                    rmq1 => #{rmq0 => 0.0, rmq2 => 1.0},
                    rmq2 => #{rmq0 => 0.0, rmq1 => In1}
                };
            true ->
                #{
                    rmq0 => #{rmq1 => In1, rmq2 => 0.0},
                    rmq1 => #{rmq0 => 0.0, rmq2 => 0.0},
                    rmq2 => #{rmq0 => 0.0, rmq1 => In1}
                }
        end
    end,
    ?assertEqual({suspect, rmq1}, verdict([Tick(T) || T <- lists:seq(30, 1, -1)])).

%% rmq0's row is empty in the 20 newest snapshots, so rmq1 keeps a median of
%% 1.0 from its older samples while rmq0's sits at 0.95.
p2_is_tried_on_a_node_whose_median_trails_test() ->
    P = #{
        rmq0 => #{rmq1 => 1.0, rmq2 => 0.0},
        rmq1 => #{rmq0 => 0.95, rmq2 => 0.0},
        rmq2 => #{rmq0 => 0.95, rmq1 => 1.0}
    },
    M = P#{rmq0 => #{}, rmq2 => #{rmq0 => 0.95, rmq1 => 0.0}},
    ?assertEqual({suspect, rmq0}, verdict(lists:duplicate(20, M) ++ lists:duplicate(10, P))).

%% rmq0's row is empty, so rmq1's flaps, seen by rmq2 alone, count against P1.
p1_counts_another_nodes_flaps_from_one_view_test() ->
    S = fun(In0, In1) ->
        #{rmq0 => #{}, rmq1 => #{rmq0 => In0, rmq2 => 0.0}, rmq2 => #{rmq0 => In0, rmq1 => In1}}
    end,
    W =
        [S(1.0, 0.0), S(0.0, 0.0), S(1.0, 0.0), S(0.0, 0.0)] ++ lists:duplicate(3, S(0.0, 0.0)) ++
            [S(0.0, 1.0), S(0.0, 0.0), S(0.0, 1.0)] ++ lists:duplicate(20, S(0.0, 0.0)),
    ?assertEqual(clean, verdict(W)).

%% rmq3 has replaced the faulty rmq2, whose older samples don't stop P1 from
%% naming rmq0.
a_departed_nodes_samples_do_not_stop_naming_test() ->
    Fault2 = #{
        rmq0 => #{rmq1 => 0.0, rmq2 => 1.0},
        rmq1 => #{rmq0 => 0.0, rmq2 => 1.0},
        rmq2 => #{rmq0 => 0.0, rmq1 => 0.0}
    },
    S = fun(In) ->
        #{
            rmq0 => #{rmq1 => 0.0, rmq3 => 0.0},
            rmq1 => #{rmq0 => In, rmq3 => 0.0},
            rmq3 => #{rmq0 => In, rmq1 => 0.0}
        }
    end,
    ?assertEqual(
        {suspect, rmq0}, verdict([S(1.0), S(0.0), S(1.0), S(0.0) | lists:duplicate(26, Fault2)])
    ).

%% rmq1 has left without its peers' views of it, so P2 doesn't score it from
%% rmq2's view alone.
p2_does_not_score_a_rowless_peer_from_one_view_test() ->
    A = #{rmq0 => #{rmq2 => 0.0}, rmq2 => #{rmq0 => 1.0, rmq1 => 1.0}},
    ?assertEqual({suspect, rmq0}, verdict(lists:duplicate(16, A) ++ lists:duplicate(14, fault3()))).

%% P3 waits on rmq0 for half the window, and P1 names rmq0 for its flaps.
p1_names_the_node_p3_waits_on_test() ->
    B = fun(In) ->
        #{
            rmq0 => #{rmq1 => 1.0, rmq2 => 1.0},
            rmq1 => #{rmq0 => In, rmq2 => 0.0},
            rmq2 => #{rmq0 => In, rmq1 => 0.0}
        }
    end,
    W = [B(1.0), B(0.0), B(1.0), B(0.0) | lists:duplicate(6, B(1.0))],
    ?assertEqual(clean, verdict(lists:duplicate(10, B(1.0)))),
    ?assertEqual({suspect, rmq0}, verdict(W)).

%% rmq3 is a node that only rmq0 reports, so the newest snapshot has two nodes.
two_nodes_and_a_stray_in_the_newest_snapshot_are_clean_test() ->
    Gone = #{rmq0 => #{rmq1 => 0.9, rmq3 => 0.0}, rmq1 => #{rmq0 => 0.9}},
    ?assertEqual(clean, verdict([Gone | lists:duplicate(29, uniform(0.9))])).

%% rmq3 has joined faulty. rmq1's row lacks rmq0, so rmq0's score is unknown,
%% and the two-node snapshots from before rmq3 joined don't make it known.
p2_fallback_does_not_stand_in_for_a_node_not_yet_joined_test() ->
    F = #{
        rmq0 => #{rmq1 => 0.0, rmq3 => 1.0},
        rmq1 => #{rmq3 => 1.0},
        rmq3 => #{rmq0 => 0.0, rmq1 => 0.0}
    },
    Two = #{rmq0 => #{rmq1 => 0.0}, rmq1 => #{rmq0 => 0.0}},
    ?assertEqual(clean, verdict(lists:duplicate(27, F) ++ lists:duplicate(3, Two))).

%% rmq9 has just joined with an empty row. P3 waits on rmq0 for its row, so P1
%% doesn't name rmq2.
p3_waits_for_a_joining_nodes_row_test() ->
    N = fun(X) ->
        #{
            rmq0 => #{rmq1 => 0.0, rmq2 => X},
            rmq1 => #{rmq0 => 0.0, rmq2 => X},
            rmq2 => #{rmq0 => 0.0, rmq1 => 0.0}
        }
    end,
    Old = #{
        rmq0 => #{rmq1 => 0.8, rmq2 => 0.8},
        rmq1 => #{rmq0 => 0.8, rmq2 => 0.0},
        rmq2 => #{rmq0 => 0.8, rmq1 => 0.0}
    },
    W = [N(0.0), N(1.0), N(0.0) | lists:duplicate(8, Old)],
    ?assertEqual(clean, verdict([N(1.0) | W])),
    ?assertEqual(clean, verdict([(N(1.0))#{rmq9 => #{}} | W])).

%% rmq3 has replaced rmq2, which flapped more than rmq0 does.
a_departed_node_is_not_the_p1_candidate_test() ->
    Old = fun(In) ->
        #{
            rmq0 => #{rmq1 => 0.0, rmq2 => In},
            rmq1 => #{rmq0 => 0.0, rmq2 => In},
            rmq2 => #{rmq0 => 0.0, rmq1 => 0.0}
        }
    end,
    New = fun(In) ->
        #{
            rmq0 => #{rmq1 => 0.0, rmq3 => 0.0},
            rmq1 => #{rmq0 => In, rmq3 => 0.0},
            rmq3 => #{rmq0 => In, rmq1 => 0.0}
        }
    end,
    W =
        [New(1.0), New(0.0), New(1.0)] ++ lists:duplicate(7, New(0.0)) ++
            lists:append(lists:duplicate(5, [Old(1.0), Old(0.0)])) ++ lists:duplicate(10, Old(0.0)),
    ?assertEqual({suspect, rmq0}, verdict(W)).

%% rmq3 has replaced rmq2, whose older samples were elevated, and only rmq0 is
%% elevated now.
a_departed_node_does_not_count_as_elevated_test() ->
    Old = #{
        rmq0 => #{rmq1 => 0.0, rmq2 => 0.7},
        rmq1 => #{rmq0 => 0.7, rmq2 => 0.7},
        rmq2 => #{rmq0 => 0.7, rmq1 => 0.0}
    },
    New = #{
        rmq0 => #{rmq1 => 0.0, rmq3 => 0.0},
        rmq1 => #{rmq0 => 0.7, rmq3 => 0.0},
        rmq3 => #{rmq0 => 0.7, rmq1 => 0.0}
    },
    ?assertEqual(cluster_wide, verdict(lists:duplicate(30, Old))),
    ?assertEqual(clean, verdict(lists:duplicate(10, New) ++ lists:duplicate(20, Old))).

%% P2 waits on rmq0 for rmq1's score, which only rmq0 reports, and P1 names
%% rmq0 for its flaps.
p1_names_the_node_p2_waits_on_test() ->
    S = fun(In) ->
        #{
            rmq0 => #{rmq1 => 0.0, rmq2 => 0.0, rmq3 => 0.0},
            rmq1 => #{rmq0 => In, rmq2 => 0.0, rmq3 => 0.0},
            rmq2 => #{rmq0 => In, rmq3 => 0.0},
            rmq3 => #{rmq0 => In, rmq2 => 0.0}
        }
    end,
    ?assertEqual(clean, verdict(lists:duplicate(30, S(1.0)))),
    ?assertEqual(
        {suspect, rmq0},
        verdict([S(1.0), S(0.0), S(1.0), S(0.0), S(1.0), S(0.0) | lists:duplicate(24, S(1.0))])
    ).
