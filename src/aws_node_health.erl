%% Copyright Amazon.com, Inc. or its affiliates. All Rights Reserved.
%% SPDX-License-Identifier: Apache-2.0
%% vim:ft=erlang:
%% -*- mode: erlang; -*-

%% This module attributes a degraded peer node from a window of per-node
%% peer-down probability snapshots.
%%
%% Each node observes the reachability of its peers (via the node failure
%% detector) as a probability in [0.0, 1.0]. A single node's view is only one
%% row of the picture; the nodes share their rows so that any node holds the
%% full observer x peer matrix. This module consumes a window of those matrices
%% and decides whether one node is the culprit, or whether the degradation is
%% cluster-wide (and so must not be attributed to a single node).
%%
%% The decision is deliberately multi-path, because a single threshold on the
%% suspect's own level cannot work: empirically a real single-node fault and
%% mild cluster-wide congestion on the busiest node produce similar suspect
%% levels, while a heavier real fault produces a much higher one. The paths
%% are:
%%
%%   P1 (isolated): every other node is pristine AND the suspect flaps -- its
%%      probability crosses the extreme threshold repeatedly within the window.
%%      This catches an intermittent/periodic fault whose signal oscillates
%%      rather than pinning high: the loss comes and goes (e.g. bursts of drops
%%      separated by clean intervals), so the detector's probability spikes on
%%      each burst and falls back between them. A fraction-of-time-above-a-
%%      threshold measure starves on that low duty cycle, but each burst still
%%      produces a fresh upward crossing. The tell is that the rest of the
%%      cluster stays quiet while one node keeps spiking. A suspect that crosses
%%      once and stays extreme for `onset_sustain` snapshots is also named.
%%   P2 (extreme): the suspect is extreme for most of the window AND leads the
%%      next node by a wide margin. This catches a sustained fault that pins the
%%      probability high (verified in vivo: continuous ~48% loss keeps the
%%      failure-detector probability pinned near 1.0, it does not re-normalise
%%      downward), even when the other nodes are themselves mildly elevated by
%%      background loss.
%%   P3 (bidirectional): the suspect is elevated inbound AND its own outbound row
%%      shows every peer degraded -- the signature of a single node whose own link
%%      is bad, since its lost ACKs stall its inbound too. This attributes a masked
%%      fault that P2's margin misses under cluster-wide congestion, where a
%%      congestion-elevated healthy node looks identical by inbound level but is
%%      NOT bidirectional (it still sees its own peers normally). It fires only
%%      when the suspect's own outbound DOMINATES every other node's by a margin,
%%      so uniform congestion (where all nodes are roughly equally bidirectional)
%%      is left to the cluster-wide test rather than pinned on one node. It needs
%%      the suspect's own gossiped row to be present, so it complements rather than
%%      replaces P2 (which covers a severe fault whose own row may be missing).
%%
%% Precedence: the two dominant-single-node paths, P2 (sustained-extreme with a
%% wide margin) and P3 (bidirectional dominance), are evaluated BEFORE the
%% cluster-wide guard, so a node that clearly dominates is attributed even when a
%% background peer is also elevated. The cluster-wide guard then catches the
%% symmetric case -- two or more nodes sustained-elevated without one dominant
%% leader -- and reports cluster_wide rather than blaming any node; only the
%% weaker P1 flap path is considered after it.

-module(aws_node_health).

-export([default_config/0, analyze/2]).

-type prob() :: float().
-type view() :: #{node() => prob()}.
-type snapshot() :: #{node() => view()}.
-type verdict() :: clean | cluster_wide | {suspect, node()}.
-type score() :: #{inbound => float(), confidence => float(), suspected => 0 | 1}.
-type path() :: p1 | p2 | p3 | none.
-type result() :: #{verdict => verdict(), scores => #{node() => score()}, path => path()}.

-export_type([snapshot/0, verdict/0, result/0]).

-spec default_config() -> map().
default_config() ->
    %% inbound prob considered elevated (used by the cluster-wide test)
    #{
        elevated => 0.5,
        %% inbound prob considered extreme (P2 threshold and the flap crossing level)
        extreme => 0.9,
        %% a non-suspect node with median inbound below this is quiet
        pristine => 0.05,
        %% P1: min upward crossings of `extreme` by the suspect within the window
        flap_min => 2,
        %% P1: with one crossing, the newest snapshots in which the suspect must
        %% be extreme
        onset_sustain => 3,
        %% P1: the other nodes' samples that may reach `extreme` since the
        %% suspect's oldest crossing
        pristine_extreme_max => 2,
        %% P2: fraction of the suspect's samples, over at least half the window,
        %% that are extreme
        extreme_frac => 0.8,
        %% P2: min lead of suspect over next node
        margin => 0.5,
        %% this many elevated nodes => cluster_wide
        cluster_min_nodes => 2,
        %% P3 (bidirectional isolated fault): the suspect's inbound median must be
        %% at least this...
        bidir_inbound => 0.5,
        %% ...AND the suspect's own view of EVERY peer (the minimum over its own
        %% outbound row) must be at least this. A real single-node fault is
        %% bidirectional -- the faulty node's lost ACKs stall its inbound, so it
        %% sees all peers degraded -- whereas a merely congestion-elevated healthy
        %% node still sees its peers normally. This lets P3 attribute a masked
        %% fault that P2's margin misses, without the false positives that simply
        %% lowering the inbound thresholds would cause.
        bidir_outbound => 0.4,
        %% ...AND the suspect's own outbound must EXCEED every other node's own
        %% outbound by this margin. Under uniform cluster-wide congestion every
        %% node is roughly equally bidirectional, so none dominates and P3 stays
        %% out (the condition is cluster_wide); under a real single-node fault the
        %% culprit sees all peers degraded while the healthy nodes each see one
        %% peer (the culprit) high and the other low, so the culprit's own
        %% outbound clearly dominates. This relative test replaces an absolute
        %% one, which flickered false-positive at borderline uniform loss.
        bidir_margin => 0.2,
        %% P2 and P3 name a node unless a direction of a link among the other
        %% nodes has stalled more than this many times, and no more than a
        %% direction of the node's own links, as counted by the worker
        stall_max => 1
    }.

-spec analyze(map(), [snapshot()]) -> result().
analyze(_Config, []) ->
    #{verdict => clean, scores => #{}, path => none};
analyze(Config0, Window) ->
    case all_nodes(Window) of
        [] ->
            %% A non-empty window whose snapshots carry no observers yields no
            %% nodes to judge; treat it as clean rather than crashing.
            #{verdict => clean, scores => #{}, path => none};
        Nodes ->
            analyze(maps:merge(default_config(), Config0), Window, Nodes)
    end.

-spec analyze(map(), [snapshot()], [node()]) -> result().
analyze(Config, Window0, Nodes) ->
    %% A node that has no samples and no row in the newest snapshot, such as one
    %% that has left or one that a single observer reports, is left out of
    %% every row.
    [Newest | _] = Window0,
    Entries0 = entries(Window0),
    Present =
        #{
            N => inbound_series(Entries0, N, fun sample/3) =/= [] orelse maps:is_key(N, Newest)
         || N <- Nodes
        },
    Window = [strip(Snapshot, Present) || Snapshot <- Window0],
    %% A two-node matrix cannot tell which side of a link is bad, so
    %% attribution needs three nodes in the newest snapshot. Only those nodes
    %% are candidates, while the views of a node that has left still count.
    case snapshot_nodes(hd(Window)) of
        Current when length(Current) < 3 ->
            #{verdict => clean, scores => empty_scores(Nodes), path => none};
        Current ->
            score(Config, Window, Nodes, Current)
    end.

score(Config, Window, Nodes, Current) ->
    Extreme = maps:get(extreme, Config),
    Entries = entries(Window),
    InSeries = #{N => inbound_series(Entries, N, fun sample/3) || N <- Nodes},
    %% P2's extreme fraction is taken over a node's own samples, so snapshots in
    %% which an observer's row is missing don't count against it, but over at
    %% least half the configured window, so a short window right after boot or
    %% a worker restart can't reach the fraction on a few extreme ticks. A
    %% snapshot without a sample counts against it when the views there put it
    %% below the threshold, and so does a snapshot in which no other node lists
    %% it, so that a named node that restarts is not named again from its older
    %% samples.
    %% P3 needs `MinSamples` samples.
    WindowDenom = max(length(Window), maps:get(window, Config, length(Window))),
    MinSamples = max(1, (WindowDenom + 1) div 2),
    Med = #{N => median_or_zero(maps:get(N, InSeries)) || N <- Nodes},
    FracExtreme =
        #{
            N => frac_at_least(
                maps:get(N, InSeries),
                Extreme,
                max(
                    length(maps:get(N, InSeries)) + capped_below(Entries, N, Extreme) +
                        unlisted(Entries, N),
                    MinSamples
                )
            )
         || N <- Nodes
        },
    OwnOut = #{N => own_outbound_min(Window, N, Current) || N <- Current},
    OwnOutSeen = #{N => own_outbound_seen(Window, N, Current) || N <- Current},

    NumElevated = length([N || N <- Current, maps:get(N, Med) >= maps:get(elevated, Config)]),
    %% P2 and P3 are tried on each node within rounding of the highest median,
    %% so that a tie at the top does not depend on node names. P2 is also tried
    %% on each node that reaches the extreme fraction, whose median can sit
    %% below another node's when its own row is missing.
    TopMed = lists:max([maps:get(N, Med) || N <- Current]),
    Top = lists:sort([N || N <- Current, TopMed - maps:get(N, Med) =< 1.0e-9]),
    P2Tried = lists:umerge(Top, [
        N
     || N <- Current, maps:get(N, FracExtreme) >= maps:get(extreme_frac, Config)
    ]),
    P2 = [{T, p2_check(T, Current, Entries, Med, FracExtreme, Config)} || T <- P2Tried],
    {P2Candidate, {P2Holds0, P2Fire0}} =
        case [C || {_, {_, true}} = C <- P2] ++ [C || {_, {true, _}} = C <- P2] of
            [First | _] -> First;
            [] -> hd(P2)
        end,
    %% Under uniform loss the links among the other nodes stall too, while a
    %% single faulty node stalls each direction of its own links more.
    QuietOthers = fun(C) -> not stalls_alike(Config, C, Current) end,
    P2Quiet = QuietOthers(P2Candidate),
    P2Holds = P2Holds0 andalso P2Quiet,
    P2Fire = P2Fire0 andalso P2Quiet,
    ClusterWide = NumElevated >= maps:get(cluster_min_nodes, Config),

    %% P3 (bidirectional): the candidate's inbound is elevated, its own row
    %% shows every peer degraded, and its own outbound dominates every other
    %% node's by a margin, which keeps P3 out under uniform congestion. An absent
    %% or empty row reads 0.0, which any candidate dominates, so P3 waits for a
    %% usable row from every other node.
    BidirInbound = maps:get(bidir_inbound, Config),
    BidirOutbound = maps:get(bidir_outbound, Config),
    BidirMargin = maps:get(bidir_margin, Config),
    %% P3's candidate is the node in `Top` with the highest own outbound.
    P3Candidate = argmax_by(Top, OwnOut),
    P3Others = [N || N <- Current, N =/= P3Candidate],
    CandOwnOut = maps:get(P3Candidate, OwnOut),
    OthersOwnOutMax = lists:max([0.0 | [maps:get(N, OwnOut) || N <- P3Others]]),
    P3Holds =
        maps:get(P3Candidate, Med) >= BidirInbound andalso
            CandOwnOut >= BidirOutbound andalso
            CandOwnOut - OthersOwnOutMax >= BidirMargin andalso
            QuietOthers(P3Candidate),
    %% P3 waits for `MinSamples` samples of the candidate and for a usable row
    %% from every other node. Until then a node P3 would name is not reported
    %% as `cluster_wide`.
    P3Fire =
        P3Holds andalso length(maps:get(P3Candidate, InSeries)) >= MinSamples andalso
            lists:all(fun(N) -> maps:get(N, OwnOutSeen) end, P3Others),

    %% P1 (isolated flap): pick the node that flaps the most, not the one with
    %% the highest median. An intermittent low-duty-cycle fault has near-zero
    %% median (spikes to ~1.0 during bursts, decays to ~0.0 between them), so
    %% choosing by median would not name it and its flaps would go uncounted. P1
    %% therefore chooses its own candidate independently of P2/P3.
    %% P1's candidate leaves out samples that rest on a row that sees every peer
    %% at or above `extreme`, so that P1 doesn't name a node from one other
    %% observer. The other nodes are judged on every view.
    P1Sampler = p1_sampler(Extreme),
    P1Flaps = #{N => flap_count(inbound_series(Entries, N, P1Sampler), Extreme) || N <- Current},
    %% A fault that pins a node at the extreme threshold from its onset crosses
    %% once, so one crossing is enough once the node is extreme in each of the
    %% newest `onset_sustain` snapshots. Among nodes with as many flaps, such a
    %% node is the candidate.
    Sustain = maps:get(onset_sustain, Config),
    Sustained =
        #{
            N => begin
                Newest = inbound_series(lists:sublist(Entries, Sustain), N, P1Sampler),
                length(Newest) =:= Sustain andalso lists:all(fun(V) -> V >= Extreme end, Newest)
            end
         || N <- Current
        },
    P1Candidate = argmax_by(
        Current,
        #{
            N => 2 * maps:get(N, P1Flaps) + bool_to_int(maps:get(N, Sustained))
         || N <- Current
        }
    ),
    P1Others = [N || N <- Current, N =/= P1Candidate],
    Pristine = maps:get(pristine, Config),
    FlapMin = maps:get(flap_min, Config),
    %% The other nodes must be quiet for P1 to attribute. Their median is taken
    %% from the snapshot before the candidate's oldest crossing onwards, so quiet
    %% history from before that does not dilute it, at most
    %% `pristine_extreme_max` of their samples there may reach the extreme
    %% threshold, so that light background loss doesn't stop P1, and they must
    %% flap fewer than `flap_min` times over the whole window.
    P1Span = lists:sublist(Entries, crossing_span(Entries, P1Candidate, Extreme, P1Sampler)),
    OthersSampler = peer_sampler(P1Candidate),
    P1OthersPristine = lists:all(
        fun(N) ->
            Series = without_departures(P1Span, N, OthersSampler, Extreme),
            median_or_zero(Series) < Pristine andalso
                length([V || V <- Series, V >= Extreme]) =<
                    maps:get(pristine_extreme_max, Config) andalso
                flap_count(without_departures(Entries, N, OthersSampler, Extreme), Extreme) <
                    FlapMin
        end,
        P1Others
    ),
    P1Flapped = maps:get(P1Candidate, P1Flaps),
    P1Fire =
        P1OthersPristine andalso
            (P1Flapped >= FlapMin orelse
                (P1Flapped >= 1 andalso maps:get(P1Candidate, Sustained))),

    %% Verdict and confidence are tied together: each firing path publishes its
    %% own candidate and its own confidence, so a suspect's confidence always
    %% describes the path that actually attributed it. When nothing fires we
    %% report cluster_wide (if applicable) or clean, with no suspect.
    {Verdict, CandConf, Path} =
        if
            P2Fire ->
                {{suspect, P2Candidate}, maps:get(P2Candidate, FracExtreme), p2};
            P3Fire ->
                {{suspect, P3Candidate}, CandOwnOut, p3};
            ClusterWide andalso not (P2Holds orelse P3Holds) ->
                {cluster_wide, 0.0, none};
            P1Fire andalso (not P2Holds orelse P1Candidate =:= P2Candidate) andalso
                (not P3Holds orelse P1Candidate =:= P3Candidate) ->
                {
                    {suspect, P1Candidate},
                    min(1.0, max(P1Flapped, FlapMin) / (2 * FlapMin)),
                    p1
                };
            true ->
                {clean, 0.0, none}
        end,

    Scores =
        #{
            N => #{
                inbound => maps:get(N, Med),
                confidence => confidence_for(N, Verdict, CandConf),
                suspected => suspected_for(N, Verdict)
            }
         || N <- Nodes
        },
    #{verdict => Verdict, scores => Scores, path => Path}.

%% Whether a direction of a link among the nodes other than `Candidate` has
%% stalled more than `stall_max` times, and a direction of one of the
%% candidate's links has stalled no more than that. A direction without stall
%% counts has not stalled.
-spec stalls_alike(map(), node(), [node()]) -> boolean().
stalls_alike(Config, Candidate, Nodes) ->
    Stalls = maps:get(stalls, Config, #{}),
    Count = fun({Observer, Peer}) -> maps:get(Peer, maps:get(Observer, Stalls, #{}), 0) end,
    Others = [N || N <- Nodes, N =/= Candidate],
    OthersMax = lists:max([0 | [Count({A, B}) || A <- Others, B <- Others, A =/= B]]),
    OthersMax > maps:get(stall_max, Config) andalso
        lists:min([Count(D) || N <- Others, D <- [{Candidate, N}, {N, Candidate}]]) =< OthersMax.

bool_to_int(true) -> 1;
bool_to_int(false) -> 0.

%% The candidate confidence applies only to the attributed suspect; every other
%% node reads 0.0. Derived from the verdict, like suspected_for/2, so the two
%% cannot disagree.
confidence_for(N, {suspect, N}, CandConf) -> CandConf;
confidence_for(_, _, _) -> 0.0.

suspected_for(N, {suspect, N}) -> 1;
suspected_for(_, _) -> 0.

empty_scores(Nodes) ->
    #{N => #{inbound => 0.0, confidence => 0.0, suspected => 0} || N <- Nodes}.

entries(Window) ->
    [{views_needed(snapshot_nodes(Snapshot)), Snapshot} || Snapshot <- Window].

strip(Snapshot, Present) ->
    #{
        O => maps:filter(fun(N, _) -> maps:get(N, Present, false) end, View)
     || O := View <- Snapshot,
        maps:get(O, Present, false)
    }.

%% A sample needs the views of a majority of the other nodes, and at least two.
views_needed(Nodes) ->
    max(2, (length(Nodes) - 1) div 2 + 1).

snapshot_nodes(Snapshot) ->
    lists:usort(lists:append([[Observer | maps:keys(View)] || Observer := View <- Snapshot])).

views_of(Snapshot, N) ->
    [
        {Observer, maps:get(N, View)}
     || Observer := View <- Snapshot,
        Observer =/= N,
        is_map(View),
        maps:is_key(N, View)
    ].

kth_highest(K, Vals) ->
    float(lists:nth(K, lists:sort(fun erlang:'>='/2, Vals))).

%% A node's inbound sample at one snapshot is the highest probability that Need
%% other nodes all report for it, the Need-th highest of their views. So fewer
%% than Need observers can't raise it, and a faulty node that sees its peers as
%% degraded can't lift them on its own. A snapshot with fewer than Need views of
%% N contributes nothing to N's series.
-spec sample(pos_integer(), snapshot(), node()) -> none | {ok, float()}.
sample(Need, Snapshot, N) ->
    Vals = [V || {_, V} <- views_of(Snapshot, N)],
    case length(Vals) >= Need of
        true -> {ok, kth_highest(Need, Vals)};
        false -> none
    end.

%% Whether P2 holds for T on its margin and extreme fraction, and whether it
%% fires, which also needs every other node's score to be known. In a snapshot
%% that lists T, where T's row is missing or empty, or lacks a peer that has a
%% row, the peer's sample is taken from the other views alone. That is at least
%% the sample T's view would give, so it can't widen the margin.
p2_check(T, Nodes, Entries, Med, FracExtreme, Config) ->
    Others = [N || N <- Nodes, N =/= T],
    Series = #{N => inbound_series(Entries, N, peer_sampler(T)) || N <- Others},
    OthersMax = lists:max([0.0 | [median_or_zero(S) || S <- maps:values(Series)]]),
    Holds =
        maps:get(T, Med) - OthersMax >= maps:get(margin, Config) andalso
            maps:get(T, FracExtreme) >= maps:get(extreme_frac, Config),
    Known = lists:all(fun(N) -> maps:get(N, Series) =/= [] end, Others),
    {Holds, Holds andalso Known}.

peer_sampler(Candidate) ->
    fun(Need, Snapshot, N) ->
        View = maps:get(Candidate, Snapshot, #{}),
        Stands =
            map_size(View) > 0 andalso (is_map_key(N, View) orelse not is_map_key(N, Snapshot)),
        case Stands orelse not lists:member(Candidate, snapshot_nodes(Snapshot)) of
            true ->
                sample(Need, Snapshot, N);
            false ->
                K = Need - 1,
                Vals = [V || {_, V} <- views_of(Snapshot, N)],
                case length(Vals) >= K of
                    true -> {ok, kth_highest(K, Vals)};
                    false -> none
                end
        end
    end.

%% P1 keeps a sample only when it doesn't rest on a row that sees every peer at
%% or above `extreme`, so P1's series is part of the full one.
p1_sampler(Extreme) ->
    fun(Need, Snapshot, N) ->
        case sample(Need, Snapshot, N) of
            {ok, M} ->
                Backing = [
                    O
                 || {O, V} <- views_of(Snapshot, N),
                    V >= M,
                    not saturated(maps:get(O, Snapshot), Extreme)
                ],
                case length(Backing) >= Need of
                    true -> {ok, M};
                    false -> none
                end;
            none ->
                none
        end
    end.

saturated(View, Extreme) ->
    is_map(View) andalso map_size(View) > 0 andalso
        lists:all(fun(V) -> V >= Extreme end, maps:values(View)).

%% The number of snapshots with no sample of N in which the views there are
%% enough to show that its sample would be below Threshold, whatever the
%% missing views are.
capped_below(Entries, N, Threshold) ->
    length([
        Snapshot
     || {Need, Snapshot} <- Entries,
        sample(Need, Snapshot, N) =:= none,
        begin
            Vals = [V || {_, V} <- views_of(Snapshot, N)],
            K = Need - (max(Need, length(snapshot_nodes(Snapshot)) - 1) - length(Vals)),
            K >= 1 andalso length(Vals) >= K andalso kth_highest(K, Vals) < Threshold
        end
    ]).

inbound_series(Entries, N, Sampler) ->
    [M || {Need, Snapshot} <- Entries, {ok, M} <- [Sampler(Need, Snapshot, N)]].

unlisted(Entries, N) ->
    length([S || {_, S} <- Entries, views_of(S, N) =:= []]).

%% N's series without the samples at or above Threshold right before it left
%% every row, as its peers see a stopping node until `nodedown`.
without_departures(Entries, N, Sampler, Threshold) ->
    {Series, _} = lists:foldl(
        fun({Need, Snapshot}, {Acc, Leaving}) ->
            case lists:member(N, snapshot_nodes(Snapshot)) of
                false ->
                    {Acc, true};
                true ->
                    case Sampler(Need, Snapshot, N) of
                        {ok, M} when Leaving, M >= Threshold -> {Acc, true};
                        {ok, M} -> {[M | Acc], false};
                        none -> {Acc, Leaving}
                    end
            end
        end,
        {[], false},
        Entries
    ),
    lists:reverse(Series).

%% The number of newest snapshots that hold all of N's upward crossings of
%% Threshold, each with the sample it crossed from, or the whole window when N
%% never crosses it.
crossing_span(Entries, N, Threshold, Sampler) ->
    Indexed = [
        {I, M}
     || {I, {Need, Snapshot}} <- lists:enumerate(Entries), {ok, M} <- [Sampler(Need, Snapshot, N)]
    ],
    Crossings =
        case Indexed of
            [] ->
                [];
            _ ->
                [
                    J
                 || {{_, Newer}, {J, Older}} <- lists:zip(lists:droplast(Indexed), tl(Indexed)),
                    Older < Threshold,
                    Newer >= Threshold
                ]
        end,
    case Crossings of
        [] -> length(Entries);
        _ -> lists:max(Crossings)
    end.

%% Median of a precomputed inbound series, or 0.0 when the node was never
%% observed in the window.
-spec median_or_zero([float()]) -> float().
median_or_zero([]) -> 0.0;
median_or_zero(Series) -> median(Series).

%% Node with the greatest value in Scores. Sorts the nodes first so ties break
%% lexicographically (deterministic), then folds picking the strictly-greater
%% element. Scores must contain a numeric value for every node in Nodes.
-spec argmax_by([node()], #{node() => number()}) -> node().
argmax_by(Nodes, Scores) ->
    [First | Rest] = lists:sort(Nodes),
    lists:foldl(
        fun(N, Best) ->
            case maps:get(N, Scores) > maps:get(Best, Scores) of
                true -> N;
                false -> Best
            end
        end,
        First,
        Rest
    ).

%% Whether a node's own gossip row is usable for the P3 dominance comparison:
%% it must yield at least one own-view median in the window. A fully-absent row
%% and a present-but-empty one (a just-restarted node that gossiped before
%% observing any peer) both leave own_outbound_min at 0.0, so P3 must treat them
%% alike; letting an elevated candidate dominate that zero is the misattribution
%% the guard prevents.
-spec own_outbound_seen([snapshot()], node(), [node()]) -> boolean().
own_outbound_seen(Window, N, Nodes) ->
    Peers = [Peer || Peer <- Nodes, Peer =/= N],
    lists:any(fun(Peer) -> own_view_median(Window, N, Peer) =/= none end, Peers).

all_nodes(Window) ->
    lists:usort(
        lists:flatten(
            [
                [Observer | maps:keys(View)]
             || Snapshot <- Window, {Observer, View} <- maps:to_list(Snapshot)
            ]
        )
    ).

-spec median([number()]) -> float().
median(List) ->
    Sorted = lists:sort(List),
    N = length(Sorted),
    case N rem 2 of
        1 -> float(lists:nth((N div 2) + 1, Sorted));
        0 -> (lists:nth(N div 2, Sorted) + lists:nth((N div 2) + 1, Sorted)) / 2
    end.

%% The number of samples at or above Threshold, over Denom, which the caller
%% keeps at or above the number of samples.
-spec frac_at_least([float()], number(), pos_integer()) -> float().
frac_at_least(Series, Threshold, Denom) ->
    Elevated = [V || V <- Series, V >= Threshold],
    length(Elevated) / max(1, Denom).

%% Number of upward crossings of Threshold in a node's inbound series: transitions
%% from below the threshold to at-or-above it. An intermittent fault produces one
%% crossing per loss burst -- the probability falls back between bursts and
%% re-crosses on the next -- so this holds up where a fraction-of-time-above-
%% threshold measure starves on the low duty cycle. A sustained fault instead
%% pins the signal high and produces no crossings after the first, so P1 names
%% it through `onset_sustain` until P2 (fraction extreme) holds it.
-spec flap_count([float()], number()) -> non_neg_integer().
flap_count(Series, Threshold) ->
    %% Series is newest-first (push_window/3 prepends); up-crossing counting is
    %% time-directional, so reverse to chronological order first. Counting
    %% newest-first would tally falling edges and miss a burst still active at
    %% the newest sample, undercounting by one.
    count_upcrossings(lists:reverse(Series), Threshold, undefined, 0).

-spec count_upcrossings([float()], number(), float() | undefined, non_neg_integer()) ->
    non_neg_integer().
count_upcrossings([], _Threshold, _Prev, Acc) ->
    Acc;
count_upcrossings([V | Rest], Threshold, Prev, Acc) ->
    Acc2 =
        case Prev of
            P when is_number(P), P < Threshold, V >= Threshold -> Acc + 1;
            _ -> Acc
        end,
    count_upcrossings(Rest, Threshold, V, Acc2).

%% N's own outbound health: for each other node, the median over the window of
%% N's OWN view of that node (M[N][Peer]), then the minimum across peers. A real
%% single-node fault is bidirectional -- the faulty node's lost ACKs stall its
%% inbound, so it sees EVERY peer degraded and this minimum is high -- whereas a
%% congestion-elevated but healthy node sees its peers roughly normally, so the
%% minimum stays low. Returns 0.0 when N's own row never appears in the window
%% (its gossip never arrived), so P3 cannot fire on an unconfirmed suspect.
-spec own_outbound_min([snapshot()], node(), [node()]) -> float().
own_outbound_min(Window, N, Nodes) ->
    PeerMeds = [
        M
     || Peer <- Nodes,
        Peer =/= N,
        {ok, M} <- [own_view_median(Window, N, Peer)]
    ],
    case PeerMeds of
        [] -> 0.0;
        _ -> lists:min(PeerMeds)
    end.

%% Median over the window of Observer's own view of Peer (M[Observer][Peer]),
%% skipping snapshots where Observer's row is absent or does not mention Peer.
-spec own_view_median([snapshot()], node(), node()) -> none | {ok, float()}.
own_view_median(Window, Observer, Peer) ->
    Vals = lists:filtermap(
        fun(Snapshot) ->
            case maps:get(Observer, Snapshot, undefined) of
                View when is_map(View) ->
                    case maps:find(Peer, View) of
                        {ok, P} -> {true, P};
                        error -> false
                    end;
                _ ->
                    false
            end
        end,
        Window
    ),
    case Vals of
        [] -> none;
        _ -> {ok, median(Vals)}
    end.
