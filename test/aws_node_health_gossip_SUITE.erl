%% Copyright Amazon.com, Inc. or its affiliates. All Rights Reserved.
%% SPDX-License-Identifier: Apache-2.0
%% vim:ft=erlang:
%% -*- mode: erlang; -*-

-module(aws_node_health_gossip_SUITE).

-include_lib("common_test/include/ct.hrl").
-include_lib("eunit/include/eunit.hrl").

-compile(export_all).
-compile(nowarn_export_all).

all() ->
    [
        gossip_to_busy_peer_does_not_block_worker,
        gossip_does_not_connect_to_peer
    ].

init_per_suite(Config) ->
    case node() of
        nonode@nohost ->
            {ok, _} = net_kernel:start(?MODULE, #{name_domain => shortnames}),
            [{started_distribution, true} | Config];
        _ ->
            Config
    end.

end_per_suite(Config) ->
    case proplists:get_bool(started_distribution, Config) of
        true -> net_kernel:stop();
        false -> ok
    end,
    ok.

%% The worker's node has a 64 KiB distribution buffer busy limit, and the peer
%% it gossips to is stopped with SIGSTOP, so a flood of large messages fills the
%% buffer and a plain send to that peer suspends the sender.
gossip_to_busy_peer_does_not_block_worker(_Config) ->
    {ok, Stopped, StoppedNode} = start_peer(stopped, []),
    {ok, Worker, WorkerNode} = start_peer(worker, ["+zdbbl", "64"]),
    OsPid = erpc:call(StoppedNode, os, getpid, []),
    %% Resume the stopped peer even if this test process is killed first.
    Fallback = string:trim(
        os:cmd("(sleep 60; kill -CONT " ++ OsPid ++ ") >/dev/null 2>&1 & echo $!")
    ),
    try
        ok = erpc:call(StoppedNode, ?MODULE, start_recorder, []),
        true = erpc:call(WorkerNode, net_kernel, connect_node, [StoppedNode]),
        ok = erpc:call(WorkerNode, ?MODULE, start_worker, [StoppedNode]),
        ?assertMatch(#{verdict := _}, erpc:call(WorkerNode, aws_node_health_worker, refresh, [])),
        ?assertEqual(1, wait_for_rows(StoppedNode, WorkerNode, 1)),
        "" = os:cmd("kill -STOP " ++ OsPid),
        Flood = erpc:call(WorkerNode, ?MODULE, start_flood, [StoppedNode]),
        ?assert(
            erpc:call(WorkerNode, ?MODULE, wait_until_busy, [StoppedNode, 30]),
            "the distribution buffer to the stopped peer never became busy, "
            "so this test no longer exercises a suspended send"
        ),
        [
            begin
                {RefreshUs, Refresh} = timer:tc(fun() ->
                    catch erpc:call(WorkerNode, aws_node_health_worker, refresh, [], 10_000)
                end),
                ?assertMatch(#{verdict := _}, Refresh),
                ?assert(RefreshUs < 1_000_000)
            end
         || _ <- [1, 2]
        ],
        ?assertMatch(
            {#{}, #{verdict := _}},
            catch erpc:call(WorkerNode, aws_node_health_worker, report, [], 10_000)
        ),
        erpc:call(WorkerNode, erlang, exit, [Flood, kill]),
        "" = os:cmd("kill -CONT " ++ OsPid),
        %% The refused row arrives once the buffer drains, without another tick,
        %% and only once because the second tick skips the blocked peer.
        ?assertEqual(2, wait_for_rows(StoppedNode, WorkerNode, 2)),
        timer:sleep(1_000),
        ?assertEqual(2, recorded_rows(StoppedNode, WorkerNode)),
        ?assertMatch(#{verdict := _}, erpc:call(WorkerNode, aws_node_health_worker, refresh, [])),
        ?assertEqual(3, wait_for_rows(StoppedNode, WorkerNode, 3))
    after
        os:cmd("kill -CONT " ++ OsPid),
        os:cmd("kill " ++ Fallback),
        catch peer:stop(Worker),
        catch peer:stop(Stopped)
    end.

%% `-connect_all false` keeps `global` from connecting the two peers through
%% this node when this node is not hidden.
gossip_does_not_connect_to_peer(_Config) ->
    {ok, Other, OtherNode} = start_peer(other, []),
    {ok, Worker, WorkerNode} = start_peer(worker, ["-connect_all", "false"]),
    try
        ?assertNot(
            lists:member(OtherNode, erpc:call(WorkerNode, erlang, nodes, [])),
            "the peers are already connected, so this test no longer checks "
            "that gossip does not connect them"
        ),
        ok = erpc:call(WorkerNode, ?MODULE, start_worker, [OtherNode]),
        ?assertMatch(#{verdict := _}, erpc:call(WorkerNode, aws_node_health_worker, refresh, [])),
        %% Auto-connect is asynchronous, so give a connection time to appear.
        timer:sleep(2_000),
        ?assertNot(lists:member(OtherNode, erpc:call(WorkerNode, erlang, nodes, [])))
    after
        catch peer:stop(Worker),
        catch peer:stop(Other)
    end.

%% The peers use this node's `net_ticktime`, which some CI umbrellas shorten,
%% or this node drops them as unresponsive.
start_peer(Name, Args) ->
    Tick = integer_to_list(net_kernel:get_net_ticktime()),
    CodePath = lists:append([
        ["-pa", filename:dirname(code:where_is_file(atom_to_list(M) ++ ".beam"))]
     || M <- [aws_node_health_worker, ?MODULE]
    ]),
    peer:start_link(#{
        name => peer:random_name(Name),
        args => ["-kernel", "net_ticktime", Tick | Args ++ CodePath]
    }).

start_worker(Peer) ->
    Row = #{Peer => 0.0},
    {ok, Pid} = aws_node_health_worker:start_link(#{
        self_node => node(),
        peers_fun => fun() -> [Peer] end,
        sample_fun => fun() -> Row end,
        interval_ms => 60_000
    }),
    unlink(Pid),
    ok.

%% Stands in for the worker on the receiving node and records each row in the
%% form `gen_server:cast/2` delivers it.
start_recorder() ->
    Pid = spawn(fun() -> record([]) end),
    true = register(aws_node_health_worker, Pid),
    ok.

record(Rows) ->
    receive
        {'$gen_cast', {peer_row, From, Row}} when is_atom(From), is_map(Row) ->
            record([From | Rows]);
        {rows, Caller} ->
            Caller ! {rows, Rows},
            record(Rows)
    end.

recorded_rows(Node, From) ->
    {aws_node_health_worker, Node} ! {rows, self()},
    receive
        {rows, Rows} -> length([F || F <- Rows, F =:= From])
    after 5_000 -> timeout
    end.

wait_for_rows(Node, From, N) ->
    wait_for_rows(Node, From, N, 100).

wait_for_rows(Node, From, N, Attempts) ->
    case recorded_rows(Node, From) of
        Count when (is_integer(Count) andalso Count >= N) orelse Attempts =:= 0 ->
            Count;
        _ ->
            timer:sleep(100),
            wait_for_rows(Node, From, N, Attempts - 1)
    end.

start_flood(Peer) ->
    Big = binary:copy(<<0>>, 1024 * 1024),
    spawn(fun() -> flood({flood_sink, Peer}, Big) end).

flood(Dest, Msg) ->
    erlang:send(Dest, Msg),
    flood(Dest, Msg).

%% True once sends to Peer have been refused with `nosuspend` on 10 probes in a
%% row, 100 ms apart. A single refusal can come before the kernel socket buffer
%% is full, while the distribution buffer still drains.
wait_until_busy(Peer, Attempts) ->
    wait_until_busy(Peer, Attempts, 0).

wait_until_busy(_Peer, _Attempts, 10) ->
    true;
wait_until_busy(_Peer, 0, _Busy) ->
    false;
wait_until_busy(Peer, Attempts, Busy) ->
    timer:sleep(100),
    case erlang:send({flood_sink, Peer}, probe, [nosuspend]) of
        nosuspend -> wait_until_busy(Peer, Attempts - 1, Busy + 1);
        ok -> wait_until_busy(Peer, Attempts - 1, 0)
    end.
