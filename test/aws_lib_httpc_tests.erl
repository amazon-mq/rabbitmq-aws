%% Copyright Amazon.com, Inc. or its affiliates. All Rights Reserved.
%% SPDX-License-Identifier: Apache-2.0
%% vim:ft=erlang:
%% -*- mode: erlang; -*-

-module(aws_lib_httpc_tests).

-include_lib("eunit/include/eunit.hrl").

%% Direct unit tests for the Gun lifecycle boundary. gun is mocked so these pin
%% aws_lib_httpc's own contract (open wrapping, the await/await_body dance and
%% its error handling, one-shot open/close) independently of the callers that
%% exercise it transitively.

%%--------------------------------------------------------------------
%% open/3
%%--------------------------------------------------------------------

open_test_() ->
    {foreach,
        fun() ->
            meck:new(gun, []),
            [gun]
        end,
        fun meck:unload/1, [
            {"success returns the connection", fun() ->
                meck:expect(gun, open, fun(_, _, _) -> {ok, conn} end),
                meck:expect(gun, await_up, fun(_, _) -> {ok, http} end),
                ?assertEqual({ok, conn}, aws_lib_httpc:open("h", 80, #{}))
            end},
            {"open failure is wrapped as gun_open_failed", fun() ->
                meck:expect(gun, open, fun(_, _, _) -> {error, enetunreach} end),
                ?assertEqual(
                    {error, {gun_open_failed, enetunreach}},
                    aws_lib_httpc:open("h", 80, #{})
                )
            end},
            {"await_up failure is wrapped as gun_connection_failed and closes", fun() ->
                meck:expect(gun, open, fun(_, _, _) -> {ok, conn} end),
                meck:expect(gun, await_up, fun(_, _) -> {error, timeout} end),
                meck:expect(gun, close, fun(_) -> ok end),
                meck:expect(gun, flush, fun(_) -> ok end),
                ?assertEqual(
                    {error, {gun_connection_failed, timeout}},
                    aws_lib_httpc:open("h", 80, #{})
                ),
                %% the socket opened by gun:open is torn down on await_up failure
                ?assertEqual(1, meck:num_calls(gun, close, [conn]))
            end}
        ]}.

%%--------------------------------------------------------------------
%% request/6 (on an already-open connection)
%%--------------------------------------------------------------------

request_on_conn_test_() ->
    {foreach,
        fun() ->
            meck:new(gun, []),
            [gun]
        end,
        fun meck:unload/1, [
            {"fin response yields an empty body", fun() ->
                meck:expect(gun, get, fun(_, _, _) -> stream end),
                meck:expect(gun, await, fun(_, _, _) -> {response, fin, 200, [{h, v}]} end),
                ?assertEqual(
                    {ok, {{http_version, 200, "OK"}, [{h, v}], <<>>}},
                    aws_lib_httpc:request(conn, get, "/", [], <<>>, 1000)
                )
            end},
            {"nofin response reads the body", fun() ->
                meck:expect(gun, get, fun(_, _, _) -> stream end),
                meck:expect(gun, await, fun(_, _, _) -> {response, nofin, 200, [{h, v}]} end),
                meck:expect(gun, await_body, fun(_, _, _) -> {ok, <<"payload">>} end),
                ?assertEqual(
                    {ok, {{http_version, 200, "OK"}, [{h, v}], <<"payload">>}},
                    aws_lib_httpc:request(conn, get, "/", [], <<>>, 1000)
                )
            end},
            {"await error is surfaced", fun() ->
                meck:expect(gun, get, fun(_, _, _) -> stream end),
                meck:expect(gun, await, fun(_, _, _) -> {error, timeout} end),
                ?assertEqual(
                    {error, timeout},
                    aws_lib_httpc:request(conn, get, "/", [], <<>>, 1000)
                )
            end},
            {"await_body error is surfaced, not a badmatch", fun() ->
                meck:expect(gun, get, fun(_, _, _) -> stream end),
                meck:expect(gun, await, fun(_, _, _) -> {response, nofin, 200, []} end),
                meck:expect(gun, await_body, fun(_, _, _) -> {error, timeout} end),
                ?assertEqual(
                    {error, timeout},
                    aws_lib_httpc:request(conn, get, "/", [], <<>>, 1000)
                )
            end},
            {"a raise is caught and returned as an error", fun() ->
                meck:expect(gun, get, fun(_, _, _) -> error(boom) end),
                ?assertEqual(
                    {error, boom},
                    aws_lib_httpc:request(conn, get, "/", [], <<>>, 1000)
                )
            end},
            {"string and binary headers are normalized to binaries", fun() ->
                Self = self(),
                meck:expect(gun, get, fun(_, _, Headers) ->
                    Self ! {headers, Headers},
                    stream
                end),
                meck:expect(gun, await, fun(_, _, _) -> {response, fin, 200, []} end),
                aws_lib_httpc:request(
                    conn, get, "/", [{"x-str", "v"}, {<<"x-bin">>, <<"w">>}], <<>>, 1000
                ),
                receive
                    {headers, H} ->
                        ?assertEqual([{<<"x-str">>, <<"v">>}, {<<"x-bin">>, <<"w">>}], H)
                after 1000 -> ?assert(false)
                end
            end},
            {"the method selects the matching gun function", fun() ->
                meck:expect(gun, put, fun(_, _, _, _, _) -> stream end),
                %% 200 is in status_text/1's table, so its reason phrase
                %% is a known string; this also exercises the put/5 dispatch.
                meck:expect(gun, await, fun(_, _, _) -> {response, fin, 200, []} end),
                ?assertEqual(
                    {ok, {{http_version, 200, "OK"}, [], <<>>}},
                    aws_lib_httpc:request(conn, put, "/", [], <<"body">>, 1000)
                ),
                ?assertEqual(1, meck:num_calls(gun, put, ['_', '_', '_', '_', '_']))
            end}
        ]}.

%%--------------------------------------------------------------------
%% request/7 (one-shot: open + request + close)
%%--------------------------------------------------------------------

one_shot_test_() ->
    {foreach,
        fun() ->
            meck:new(gun, []),
            [gun]
        end,
        fun meck:unload/1, [
            {"opens, requests, and closes on success", fun() ->
                meck:expect(gun, open, fun(_, _, _) -> {ok, conn} end),
                meck:expect(gun, await_up, fun(_, _) -> {ok, http} end),
                meck:expect(gun, get, fun(_, _, _) -> stream end),
                meck:expect(gun, await, fun(_, _, _) -> {response, fin, 200, []} end),
                meck:expect(gun, close, fun(_) -> ok end),
                ?assertEqual(
                    {ok, {{http_version, 200, "OK"}, [], <<>>}},
                    aws_lib_httpc:request("h", 80, get, "/", [], <<>>, #{})
                ),
                ?assertEqual(1, meck:num_calls(gun, close, [conn]))
            end},
            {"closes the connection even when the request errors", fun() ->
                meck:expect(gun, open, fun(_, _, _) -> {ok, conn} end),
                meck:expect(gun, await_up, fun(_, _) -> {ok, http} end),
                meck:expect(gun, get, fun(_, _, _) -> stream end),
                meck:expect(gun, await, fun(_, _, _) -> {error, timeout} end),
                meck:expect(gun, close, fun(_) -> ok end),
                ?assertEqual(
                    {error, timeout},
                    aws_lib_httpc:request("h", 80, get, "/", [], <<>>, #{})
                ),
                ?assertEqual(1, meck:num_calls(gun, close, [conn]))
            end},
            {"an open failure short-circuits without a request or close", fun() ->
                meck:expect(gun, open, fun(_, _, _) -> {error, enetunreach} end),
                ?assertEqual(
                    {error, {gun_open_failed, enetunreach}},
                    aws_lib_httpc:request("h", 80, get, "/", [], <<>>, #{})
                ),
                ?assertEqual(0, meck:num_calls(gun, close, '_'))
            end}
        ]}.

proxy() -> #{host => "proxy", port => 3128}.

tls_tunnel_opts() ->
    #{transport => tls, protocols => [http2, http], connect_timeout => 5000, proxy => proxy()}.

tunnel_test_() ->
    {foreach,
        fun() ->
            meck:new(gun, []),
            meck:expect(gun, close, fun(_) ->
                self() ! {gun_down, pid, http, normal, []},
                ok
            end),
            meck:expect(gun, flush, fun(_) -> flush_gun_messages() end),
            [gun]
        end,
        fun meck:unload/1, [
            {"opens the proxy with retry 0 and sends CONNECT", fun() ->
                meck:expect(gun, open, fun("proxy", 3128, Opts) ->
                    ?assertMatch(#{transport := tcp, protocols := [http], retry := 0}, Opts),
                    {ok, pid}
                end),
                meck:expect(gun, await_up, fun(pid, _) -> {ok, http} end),
                meck:expect(gun, connect, fun(pid, Dest, []) ->
                    ?assertMatch(
                        #{
                            host := "sts.amazonaws.com",
                            port := 443,
                            transport := tls,
                            protocols := [http2, http]
                        },
                        Dest
                    ),
                    ?assert(is_integer(maps:get(tls_handshake_timeout, Dest))),
                    ?assertNot(maps:is_key(username, Dest)),
                    ref
                end),
                meck:expect(gun, await, 3, meck:seq([{response, fin, 200, []}, {up, http2}])),
                ?assertMatch(
                    {ok, _}, aws_lib_httpc:open("sts.amazonaws.com", 443, tls_tunnel_opts())
                )
            end},
            {"sends proxy credentials as a header and tls_opts in the destination", fun() ->
                meck:expect(gun, open, fun(_, _, _) -> {ok, pid} end),
                meck:expect(gun, await_up, fun(_, _) -> {ok, http} end),
                meck:expect(gun, connect, fun(_, Dest, Headers) ->
                    ?assertMatch(#{tls_opts := [{verify, verify_peer}]}, Dest),
                    ?assertNot(maps:is_key(username, Dest)),
                    ?assertNot(maps:is_key(password, Dest)),
                    ?assertEqual(
                        [
                            {<<"proxy-authorization">>,
                                <<"Basic ", (base64:encode(<<"u:p">>))/binary>>}
                        ],
                        Headers
                    ),
                    ref
                end),
                meck:expect(gun, await, 3, meck:seq([{response, fin, 200, []}, {up, http}])),
                Opts = (tls_tunnel_opts())#{
                    proxy => (proxy())#{username => <<"u">>, password => <<"p">>},
                    tls_opts => [{verify, verify_peer}]
                },
                ?assertMatch({ok, {tunnel, pid, ref}}, aws_lib_httpc:open("h", 443, Opts)),
                ?assertEqual(1, meck:num_calls(gun, connect, '_'))
            end},
            {"an http target tunnels with exactly [http] and no tls keys", fun() ->
                meck:expect(gun, open, fun(_, _, _) -> {ok, pid} end),
                meck:expect(gun, await_up, fun(_, _) -> {ok, http} end),
                meck:expect(gun, connect, fun(_, Dest, []) ->
                    ?assertMatch(#{transport := tcp, protocols := [http]}, Dest),
                    ?assertNot(maps:is_key(tls_opts, Dest)),
                    ref
                end),
                meck:expect(gun, await, 3, meck:seq([{response, fin, 200, []}, {up, http}])),
                Opts = #{
                    transport => tcp,
                    protocols => [http2, http],
                    connect_timeout => 5000,
                    proxy => proxy()
                },
                ?assertMatch({ok, {tunnel, pid, ref}}, aws_lib_httpc:open("h", 80, Opts)),
                ?assertEqual(1, meck:num_calls(gun, connect, '_'))
            end},
            {"a refused CONNECT returns proxy_connect_failed and closes", fun() ->
                meck:expect(gun, open, fun(_, _, _) -> {ok, pid} end),
                meck:expect(gun, await_up, fun(_, _) -> {ok, http} end),
                meck:expect(gun, connect, fun(_, _, _) -> ref end),
                meck:expect(gun, await, fun(_, _, _) -> {response, nofin, 407, []} end),
                ?assertEqual(
                    {error, {proxy_connect_failed, 407}},
                    aws_lib_httpc:open("h", 443, tls_tunnel_opts())
                ),
                ?assert(meck:called(gun, close, [pid]))
            end},
            {"a CONNECT timeout returns gun_connection_failed and closes", fun() ->
                meck:expect(gun, open, fun(_, _, _) -> {ok, pid} end),
                meck:expect(gun, await_up, fun(_, _) -> {ok, http} end),
                meck:expect(gun, connect, fun(_, _, _) -> ref end),
                meck:expect(gun, await, fun(_, _, _) -> {error, timeout} end),
                ?assertEqual(
                    {error, {gun_connection_failed, timeout}},
                    aws_lib_httpc:open("h", 443, tls_tunnel_opts())
                ),
                ?assert(meck:called(gun, close, [pid]))
            end},
            {"a failure after 200 returns gun_connection_failed and closes", fun() ->
                meck:expect(gun, open, fun(_, _, _) -> {ok, pid} end),
                meck:expect(gun, await_up, fun(_, _) -> {ok, http} end),
                meck:expect(gun, connect, fun(_, _, _) -> ref end),
                meck:expect(
                    gun,
                    await,
                    3,
                    meck:seq([
                        {response, fin, 200, []},
                        {error, {stream_error, {closed, {tls_alert, {bad_certificate, "x"}}}}}
                    ])
                ),
                ?assertEqual(
                    {error,
                        {gun_connection_failed,
                            {stream_error, {closed, {tls_alert, {bad_certificate, "x"}}}}}},
                    aws_lib_httpc:open("h", 443, tls_tunnel_opts())
                ),
                ?assert(meck:called(gun, close, [pid]))
            end},
            {"a proxy await_up failure closes", fun() ->
                meck:expect(gun, open, fun(_, _, _) -> {ok, pid} end),
                meck:expect(gun, await_up, fun(_, _) -> {error, econnrefused} end),
                ?assertEqual(
                    {error, {gun_connection_failed, econnrefused}},
                    aws_lib_httpc:open("h", 443, tls_tunnel_opts())
                ),
                ?assert(meck:called(gun, open, ["proxy", 3128, '_'])),
                ?assert(meck:called(gun, close, [pid]))
            end},
            {"requests on a tunnel carry the tunnel option", fun() ->
                meck:expect(gun, open, fun(_, _, _) -> {ok, pid} end),
                meck:expect(gun, await_up, fun(_, _) -> {ok, http} end),
                meck:expect(gun, connect, fun(_, _, _) -> tunnel_ref end),
                meck:expect(
                    gun,
                    await,
                    3,
                    meck:seq([
                        {response, fin, 200, []},
                        {up, http},
                        {response, fin, 200, []},
                        {response, fin, 200, []}
                    ])
                ),
                meck:expect(gun, get, fun(pid, "/", _, #{tunnel := tunnel_ref}) -> get_ref end),
                meck:expect(gun, post, fun(pid, "/", _, <<"b">>, #{tunnel := tunnel_ref}) ->
                    post_ref
                end),
                {ok, Conn} = aws_lib_httpc:open("h", 443, tls_tunnel_opts()),
                ?assertMatch(
                    {ok, {{http_version, 200, _}, _, _}},
                    aws_lib_httpc:request(Conn, get, "/", [], <<>>, 1000)
                ),
                ?assertMatch(
                    {ok, {{http_version, 200, _}, _, _}},
                    aws_lib_httpc:request(Conn, post, "/", [], <<"b">>, 1000)
                ),
                ok = aws_lib_httpc:close(Conn),
                ?assert(meck:called(gun, close, [pid]))
            end},
            {"a 1xx before the 2xx is skipped", fun() ->
                meck:expect(gun, open, fun(_, _, _) -> {ok, pid} end),
                meck:expect(gun, await_up, fun(_, _) -> {ok, http} end),
                meck:expect(gun, connect, fun(_, _, _) -> ref end),
                meck:expect(
                    gun,
                    await,
                    3,
                    meck:seq([{inform, 100, []}, {response, fin, 200, []}, {up, http}])
                ),
                ?assertMatch(
                    {ok, {tunnel, pid, ref}}, aws_lib_httpc:open("h", 443, tls_tunnel_opts())
                )
            end},
            {"a 2xx with nofin still waits for the tunnel", fun() ->
                meck:expect(gun, open, fun(_, _, _) -> {ok, pid} end),
                meck:expect(gun, await_up, fun(_, _) -> {ok, http} end),
                meck:expect(gun, connect, fun(_, _, _) -> ref end),
                meck:expect(gun, await, 3, meck:seq([{response, nofin, 200, []}, {up, http}])),
                ?assertMatch(
                    {ok, {tunnel, pid, ref}}, aws_lib_httpc:open("h", 443, tls_tunnel_opts())
                )
            end},
            {"a refused CONNECT leaves no gun messages in the mailbox", fun() ->
                meck:expect(gun, open, fun(_, _, _) -> {ok, pid} end),
                meck:expect(gun, await_up, fun(_, _) -> {ok, http} end),
                meck:expect(gun, connect, fun(_, _, _) -> ref end),
                meck:expect(gun, await, fun(_, _, _) -> {response, nofin, 407, []} end),
                ?assertMatch({error, _}, aws_lib_httpc:open("h", 443, tls_tunnel_opts())),
                ?assertEqual([], gun_messages())
            end},
            {"a failed direct await_up leaves no gun messages in the mailbox", fun() ->
                meck:expect(gun, open, fun(_, _, _) -> {ok, pid} end),
                meck:expect(gun, await_up, fun(_, _) -> {error, timeout} end),
                ?assertMatch({error, _}, aws_lib_httpc:open("h", 80, #{})),
                ?assertEqual([], gun_messages())
            end},
            {"direct open passes tls_opts to gun:open", fun() ->
                meck:expect(gun, open, fun(_, _, Opts) ->
                    ?assertMatch(#{tls_opts := [{verify, verify_peer}]}, Opts),
                    {ok, pid}
                end),
                meck:expect(gun, await_up, fun(_, _) -> {ok, http} end),
                ?assertEqual(
                    {ok, pid},
                    aws_lib_httpc:open("h", 443, #{
                        transport => tls, tls_opts => [{verify, verify_peer}]
                    })
                )
            end}
        ]}.

gun_messages() ->
    {messages, Msgs} = process_info(self(), messages),
    [M || M <- Msgs, is_tuple(M), element(1, M) =:= gun_down orelse element(1, M) =:= gun_data].

flush_gun_messages() ->
    receive
        {gun_down, _, _, _, _} -> flush_gun_messages();
        {gun_data, _, _, _, _} -> flush_gun_messages()
    after 0 -> ok
    end.
