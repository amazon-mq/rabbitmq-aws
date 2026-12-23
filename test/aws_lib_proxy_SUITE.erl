%% Copyright Amazon.com, Inc. or its affiliates. All Rights Reserved.
%% SPDX-License-Identifier: Apache-2.0
%% vim:ft=erlang:
%% -*- mode: erlang; -*-

%% Proxy tunnels over real sockets: a fake CONNECT proxy plus TLS and TCP origin servers.
-module(aws_lib_proxy_SUITE).

-include_lib("common_test/include/ct.hrl").
-include_lib("eunit/include/eunit.hrl").
-include_lib("public_key/include/public_key.hrl").

-compile([export_all, nowarn_export_all]).

-define(LISTEN_OPTS, [binary, {active, false}, {reuseaddr, true}, {ip, {127, 0, 0, 1}}]).
-define(PROXY_OS_ENV, [
    "HTTPS_PROXY", "https_proxy", "HTTP_PROXY", "http_proxy", "NO_PROXY", "no_proxy"
]).
-define(PROXY_APP_ENV, [proxy_https_proxy, proxy_http_proxy, proxy_no_proxy]).
-define(CONNECT_200, <<"HTTP/1.1 200 Connection established\r\n\r\n">>).
-define(ORIGIN_200,
    <<"HTTP/1.1 200 OK\r\ncontent-type: text/plain\r\ncontent-length: 2\r\n\r\nok">>
).
-define(GUN_TAGS, [gun_up, gun_down, gun_data, gun_response, gun_error, gun_inform, gun_tunnel_up]).

all() ->
    [
        https_target_through_tunnel,
        credentials_only_reach_proxy,
        refused_connect,
        proxy_closes_after_200,
        silent_proxy_times_out,
        tls_failure_in_tunnel,
        http_target_through_tunnel,
        aws_lib_get_follows_no_proxy,
        aws_lib_407_is_not_retried,
        aws_lib_invalid_proxy_fails_closed,
        aws_lib_reuse_follows_proxy_change
    ].

init_per_suite(Config) ->
    SavedEnv = save_proxy_env(),
    clear_proxy_env(),
    {ok, _} = application:ensure_all_started(ssl),
    {ok, _} = application:ensure_all_started(gun),
    {ServerOpts, CaCerts} = test_pki(),
    {_, OtherCaCerts} = test_pki(),
    [
        {saved_proxy_env, SavedEnv},
        {server_opts, ServerOpts},
        {cacerts, CaCerts},
        {other_cacerts, OtherCaCerts}
        | Config
    ].

end_per_suite(Config) ->
    restore_proxy_env(?config(saved_proxy_env, Config)).

end_per_testcase(_Case, _Config) ->
    os:unsetenv("AWS_ENDPOINT_URL"),
    ok.

%%--------------------------------------------------------------------
%% Test cases
%%--------------------------------------------------------------------

%% Both requests share the one tunnel, so the proxy sees a single CONNECT.
https_target_through_tunnel(Config) ->
    {OriginPort, ProxyPort, {ok, Conn}} = open_tunnel(tls, tunnel, #{}, Config),
    assert_get_ok(Conn),
    assert_get_ok(Conn),
    assert_connect(ProxyPort, OriginPort),
    assert_no_proxy_request(ProxyPort),
    aws_lib_httpc:close(Conn),
    assert_no_gun_messages().

credentials_only_reach_proxy(Config) ->
    OriginPort = start_origin(tls, Config),
    ProxyPort = start_proxy(tunnel),
    Opts0 = tunnel_opts(tls, ProxyPort, Config),
    Opts = Opts0#{proxy => (maps:get(proxy, Opts0))#{username => <<"u">>, password => <<"p:w">>}},
    {ok, Conn} = aws_lib_httpc:open("localhost", OriginPort, Opts),
    {ok, _} = http_get(Conn),
    {_, ProxyHeaders} = receive_proxy_request(ProxyPort),
    Expected = <<"Basic ", (base64:encode(<<"u:p:w">>))/binary>>,
    ?assertEqual(Expected, proplists:get_value(<<"proxy-authorization">>, ProxyHeaders)),
    {_, OriginHeaders} = receive_origin_request(),
    ?assertEqual(undefined, proplists:get_value(<<"proxy-authorization">>, OriginHeaders)),
    aws_lib_httpc:close(Conn).

%% The body and connection: close variant is how real proxies send a 407.
refused_connect(Config) ->
    lists:foreach(
        fun({_, Status} = Mode) ->
            Opts = tunnel_opts(tls, start_proxy(Mode), Config),
            Result = timed(3000, fun() -> aws_lib_httpc:open("localhost", 443, Opts) end),
            ?assertEqual({error, {proxy_connect_failed, Status}}, Result),
            assert_no_gun_messages()
        end,
        [{refuse, 407}, {refuse, 403}, {refuse_with_body, 407}]
    ).

%% The proxy closes the socket once the first tunneled bytes arrive, so open/3 succeeds first.
proxy_closes_after_200(Config) ->
    {_, _, {ok, Conn}} = open_tunnel(tcp, close_after_200, #{}, Config),
    ?assertMatch({error, {stream_error, _}}, timed(3000, fun() -> http_get(Conn) end)),
    aws_lib_httpc:close(Conn),
    flush_gun_down(),
    assert_no_gun_messages().

silent_proxy_times_out(Config) ->
    Opts = (tunnel_opts(tls, start_proxy(silent), Config))#{connect_timeout => 300},
    Result = timed(1300, fun() -> aws_lib_httpc:open("localhost", 443, Opts) end),
    ?assertEqual({error, {gun_connection_failed, timeout}}, Result),
    assert_no_gun_messages().

tls_failure_in_tunnel(Config) ->
    Extra = #{tls_opts => [{cacerts, ?config(other_cacerts, Config)}]},
    {OriginPort, ProxyPort, Result} = open_tunnel(tls, tunnel, Extra, Config),
    ?assertMatch({error, {gun_connection_failed, _}}, Result),
    assert_connect(ProxyPort, OriginPort),
    receive
        {origin_tls_error, _} -> ok
    after 1000 -> ct:fail(no_origin_tls_error)
    end,
    assert_no_gun_messages().

%% Two protocols must not reach Gun's plain tunnel, and a 1xx before the 200 must be skipped.
http_target_through_tunnel(Config) ->
    lists:foreach(
        fun({Mode, Protocols}) ->
            Extra = #{protocols => Protocols},
            {OriginPort, ProxyPort, {ok, Conn}} = open_tunnel(tcp, Mode, Extra, Config),
            assert_get_ok(Conn),
            assert_connect(ProxyPort, OriginPort),
            aws_lib_httpc:close(Conn),
            assert_no_gun_messages()
        end,
        [{tunnel, [http2, http]}, {inform_then_tunnel, [http]}]
    ).

aws_lib_get_follows_no_proxy(Config) ->
    {OriginPort, ProxyPort} = aws_lib_setup(tunnel, Config),
    Proxy = #{http_proxy => proxy_url(ProxyPort)},
    ?assertMatch({ok, _, _}, aws_lib:get("s3", "/", test_state(Proxy))),
    assert_connect(ProxyPort, OriginPort),
    ?assertMatch({<<"GET ", _/binary>>, _}, receive_origin_request()),
    ?assertMatch({ok, _, _}, aws_lib:get("s3", "/", test_state(Proxy#{no_proxy => "localhost"}))),
    ?assertMatch({<<"GET ", _/binary>>, _}, receive_origin_request()),
    assert_no_proxy_request(ProxyPort).

aws_lib_407_is_not_retried(Config) ->
    {OriginPort, ProxyPort} = aws_lib_setup({refuse_with_body, 407}, Config),
    State = test_state(#{http_proxy => proxy_url(ProxyPort)}),
    Result = timed(3000, fun() -> aws_lib:api_get_request("s3", "/", State) end),
    ?assertMatch({error, {proxy_connect_failed, 407}, _}, Result),
    assert_connect(ProxyPort, OriginPort),
    assert_no_proxy_request(ProxyPort),
    assert_no_origin_request(),
    assert_no_gun_messages().

aws_lib_invalid_proxy_fails_closed(Config) ->
    {_, ProxyPort} = aws_lib_setup(tunnel, Config),
    %% The URL names the live fake proxy, so a wrong fallback would show up as a CONNECT.
    State = test_state(#{http_proxy => "https://127.0.0.1:" ++ integer_to_list(ProxyPort)}),
    ?assertMatch({error, {invalid_proxy, _}, _}, aws_lib:api_get_request("s3", "/", State)),
    ?assertMatch({error, {invalid_proxy, _}, undefined}, aws_lib:get("s3", "/", State)),
    assert_no_proxy_request(ProxyPort),
    assert_no_origin_request(),
    assert_no_gun_messages().

aws_lib_reuse_follows_proxy_change(Config) ->
    {OriginPort, ProxyPort1} = aws_lib_setup(tunnel, Config),
    ProxyPort2 = start_proxy(tunnel),
    S0 = aws_lib:enable_connection_reuse(test_state(#{http_proxy => proxy_url(ProxyPort1)})),
    {ok, _, S1} = aws_lib:api_get_request("s3", "/", S0),
    {ok, _, S2} = aws_lib:api_get_request("s3", "/", S1),
    assert_connect(ProxyPort1, OriginPort),
    assert_no_proxy_request(ProxyPort1),
    {ok, S3} = aws_lib:set_proxy(#{http_proxy => proxy_url(ProxyPort2)}, S2),
    {ok, _, S4} = aws_lib:api_get_request("s3", "/", S3),
    assert_connect(ProxyPort2, OriginPort),
    assert_no_proxy_request(ProxyPort1),
    assert_no_proxy_request(ProxyPort2),
    _ = aws_lib:close_reuse_connection(S4),
    assert_no_gun_messages().

%%--------------------------------------------------------------------
%% Helpers
%%--------------------------------------------------------------------

save_proxy_env() ->
    {
        [{Name, os:getenv(Name)} || Name <- ?PROXY_OS_ENV],
        [{Key, application:get_env(aws, Key)} || Key <- ?PROXY_APP_ENV]
    }.

clear_proxy_env() ->
    [os:unsetenv(Name) || Name <- ?PROXY_OS_ENV],
    [application:unset_env(aws, Key) || Key <- ?PROXY_APP_ENV],
    ok.

restore_proxy_env({OsEnv, AppEnv}) ->
    clear_proxy_env(),
    [os:putenv(Name, Value) || {Name, Value} <- OsEnv, Value =/= false],
    [application:set_env(aws, Key, Value) || {Key, {ok, Value}} <- AppEnv],
    ok.

test_pki() ->
    San = #'Extension'{
        extnID = ?'id-ce-subjectAltName',
        extnValue = [{dNSName, "localhost"}],
        critical = false
    },
    %% The default chain fails the TLS 1.3 handshake with unable_to_supply_acceptable_cert.
    Key = [{digest, sha256}, {key, {namedCurve, secp256r1}}],
    #{server_config := ServerOpts, client_config := ClientOpts} = public_key:pkix_test_data(#{
        server_chain => #{root => Key, intermediates => [], peer => [{extensions, [San]} | Key]},
        client_chain => #{root => Key, intermediates => [], peer => Key}
    }),
    {ServerOpts, proplists:get_value(cacerts, ClientOpts)}.

proxy_url(Port) -> "http://127.0.0.1:" ++ integer_to_list(Port).

tunnel_opts(tcp, ProxyPort, _Config) ->
    #{
        transport => tcp,
        protocols => [http],
        connect_timeout => 1000,
        proxy => #{host => "127.0.0.1", port => ProxyPort}
    };
tunnel_opts(tls, ProxyPort, Config) ->
    (tunnel_opts(tcp, ProxyPort, Config))#{
        transport => tls, tls_opts => [{cacerts, ?config(cacerts, Config)}]
    }.

open_tunnel(Transport, Mode, Extra, Config) ->
    OriginPort = start_origin(Transport, Config),
    ProxyPort = start_proxy(Mode),
    Opts = maps:merge(tunnel_opts(Transport, ProxyPort, Config), Extra),
    {OriginPort, ProxyPort, aws_lib_httpc:open("localhost", OriginPort, Opts)}.

aws_lib_setup(Mode, Config) ->
    OriginPort = start_origin(tcp, Config),
    true = os:putenv("AWS_ENDPOINT_URL", "http://localhost:" ++ integer_to_list(OriginPort)),
    {OriginPort, start_proxy(Mode)}.

http_get(Conn) -> aws_lib_httpc:request(Conn, get, "/", [], <<>>, 1000).

assert_get_ok(Conn) ->
    ?assertMatch({ok, {{http_version, 200, _}, _, <<"ok">>}}, http_get(Conn)).

timed(MaxMillis, Fun) ->
    {Micros, Result} = timer:tc(Fun),
    ?assert(Micros < MaxMillis * 1000),
    Result.

test_state(Proxy) ->
    {ok, S0} = aws_lib:set_credentials("AKIDEXAMPLE", "secret", aws_lib:new("us-east-1")),
    {ok, S1} = aws_lib:set_timeout(1000, S0),
    {ok, S} = aws_lib:set_proxy(Proxy, S1),
    S.

receive_proxy_request(ProxyPort) ->
    receive
        {proxy_request, ProxyPort, Line, Headers} -> {Line, Headers}
    after 1000 -> ct:fail(no_proxy_request)
    end.

assert_connect(ProxyPort, Origin) ->
    {Line, _} = receive_proxy_request(ProxyPort),
    ?assertEqual(<<"CONNECT localhost:", (integer_to_binary(Origin))/binary, " HTTP/1.1">>, Line).

assert_no_proxy_request(ProxyPort) ->
    receive
        {proxy_request, ProxyPort, Line, _} -> ct:fail({unexpected_connect, Line})
    after 200 -> ok
    end.

receive_origin_request() ->
    receive
        {origin_request, Line, Headers} -> {Line, Headers}
    after 1000 -> ct:fail(no_origin_request)
    end.

assert_no_origin_request() ->
    receive
        {origin_request, Line, _} -> ct:fail({unexpected_origin_request, Line})
    after 0 -> ok
    end.

%% A Gun connection that drops after it came up sends its owner `gun_down',
%% and `aws_lib_httpc:close/1' does not flush it.
flush_gun_down() ->
    receive
        {gun_down, _, _, _, _} -> flush_gun_down()
    after 0 -> ok
    end.

assert_no_gun_messages() ->
    {messages, Msgs} = process_info(self(), messages),
    ?assertEqual([], [M || M <- Msgs, is_tuple(M), lists:member(element(1, M), ?GUN_TAGS)]).

%% Listens on a free port and runs Handle(Sock, Port) in its own process for each connection.
start_listener(Mod, Opts, Handle) ->
    Owner = self(),
    Pid = spawn(fun() ->
        {ok, LSock} = Mod:listen(0, ?LISTEN_OPTS ++ Opts),
        {ok, {_, Port}} = sockname(Mod, LSock),
        Owner ! {listen_port, self(), Port},
        accept_loop(Mod, LSock, fun(Sock) -> Handle(Sock, Port) end, Owner)
    end),
    receive
        {listen_port, Pid, Port} -> Port
    after 5000 -> ct:fail(listen_timeout)
    end.

sockname(gen_tcp, LSock) -> inet:sockname(LSock);
sockname(ssl, LSock) -> ssl:sockname(LSock).

accept(gen_tcp, LSock) -> gen_tcp:accept(LSock, 100);
accept(ssl, LSock) -> ssl:transport_accept(LSock, 100).

%% Listeners poll so they stop once the test case process that started them is gone.
accept_loop(Mod, LSock, Handle, Owner) ->
    case accept(Mod, LSock) of
        {ok, Sock} ->
            Handler = spawn(fun() ->
                receive
                    go -> Handle(Sock)
                end
            end),
            ok = Mod:controlling_process(Sock, Handler),
            Handler ! go,
            accept_loop(Mod, LSock, Handle, Owner);
        {error, timeout} ->
            case is_process_alive(Owner) of
                true -> accept_loop(Mod, LSock, Handle, Owner);
                false -> Mod:close(LSock)
            end
    end.

%% Fake proxy. Modes: tunnel, inform_then_tunnel, close_after_200, {refuse, S}, {refuse_with_body, S}, silent.
start_proxy(Mode) ->
    Recorder = self(),
    start_listener(gen_tcp, [], fun(Sock, Port) -> proxy_conn(Sock, Port, Mode, Recorder) end).

proxy_conn(Sock, Port, Mode, Recorder) ->
    {Line, Headers, _Rest} = recv_head(gen_tcp, Sock, <<>>),
    Recorder ! {proxy_request, Port, Line, Headers},
    case Mode of
        tunnel ->
            tunnel(Sock, Line, []);
        inform_then_tunnel ->
            tunnel(Sock, Line, [<<"HTTP/1.1 100 Continue\r\n\r\n">>]);
        close_after_200 ->
            ok = gen_tcp:send(Sock, ?CONNECT_200),
            _ = gen_tcp:recv(Sock, 0, 5000),
            gen_tcp:close(Sock);
        {refuse, Status} ->
            ok = gen_tcp:send(Sock, refusal(Status, "", "")),
            wait_closed(Sock);
        {refuse_with_body, Status} ->
            Extra =
                "proxy-authenticate: Basic realm=\"test\"\r\n"
                "connection: close\r\ncontent-type: text/html\r\n",
            ok = gen_tcp:send(Sock, refusal(Status, Extra, "<html>proxy auth required</html>")),
            gen_tcp:close(Sock);
        silent ->
            wait_closed(Sock)
    end.

refusal(Status, Headers, Body) ->
    Fmt = "HTTP/1.1 ~b Refused\r\n~scontent-length: ~b\r\n\r\n~s",
    io_lib:format(Fmt, [Status, Headers, length(Body), Body]).

%% The 200 goes out alone: Gun crashes if tunneled bytes share a packet with the CONNECT response.
tunnel(Sock, Line, Preamble) ->
    [<<"CONNECT">>, Authority, _Version] = binary:split(Line, <<" ">>, [global]),
    #{host := Host, port := Port} = uri_string:parse(<<"//", Authority/binary>>),
    {ok, Up} = gen_tcp:connect(binary_to_list(Host), Port, [binary, {active, true}]),
    [ok = gen_tcp:send(Sock, P) || P <- Preamble],
    ok = gen_tcp:send(Sock, ?CONNECT_200),
    ok = inet:setopts(Sock, [{active, true}]),
    relay(Sock, Up).

wait_closed(Sock) ->
    ok = inet:setopts(Sock, [{active, true}]),
    receive
        {tcp_closed, Sock} -> ok
    after 10000 -> gen_tcp:close(Sock)
    end.

relay(Client, Up) ->
    receive
        {tcp, Client, Data} ->
            ok = gen_tcp:send(Up, Data),
            relay(Client, Up);
        {tcp, Up, Data} ->
            ok = gen_tcp:send(Client, Data),
            relay(Client, Up);
        {tcp_closed, _} ->
            gen_tcp:close(Client),
            gen_tcp:close(Up)
    end.

%% Origin server that answers every request with 200 and body "ok", over tcp or tls.
start_origin(tcp, _Config) ->
    Recorder = self(),
    start_listener(gen_tcp, [], fun(Sock, _) -> origin_conn(gen_tcp, Sock, <<>>, Recorder) end);
start_origin(tls, Config) ->
    Recorder = self(),
    start_listener(ssl, ?config(server_opts, Config), fun(TSock, _) ->
        case ssl:handshake(TSock, 5000) of
            {ok, Sock} -> origin_conn(ssl, Sock, <<>>, Recorder);
            {error, Reason} -> Recorder ! {origin_tls_error, Reason}
        end
    end).

origin_conn(Mod, Sock, Acc, Recorder) ->
    case recv_head(Mod, Sock, Acc) of
        {Line, Headers, Rest} ->
            Recorder ! {origin_request, Line, Headers},
            ok = Mod:send(Sock, ?ORIGIN_200),
            origin_conn(Mod, Sock, Rest, Recorder);
        closed ->
            Mod:close(Sock)
    end.

recv_head(Mod, Sock, Acc) ->
    case binary:split(Acc, <<"\r\n\r\n">>) of
        [Head, Rest] ->
            [Line | HeaderLines] = binary:split(Head, <<"\r\n">>, [global, trim_all]),
            {Line, [header(H) || H <- HeaderLines], Rest};
        [_] ->
            case Mod:recv(Sock, 0, 10000) of
                {ok, Data} -> recv_head(Mod, Sock, <<Acc/binary, Data/binary>>);
                {error, _} -> closed
            end
    end.

header(Line) ->
    [Name, Value] = binary:split(Line, <<":">>),
    {string:lowercase(Name), string:trim(Value)}.
