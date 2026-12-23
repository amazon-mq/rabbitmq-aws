%% Copyright Amazon.com, Inc. or its affiliates. All Rights Reserved.
%% SPDX-License-Identifier: Apache-2.0
%% vim:ft=erlang:
%% -*- mode: erlang; -*-

%% The single owner of the Gun request lifecycle for the plugin, including proxy tunnels.
%% Callers get an opaque conn() from open/3 and never touch the Gun pid.
-module(aws_lib_httpc).

-export([open/3, request/6, request/7, close/1, response_status/1]).

-export_type([conn/0, response/0]).

-include("aws_lib.hrl").

%% Opaque connection handle: a Gun pid, or a Gun pid plus the CONNECT tunnel stream ref.
-opaque conn() :: pid() | {tunnel, pid(), gun:stream_ref()}.

-type open_opts() :: #{
    transport => tcp | tls,
    protocols => [http | http2],
    connect_timeout => timeout(),
    %% Gun's reconnection count. Omitted, Gun defaults to 5. Always 0 for a proxy tunnel.
    retry => non_neg_integer(),
    %% Request (await/await_body) timeout, consulted only by request/7.
    timeout => timeout(),
    %% Tunnel through this HTTP proxy with CONNECT.
    proxy => aws_lib_proxy:proxy(),
    %% TLS options for the target, inside the tunnel when a proxy is set.
    tls_opts => [ssl:tls_client_option()]
}.

%% The response tuple this module produces, consumed by
%% aws_lib_response:format_response/1 and the metadata-service callers. NOTE: the first
%% status-line element is the literal atom `http_version', not an
%% http_version() string -- this is the shape the plugin has always built, so it
%% is typed as-is rather than as aws_lib.hrl's status_line() (whose first element
%% is a string).
-type response() ::
    {ok, {{http_version, status_code(), reason_phrase()}, headers(), body()}}
    | {error, term()}.

-spec open(Host :: string(), Port :: inet:port_number(), Opts :: open_opts()) ->
    {ok, conn()}
    | {error, {gun_open_failed | gun_connection_failed | proxy_connect_failed, term()}}.
%% @doc Open a Gun connection, or a CONNECT tunnel when Opts has a proxy, and wait for it to come up.
%% @end
open(Host, Port, #{proxy := Proxy} = Opts) ->
    open_tunnel(Host, Port, Proxy, Opts);
open(Host, Port, Opts) ->
    ConnectTimeout = maps:get(connect_timeout, Opts, infinity),
    GunOpts0 = #{
        transport => maps:get(transport, Opts, tcp),
        protocols => maps:get(protocols, Opts, [http]),
        connect_timeout => ConnectTimeout
    },
    GunOpts = maps:merge(GunOpts0, maps:with([retry, tls_opts], Opts)),
    case gun:open(Host, Port, GunOpts) of
        {ok, ConnPid} ->
            case gun:await_up(ConnPid, ConnectTimeout) of
                {ok, _Protocol} ->
                    {ok, ConnPid};
                {error, Reason} ->
                    gun:close(ConnPid),
                    gun:flush(ConnPid),
                    {error, {gun_connection_failed, Reason}}
            end;
        {error, Reason} ->
            {error, {gun_open_failed, Reason}}
    end.

-spec request(
    Conn :: conn(),
    Method :: method(),
    Path :: path(),
    Headers :: headers(),
    Body :: body(),
    Timeout :: timeout()
) -> response().
%% @doc Issue one request on an existing connection and read the full response.
%% Headers are normalized to binaries; the await/await_body dance is performed
%% here so its error handling lives in one place. Returns the status-line-shaped
%% tuple aws_lib_response:format_response/1 accepts, or {error, Reason} for any transport
%% or body-read failure (including a raise, which is caught).
%% @end
request(Conn, Method, Path, Headers, Body, Timeout) ->
    {ConnPid, ReqOpts} = conn_pid_and_opts(Conn),
    HeadersBin = normalize_headers(Headers),
    try
        StreamRef = do_gun_request(ConnPid, Method, Path, HeadersBin, Body, ReqOpts),
        case gun:await(ConnPid, StreamRef, Timeout) of
            {response, fin, Status, RespHeaders} ->
                {ok, {
                    {http_version, Status, status_text(Status)}, RespHeaders, <<>>
                }};
            {response, nofin, Status, RespHeaders} ->
                %% await_body/3 can return {error, timeout}; surface it rather than raise a badmatch.
                case gun:await_body(ConnPid, StreamRef, Timeout) of
                    {ok, RespBody} ->
                        {ok, {
                            {http_version, Status, status_text(Status)},
                            RespHeaders,
                            RespBody
                        }};
                    {error, Reason} ->
                        {error, Reason}
                end;
            {error, Reason} ->
                {error, Reason}
        end
    catch
        _:Error ->
            {error, Error}
    end.

-spec response_status(response()) -> {http, status_code()} | transport_error.
%% @doc The status of a response/0: `{http, StatusCode}' for a completed HTTP
%% exchange, or `transport_error' for a transport-level failure that never
%% produced a status line. Lives here, where the response/0 shape is built, so
%% callers classify the outcome without matching the raw tuple (whose status
%% line uses the literal atom `http_version', a shape a caller-side match on the
%% aws_lib.hrl status_line() type cannot see as inhabited).
%% @end
response_status({ok, {{http_version, StatusCode, _Reason}, _Headers, _Body}}) ->
    {http, StatusCode};
response_status({error, _Reason}) ->
    transport_error.

-spec request(
    Host :: string(),
    Port :: inet:port_number(),
    Method :: method(),
    Path :: path(),
    Headers :: headers(),
    Body :: body(),
    Opts :: open_opts()
) -> response().
%% @doc One-shot request: open a connection, issue the request, and close the
%% connection, whatever the outcome. The request timeout is taken from Opts
%% (`timeout' key, defaulting to the connect timeout). An open/await_up failure
%% is returned (not raised) so it flows through the caller's error handling.
%% @end
request(Host, Port, Method, Path, Headers, Body, Opts) ->
    case open(Host, Port, Opts) of
        {ok, Conn} ->
            Timeout = maps:get(timeout, Opts, maps:get(connect_timeout, Opts, infinity)),
            try
                request(Conn, Method, Path, Headers, Body, Timeout)
            after
                close(Conn)
            end;
        {error, _Reason} = Error ->
            Error
    end.

-spec close(Conn :: conn()) -> ok.
%% @doc Close a connection opened with open/3.
%% @end
close({tunnel, ConnPid, _StreamRef}) ->
    gun:close(ConnPid);
close(ConnPid) ->
    gun:close(ConnPid).

%%--------------------------------------------------------------------
%% Internal
%%--------------------------------------------------------------------

normalize_headers(Headers) ->
    [{to_binary(Key), to_binary(Value)} || {Key, Value} <- Headers].

to_binary(Value) when is_binary(Value) -> Value;
to_binary(Value) when is_list(Value) -> list_to_binary(Value).

open_tunnel(Host, Port, #{host := ProxyHost, port := ProxyPort} = Proxy, Opts) ->
    Deadline = deadline(maps:get(connect_timeout, Opts, infinity)),
    GunOpts = #{
        transport => tcp,
        protocols => [http],
        connect_timeout => remaining(Deadline),
        retry => 0
    },
    case gun:open(ProxyHost, ProxyPort, GunOpts) of
        {ok, ConnPid} ->
            case await_tunnel(ConnPid, Host, Port, Proxy, Opts, Deadline) of
                {ok, StreamRef} ->
                    {ok, {tunnel, ConnPid, StreamRef}};
                {error, _} = Error ->
                    gun:close(ConnPid),
                    gun:flush(ConnPid),
                    Error
            end;
        {error, Reason} ->
            {error, {gun_open_failed, Reason}}
    end.

await_tunnel(ConnPid, Host, Port, Proxy, Opts, Deadline) ->
    case gun:await_up(ConnPid, remaining(Deadline)) of
        {ok, _Protocol} ->
            Dest = destination(Host, Port, Opts, Deadline),
            StreamRef = gun:connect(ConnPid, Dest, proxy_headers(Proxy)),
            await_connect(ConnPid, StreamRef, Deadline);
        {error, Reason} ->
            {error, {gun_connection_failed, Reason}}
    end.

await_connect(ConnPid, StreamRef, Deadline) ->
    case gun:await(ConnPid, StreamRef, remaining(Deadline)) of
        {inform, _Status, _Headers} ->
            await_connect(ConnPid, StreamRef, Deadline);
        {response, _IsFin, Status, _Headers} when Status >= 200, Status < 300 ->
            case gun:await(ConnPid, StreamRef, remaining(Deadline)) of
                {up, _Protocol} -> {ok, StreamRef};
                {error, Reason} -> {error, {gun_connection_failed, Reason}};
                Other -> {error, {gun_connection_failed, {unexpected, Other}}}
            end;
        {response, _IsFin, Status, _Headers} ->
            {error, {proxy_connect_failed, Status}};
        {error, Reason} ->
            {error, {gun_connection_failed, Reason}};
        Other ->
            {error, {gun_connection_failed, {unexpected, Other}}}
    end.

%% Gun requires exactly one protocol for a plain tunnel, so a tcp target always uses [http].
destination(Host, Port, Opts, Deadline) ->
    case maps:get(transport, Opts, tcp) of
        tls ->
            #{
                host => Host,
                port => Port,
                transport => tls,
                protocols => maps:get(protocols, Opts, [http]),
                tls_opts => maps:get(tls_opts, Opts, []),
                tls_handshake_timeout => remaining(Deadline)
            };
        tcp ->
            #{host => Host, port => Port, transport => tcp, protocols => [http]}
    end.

%% Gun keeps the CONNECT destination in its stream state, so credentials go in a header instead.
proxy_headers(#{username := User, password := Pass}) ->
    [
        {<<"proxy-authorization">>,
            <<"Basic ", (base64:encode(<<User/binary, ":", Pass/binary>>))/binary>>}
    ];
proxy_headers(_Proxy) ->
    [].

deadline(infinity) -> infinity;
deadline(Timeout) -> erlang:monotonic_time(millisecond) + Timeout.

remaining(infinity) -> infinity;
remaining(Deadline) -> max(0, Deadline - erlang:monotonic_time(millisecond)).

conn_pid_and_opts({tunnel, ConnPid, StreamRef}) -> {ConnPid, #{tunnel => StreamRef}};
conn_pid_and_opts(ConnPid) -> {ConnPid, #{}}.

%% The direct path keeps gun:get/3 so existing callers and mocks see no change.
do_gun_request(Conn, get, Path, Headers, _Body, ReqOpts) when map_size(ReqOpts) =:= 0 ->
    gun:get(Conn, Path, Headers);
do_gun_request(Conn, get, Path, Headers, _Body, ReqOpts) ->
    gun:get(Conn, Path, Headers, ReqOpts);
do_gun_request(Conn, post, Path, Headers, Body, ReqOpts) ->
    gun:post(Conn, Path, Headers, Body, ReqOpts);
do_gun_request(Conn, put, Path, Headers, Body, ReqOpts) ->
    gun:put(Conn, Path, Headers, Body, ReqOpts);
do_gun_request(Conn, head, Path, Headers, _Body, ReqOpts) ->
    gun:head(Conn, Path, Headers, ReqOpts);
do_gun_request(Conn, delete, Path, Headers, _Body, ReqOpts) ->
    gun:delete(Conn, Path, Headers, ReqOpts);
do_gun_request(Conn, patch, Path, Headers, Body, ReqOpts) ->
    gun:patch(Conn, Path, Headers, Body, ReqOpts);
do_gun_request(Conn, options, Path, Headers, _Body, ReqOpts) ->
    gun:options(Conn, Path, Headers, ReqOpts).

%% The reason phrase for a status code, used to build the status line Gun does
%% not carry. Response construction, so it lives here alongside the rest of the
%% response/0 shaping rather than in aws_lib_response, which only interprets a
%% response.
status_text(200) -> "OK";
status_text(206) -> "Partial Content";
status_text(400) -> "Bad Request";
status_text(401) -> "Unauthorized";
status_text(403) -> "Forbidden";
status_text(404) -> "Not Found";
status_text(416) -> "Range Not Satisfiable";
status_text(500) -> "Internal Server Error";
status_text(Code) -> integer_to_list(Code).
