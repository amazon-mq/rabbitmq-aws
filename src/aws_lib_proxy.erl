%% Copyright Amazon.com, Inc. or its affiliates. All Rights Reserved.
%% SPDX-License-Identifier: Apache-2.0
%% vim:ft=erlang:
%% -*- mode: erlang; -*-

%% Decides whether an AWS API request goes through an HTTP proxy. Pure code with no env reads.
-module(aws_lib_proxy).

-export([for_target/4, url_for/2, redact/1]).

-export_type([settings/0, proxy/0]).

-type settings() :: #{
    https_proxy => string(),
    http_proxy => string(),
    no_proxy => string()
}.

-type proxy() :: #{
    host := string() | inet:ip_address(),
    port := inet:port_number(),
    username => binary(),
    password => binary()
}.

-define(DEFAULT_PROXY_PORT, 80).

-spec for_target(http | https, string(), inet:port_number(), settings()) ->
    direct | {proxy, proxy()} | {error, {invalid_proxy, term()}}.
%% @doc The proxy to use for a target, `direct' when none applies, or an error for a bad proxy URL.
for_target(Scheme, Host, Port, Settings) ->
    case url_for(Scheme, Settings) of
        undefined ->
            direct;
        Url ->
            case no_proxy_match(maps:get(no_proxy, Settings, ""), Host, Port) of
                true -> direct;
                false -> parse_url(Url)
            end
    end.

-spec url_for(http | https, settings()) -> string() | undefined.
%% @doc The configured proxy URL for a target scheme.
url_for(https, Settings) -> non_empty(maps:get(https_proxy, Settings, ""));
url_for(http, Settings) -> non_empty(maps:get(http_proxy, Settings, "")).

-spec redact(string()) -> string().
%% @doc The URL with everything up to the last `@' removed, so no user info survives.
redact(Url) ->
    {Prefix, Rest} = split_scheme(Url),
    case string:split(Rest, "@", trailing) of
        [_UserInfo, HostPart] -> Prefix ++ HostPart;
        [HostPart] -> Prefix ++ HostPart
    end.

%% Splits off a leading `scheme://', which only counts when it starts the string.
split_scheme(Url) ->
    case re:run(Url, "^[A-Za-z][A-Za-z0-9+.-]*://", [unicode, {capture, first, list}]) of
        {match, [Prefix]} -> {Prefix, lists:nthtail(length(Prefix), Url)};
        nomatch -> {"", Url}
    end.

non_empty("") -> undefined;
non_empty(Value) -> Value.

parse_url(Url0) ->
    Url =
        case split_scheme(Url0) of
            {"", _} -> "http://" ++ Url0;
            _ -> Url0
        end,
    case uri_string:parse(Url) of
        #{scheme := Scheme} = Uri ->
            case string:lowercase(Scheme) of
                "http" -> from_uri(Uri);
                Other -> {error, {invalid_proxy, {unsupported_scheme, Other}}}
            end;
        _ ->
            {error, {invalid_proxy, malformed}}
    end.

from_uri(#{host := Host} = Uri) when Host =/= "" ->
    case {port(maps:get(port, Uri, undefined)), user_info(maps:get(userinfo, Uri, undefined))} of
        {{ok, Port}, {ok, Auth}} ->
            {proxy, maps:merge(#{host => host_term(Host), port => Port}, Auth)};
        _ ->
            {error, {invalid_proxy, malformed}}
    end;
from_uri(_) ->
    {error, {invalid_proxy, malformed}}.

port(undefined) -> {ok, ?DEFAULT_PROXY_PORT};
port(Port) when is_integer(Port), Port > 0, Port < 65536 -> {ok, Port};
port(_) -> error.

user_info(undefined) ->
    {ok, #{}};
user_info(UserInfo) ->
    {User, Pass} =
        case string:split(UserInfo, ":") of
            [U, P] -> {U, P};
            [U] -> {U, ""}
        end,
    case {decode(User), decode(Pass)} of
        {{ok, U1}, {ok, P1}} -> {ok, #{username => U1, password => P1}};
        _ -> error
    end.

%% Percent-decodes to raw bytes with no UTF-8 check, which is what Basic auth sends.
decode(Value) ->
    decode_bytes(unicode:characters_to_binary(Value), <<>>).

decode_bytes(<<>>, Acc) ->
    {ok, Acc};
decode_bytes(<<$%, H, L, Rest/binary>>, Acc) ->
    case {hex(H), hex(L)} of
        {{ok, High}, {ok, Low}} -> decode_bytes(Rest, <<Acc/binary, (High * 16 + Low)>>);
        _ -> error
    end;
decode_bytes(<<$%, _/binary>>, _Acc) ->
    error;
decode_bytes(<<C, Rest/binary>>, Acc) ->
    decode_bytes(Rest, <<Acc/binary, C>>).

hex(C) when C >= $0, C =< $9 -> {ok, C - $0};
hex(C) when C >= $a, C =< $f -> {ok, C - $a + 10};
hex(C) when C >= $A, C =< $F -> {ok, C - $A + 10};
hex(_) -> error.

host_term(Host) ->
    case inet:parse_strict_address(Host) of
        {ok, Ip} -> Ip;
        _ -> Host
    end.

no_proxy_match(NoProxy, Host, Port) ->
    Target = normalize_host(Host),
    TargetIp = ip(Target),
    Entries = [string:lowercase(string:trim(E)) || E <- string:split(NoProxy, ",", all)],
    lists:any(
        fun(Entry) -> entry_match(Entry, Target, TargetIp, Port) end,
        [E || E <- Entries, E =/= ""]
    ).

normalize_host("[" ++ Rest) -> normalize_host(string:trim(Rest, trailing, "]"));
normalize_host(Host) -> string:lowercase(string:trim(Host, trailing, ".")).

entry_match("*", _Target, _TargetIp, _Port) ->
    true;
entry_match(Entry, Target, TargetIp, Port) ->
    case split_port(Entry) of
        {ok, EntryHost, EntryPort} when EntryPort =:= any; EntryPort =:= Port ->
            host_match(EntryHost, Target, TargetIp);
        _ ->
            false
    end.

%% A single colon means host:port. More than one means a bare IPv6 address with no port.
split_port("[" ++ Rest) ->
    case string:split(Rest, "]") of
        [Ip, ""] -> {ok, Ip, any};
        [Ip, ":" ++ PortStr] -> with_port(Ip, PortStr);
        _ -> error
    end;
split_port(Entry) ->
    case string:split(Entry, ":", all) of
        [Host, PortStr] -> with_port(Host, PortStr);
        _ -> {ok, Entry, any}
    end.

with_port(Host, PortStr) ->
    case string:to_integer(PortStr) of
        {Port, ""} when Port > 0, Port < 65536 -> {ok, Host, Port};
        _ -> error
    end.

host_match(EntryHost, Target, TargetIp) ->
    case string:split(EntryHost, "/") of
        [Net, Bits] ->
            cidr_match(ip(Net), string:to_integer(Bits), TargetIp);
        [_] ->
            case ip(EntryHost) of
                undefined when TargetIp =:= undefined ->
                    name_match(string:trim(EntryHost, both, "."), Target);
                undefined ->
                    false;
                EntryIp ->
                    EntryIp =:= TargetIp
            end
    end.

name_match("", _Target) -> false;
name_match(Name, Target) -> Target =:= Name orelse lists:suffix("." ++ Name, Target).

cidr_match(Net, {Bits, ""}, Ip) when
    is_tuple(Net), is_tuple(Ip), tuple_size(Net) =:= tuple_size(Ip)
->
    Width = width(Net),
    case Bits >= 0 andalso Bits =< Width of
        true ->
            Shift = Width - Bits,
            (to_int(Net) bsr Shift) =:= (to_int(Ip) bsr Shift);
        false ->
            false
    end;
cidr_match(_Net, _Bits, _Ip) ->
    false.

width(Ip) when tuple_size(Ip) =:= 4 -> 32;
width(_Ip) -> 128.

to_int(Ip) when tuple_size(Ip) =:= 4 ->
    lists:foldl(fun(Byte, Acc) -> (Acc bsl 8) bor Byte end, 0, tuple_to_list(Ip));
to_int(Ip) ->
    lists:foldl(fun(Word, Acc) -> (Acc bsl 16) bor Word end, 0, tuple_to_list(Ip)).

ip(Value) ->
    case inet:parse_strict_address(Value) of
        {ok, Ip} -> Ip;
        _ -> undefined
    end.
