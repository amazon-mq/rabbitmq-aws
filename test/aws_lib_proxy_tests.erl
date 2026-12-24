%% Copyright Amazon.com, Inc. or its affiliates. All Rights Reserved.
%% SPDX-License-Identifier: Apache-2.0
%% vim:ft=erlang:
%% -*- mode: erlang; -*-

-module(aws_lib_proxy_tests).

-include_lib("eunit/include/eunit.hrl").

https(Url) -> #{https_proxy => Url}.

target(Settings) -> aws_lib_proxy:for_target(https, "sts.amazonaws.com", 443, Settings).

parse_test_() ->
    [
        {"no proxy configured is direct", ?_assertEqual(direct, target(#{}))},
        {"an empty proxy is direct", ?_assertEqual(direct, target(https("")))},
        {"host and port",
            ?_assertEqual(
                {proxy, #{host => "proxy.internal", port => 3128}},
                target(https("http://proxy.internal:3128"))
            )},
        {"no scheme means http",
            ?_assertEqual(
                {proxy, #{host => "proxy.internal", port => 3128}},
                target(https("proxy.internal:3128"))
            )},
        {"no port means 80",
            ?_assertEqual(
                {proxy, #{host => "proxy.internal", port => 80}},
                target(https("http://proxy.internal"))
            )},
        {"upper case scheme",
            ?_assertEqual(
                {proxy, #{host => "proxy.internal", port => 3128}},
                target(https("HTTP://proxy.internal:3128"))
            )},
        {"IPv4 host becomes a tuple",
            ?_assertEqual(
                {proxy, #{host => {10, 0, 0, 1}, port => 3128}},
                target(https("http://10.0.0.1:3128"))
            )},
        {"bracketed IPv6 host becomes a tuple",
            ?_assertEqual(
                {proxy, #{host => {0, 0, 0, 0, 0, 0, 0, 1}, port => 3128}},
                target(https("http://[::1]:3128"))
            )},
        {"user info is percent-decoded",
            ?_assertEqual(
                {proxy, #{
                    host => "proxy.internal",
                    port => 3128,
                    username => <<"us er">>,
                    password => <<"p@ss:word">>
                }},
                target(https("http://us%20er:p%40ss%3Aword@proxy.internal:3128"))
            )},
        {"user without password",
            ?_assertEqual(
                {proxy, #{host => "p", port => 80, username => <<"user">>, password => <<>>}},
                target(https("http://user@p"))
            )},
        {"https proxy scheme is rejected",
            ?_assertEqual(
                {error, {invalid_proxy, {unsupported_scheme, "https"}}},
                target(https("https://proxy.internal:3128"))
            )},
        {"socks scheme is rejected",
            ?_assertEqual(
                {error, {invalid_proxy, {unsupported_scheme, "socks5"}}},
                target(https("socks5://proxy.internal:1080"))
            )},
        {"bad port is malformed",
            ?_assertEqual(
                {error, {invalid_proxy, malformed}},
                target(https("http://proxy.internal:99999"))
            )},
        {"non numeric port is malformed",
            ?_assertEqual(
                {error, {invalid_proxy, malformed}},
                target(https("http://user:secret@proxy.internal:abc"))
            )},
        {"missing host is malformed",
            ?_assertEqual(
                {error, {invalid_proxy, malformed}},
                target(https("http://"))
            )},
        {"error terms never hold the password", fun() ->
            Error = target(https("http://user:secret@proxy.internal:abc")),
            ?assertEqual(
                nomatch, string:find(lists:flatten(io_lib:format("~tp", [Error])), "secret")
            )
        end}
    ].

leak_test_() ->
    NoLeak = fun(Url, Needles) ->
        Error = target(https(Url)),
        Text = lists:flatten(io_lib:format("~tp", [Error])),
        [?assertEqual(nomatch, string:find(Text, N)) || N <- Needles],
        Error
    end,
    [
        {"percent FF in the password is the raw byte 255",
            ?_assertEqual(
                {proxy, #{
                    host => "h", port => 80, username => <<"u">>, password => <<"secret", 255>>
                }},
                target(https("http://u:secret%FF@h"))
            )},
        {"bad percent escape is malformed without leaking", fun() ->
            ?assertEqual(
                {error, {invalid_proxy, malformed}}, NoLeak("http://u:%zzsecret@h", ["secret"])
            )
        end},
        {"truncated percent escape is malformed without leaking", fun() ->
            ?assertEqual(
                {error, {invalid_proxy, malformed}}, NoLeak("http://u:secret%4@h", ["secret"])
            )
        end},
        {"a colon in the user part is not taken as a scheme", fun() ->
            ?assertMatch({error, {invalid_proxy, _}}, NoLeak("user:pa://ss@h", ["user", "pa"]))
        end}
    ].

non_latin1_test_() ->
    Url = "http://u:s\x{5BC6}cret@h",
    [
        {"a code point above 255 is an error without leaking", fun() ->
            Error = target(https(Url)),
            ?assertMatch({error, {invalid_proxy, _}}, Error),
            ?assertEqual(
                nomatch, string:find(lists:flatten(io_lib:format("~tp", [Error])), "cret")
            )
        end},
        {"redact handles a code point above 255", fun() ->
            Redacted = aws_lib_proxy:redact(Url),
            ?assert(is_list(Redacted)),
            ?assertEqual(nomatch, string:find(Redacted, "cret"))
        end}
    ].

scheme_test_() ->
    Settings = #{https_proxy => "http://secure:1", http_proxy => "http://plain:2"},
    [
        {"https targets use https_proxy",
            ?_assertEqual(
                {proxy, #{host => "secure", port => 1}},
                aws_lib_proxy:for_target(https, "h", 443, Settings)
            )},
        {"http targets use http_proxy",
            ?_assertEqual(
                {proxy, #{host => "plain", port => 2}},
                aws_lib_proxy:for_target(http, "h", 80, Settings)
            )},
        {"http target with only https_proxy is direct",
            ?_assertEqual(
                direct,
                aws_lib_proxy:for_target(http, "h", 80, #{https_proxy => "http://secure:1"})
            )},
        {"url_for/2 returns the url for the scheme",
            ?_assertEqual(
                "http://plain:2", aws_lib_proxy:url_for(http, Settings)
            )}
    ].

redact_test_() ->
    [
        {"strips user info that holds a scheme separator",
            ?_assertEqual(
                "h:1", aws_lib_proxy:redact("user:pa://ss@h:1")
            )},
        {"strips user info",
            ?_assertEqual(
                "http://proxy:3128", aws_lib_proxy:redact("http://user:secret@proxy:3128")
            )},
        {"strips user info without a scheme",
            ?_assertEqual(
                "proxy:3128", aws_lib_proxy:redact("user:secret@proxy:3128")
            )},
        {"keeps a url without user info",
            ?_assertEqual(
                "http://proxy:3128", aws_lib_proxy:redact("http://proxy:3128")
            )},
        {"strips a password holding slash and at",
            ?_assertEqual(
                "http://proxy:3128", aws_lib_proxy:redact("http://u:p/a@ss@proxy:3128")
            )}
    ].

bypass(NoProxy, Host) -> bypass(NoProxy, Host, 443).

bypass(NoProxy, Host, Port) ->
    Settings = #{https_proxy => "http://proxy:3128", no_proxy => NoProxy},
    aws_lib_proxy:for_target(https, Host, Port, Settings) =:= direct.

no_proxy_test_() ->
    [
        {"star bypasses everything", ?_assert(bypass("*", "sts.amazonaws.com"))},
        {"star among spaces", ?_assert(bypass(" * ", "sts.amazonaws.com"))},
        {"exact host", ?_assert(bypass("sts.amazonaws.com", "sts.amazonaws.com"))},
        {"domain matches subdomain", ?_assert(bypass("amazonaws.com", "sts.amazonaws.com"))},
        {"leading dot matches subdomain", ?_assert(bypass(".amazonaws.com", "sts.amazonaws.com"))},
        {"leading dot matches the domain itself",
            ?_assert(bypass(".amazonaws.com", "amazonaws.com"))},
        {"no match across a label boundary", ?_assertNot(bypass("example.com", "badexample.com"))},
        {"case does not matter", ?_assert(bypass("AmazonAWS.com", "STS.amazonaws.com"))},
        {"trailing dot on host", ?_assert(bypass("amazonaws.com", "sts.amazonaws.com."))},
        {"trailing dot on entry", ?_assert(bypass("amazonaws.com.", "sts.amazonaws.com"))},
        {"list with spaces and empty entries",
            ?_assert(bypass(" foo.com, ,amazonaws.com ,", "sts.amazonaws.com"))},
        {"unrelated list does not match",
            ?_assertNot(bypass("foo.com,bar.org", "sts.amazonaws.com"))},
        {"empty list does not match", ?_assertNot(bypass("", "sts.amazonaws.com"))},
        {"IPv4 literal", ?_assert(bypass("10.0.0.1", "10.0.0.1"))},
        {"other IPv4 literal", ?_assertNot(bypass("10.0.0.1", "10.0.0.2"))},
        {"name entry never suffix-matches an IP", ?_assertNot(bypass("0.0.1", "10.0.0.1"))},
        {"bare IPv6 literal", ?_assert(bypass("::1", "::1"))},
        {"bracketed IPv6 entry", ?_assert(bypass("[::1]", "::1"))},
        {"bracketed IPv6 target", ?_assert(bypass("::1", "[::1]"))},
        {"IPv4 CIDR match", ?_assert(bypass("10.0.0.0/8", "10.20.30.40"))},
        {"IPv4 CIDR miss", ?_assertNot(bypass("10.0.0.0/8", "11.0.0.1"))},
        {"IPv4 CIDR /32", ?_assert(bypass("10.0.0.1/32", "10.0.0.1"))},
        {"IPv4 CIDR /0", ?_assert(bypass("0.0.0.0/0", "192.168.1.1"))},
        {"IPv6 CIDR match", ?_assert(bypass("fd00::/8", "fd12::1"))},
        {"IPv6 CIDR miss", ?_assertNot(bypass("fd00::/8", "fe80::1"))},
        {"CIDR never matches a name", ?_assertNot(bypass("10.0.0.0/8", "sts.amazonaws.com"))},
        {"CIDR family mismatch", ?_assertNot(bypass("10.0.0.0/8", "::1"))},
        {"host:port with the same port", ?_assert(bypass("localhost:4566", "localhost", 4566))},
        {"host:port with another port", ?_assertNot(bypass("localhost:4566", "localhost", 443))},
        {"[v6]:port with the same port", ?_assert(bypass("[::1]:4566", "::1", 4566))},
        {"[v6]:port with another port", ?_assertNot(bypass("[::1]:4566", "::1", 443))},
        {"bad port entry is skipped", ?_assertNot(bypass("localhost:abc", "localhost"))},
        {"bad CIDR entry is skipped", ?_assertNot(bypass("10.0.0.0/99", "10.0.0.1"))},
        {"bad entry does not stop later ones",
            ?_assert(bypass("localhost:abc,amazonaws.com", "sts.amazonaws.com"))},
        {"lone dot is skipped", ?_assertNot(bypass(".", "sts.amazonaws.com"))},
        {"a match skips a bad proxy URL",
            ?_assertEqual(
                direct,
                aws_lib_proxy:for_target(https, "h", 443, #{
                    https_proxy => "https://bad", no_proxy => "h"
                })
            )}
    ].
