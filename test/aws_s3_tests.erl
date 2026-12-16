%% Copyright Amazon.com, Inc. or its affiliates. All Rights Reserved.
%% SPDX-License-Identifier: Apache-2.0
%% vim:ft=erlang:
%% -*- mode: erlang; -*-

-module(aws_s3_tests).

-include_lib("eunit/include/eunit.hrl").

object_path_test_() ->
    [
        ?_assertEqual("/bkt/certs/ca.pem", aws_s3:object_path("bkt/certs/ca.pem")),
        ?_assertEqual("/bkt/a%20b.pem", aws_s3:object_path("bkt/a b.pem")),
        ?_assertEqual("/bkt/a%2Bb%3Dc%2Cd.pem", aws_s3:object_path("bkt/a+b=c,d.pem")),
        ?_assertEqual("/bkt/100%25.pem", aws_s3:object_path("bkt/100%.pem")),
        ?_assertEqual("/bkt/%C3%A9/%CE%A9.pem", aws_s3:object_path("bkt/é/Ω.pem")),
        ?_assertEqual("/bkt/", aws_s3:object_path("bkt"))
    ].

%% The path is sent as the request target and signed as the canonical URI, so
%% it must parse as a URI and pass through canonicalization unchanged.
object_path_is_signable_test_() ->
    [
        fun() ->
            Path = aws_s3:object_path(Resource),
            ?assertMatch({ok, _}, aws_lib_uri:parse("https://s3.amazonaws.com" ++ Path)),
            ?assertEqual(Path, uri_string:recompose(#{path => Path}))
        end
     || Resource <- ["bkt/a b.pem", "bkt/é/Ω.pem", "bkt/a+b.pem"]
    ].

%% An ARN from the validation endpoint (a UTF-8 binary) and the same ARN from
%% rabbitmq.conf (a code point list) request the same object.
validation_and_config_arns_request_same_path_test_() ->
    {setup,
        fun() ->
            meck:new(aws_lib, [passthrough]),
            meck:expect(aws_lib, api_get_request, fun(_Service, Path, State) ->
                {ok, list_to_binary(Path), State}
            end)
        end,
        fun(_) -> meck:unload(aws_lib) end, fun() ->
            Arn = "arn:aws:s3:::bkt/é.pem",
            State = aws_lib:new(),
            ?assertEqual(
                {ok, <<"/bkt/%C3%A9.pem">>},
                aws_auth_validate_ssl:resolve_arn(unicode:characters_to_binary(Arn), State)
            ),
            ?assertMatch({ok, <<"/bkt/%C3%A9.pem">>, _}, aws_arn_util:resolve_arn(Arn, State))
        end}.
