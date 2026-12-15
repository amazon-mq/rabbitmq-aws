%% Copyright Amazon.com, Inc. or its affiliates. All Rights Reserved.
%% SPDX-License-Identifier: Apache-2.0

-module(aws_schema_tests).

-include_lib("eunit/include/eunit.hrl").

auth_validation_bounds_test_() ->
    [
        {Key ++ " = " ++ Value, fun() -> ?assertEqual(Expected, outcome(map(Key, Value))) end}
     || {Key, Value, Expected} <- [
            {"max_body_size", "1", ok},
            {"max_body_size", "1048576", ok},
            {"max_body_size", "0", error},
            {"max_body_size", "1048577", error},
            {"max_concurrent", "1", ok},
            {"max_concurrent", "100", ok},
            {"max_concurrent", "0", error},
            {"max_concurrent", "101", error},
            {"connection_timeout_ms", "1", ok},
            {"connection_timeout_ms", "60000", ok},
            {"connection_timeout_ms", "0", error},
            {"connection_timeout_ms", "60001", error}
        ]
    ].

outcome([{aws, [_]}]) -> ok;
outcome({error, transform_datatypes, _}) -> error.

map(Key, Value) ->
    Schema = cuttlefish_schema:files([schema_file()]),
    cuttlefish_generator:map(Schema, [{["aws", "auth_validation", Key], Value}]).

schema_file() ->
    filename:join([filename:dirname(code:which(?MODULE)), "..", "priv", "schema", "aws.schema"]).
