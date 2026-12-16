%% Copyright Amazon.com, Inc. or its affiliates. All Rights Reserved.
%% SPDX-License-Identifier: Apache-2.0
%% vim:ft=erlang:
%% -*- mode: erlang; -*-

-module(aws_lib_json_tests).

-include_lib("eunit/include/eunit.hrl").

parse_test_() ->
    [
        {"string decoding", fun() ->
            Value =
                "{\"requestId\":\"bda7fbdb-eddb-41fa-8626-7ba87923d690\",\"number\":128,\"enabled\":true,\"tagSet\":[{\"resourceId\":\"i-13a4abea\",\"resourceType\":\"instance\",\"key\":\"Environment\",\"value\":\"prod-us-east-1\"},{\"resourceId\":\"i-13a4abea\",\"resourceType\":\"instance\",\"key\":\"aws:cloudformation:logical-id\",\"value\":\"AutoScalingGroup\"},{\"resourceId\":\"i-13a4abea\",\"resourceType\":\"instance\",\"key\":\"aws:cloudformation:stack-name\",\"value\":\"prod-us-east-1-ecs-1\"}]}",
            Expectation = [
                {"requestId", "bda7fbdb-eddb-41fa-8626-7ba87923d690"},
                {"number", 128},
                {"enabled", true},
                {"tagSet", [
                    [
                        {"key", "Environment"},
                        {"resourceId", "i-13a4abea"},
                        {"resourceType", "instance"},
                        {"value", "prod-us-east-1"}
                    ],
                    [
                        {"key", "aws:cloudformation:logical-id"},
                        {"resourceId", "i-13a4abea"},
                        {"resourceType", "instance"},
                        {"value", "AutoScalingGroup"}
                    ],
                    [
                        {"key", "aws:cloudformation:stack-name"},
                        {"resourceId", "i-13a4abea"},
                        {"resourceType", "instance"},
                        {"value", "prod-us-east-1-ecs-1"}
                    ]
                ]}
            ],
            Proplist = aws_lib_json:decode(Value),
            ?assertEqual(
                proplists:get_value("requestId", Expectation),
                proplists:get_value("requestId", Proplist)
            ),
            ?assertEqual(
                proplists:get_value("number", Expectation), proplists:get_value("number", Proplist)
            ),
            ?assertEqual(
                proplists:get_value("enabled", Expectation),
                proplists:get_value("enabled", Proplist)
            ),
            ?assertEqual(
                proplists:get_value("tagSet", Expectation),
                [lists:sort(Tag) || Tag <- proplists:get_value("tagSet", Proplist)]
            )
        end},
        {"binary decoding", fun() ->
            Value =
                <<"{\"requestId\":\"bda7fbdb-eddb-41fa-8626-7ba87923d690\",\"number\":128,\"enabled\":true,\"tagSet\":[{\"resourceId\":\"i-13a4abea\",\"resourceType\":\"instance\",\"key\":\"Environment\",\"value\":\"prod-us-east-1\"},{\"resourceId\":\"i-13a4abea\",\"resourceType\":\"instance\",\"key\":\"aws:cloudformation:logical-id\",\"value\":\"AutoScalingGroup\"},{\"resourceId\":\"i-13a4abea\",\"resourceType\":\"instance\",\"key\":\"aws:cloudformation:stack-name\",\"value\":\"prod-us-east-1-ecs-1\"}]}">>,
            Expectation = [
                {"requestId", "bda7fbdb-eddb-41fa-8626-7ba87923d690"},
                {"number", 128},
                {"enabled", true},
                {"tagSet", [
                    [
                        {"key", "Environment"},
                        {"resourceId", "i-13a4abea"},
                        {"resourceType", "instance"},
                        {"value", "prod-us-east-1"}
                    ],
                    [
                        {"key", "aws:cloudformation:logical-id"},
                        {"resourceId", "i-13a4abea"},
                        {"resourceType", "instance"},
                        {"value", "AutoScalingGroup"}
                    ],
                    [
                        {"key", "aws:cloudformation:stack-name"},
                        {"resourceId", "i-13a4abea"},
                        {"resourceType", "instance"},
                        {"value", "prod-us-east-1-ecs-1"}
                    ]
                ]}
            ],
            Proplist = aws_lib_json:decode(Value),
            ?assertEqual(
                proplists:get_value("requestId", Expectation),
                proplists:get_value("requestId", Proplist)
            ),
            ?assertEqual(
                proplists:get_value("number", Expectation), proplists:get_value("number", Proplist)
            ),
            ?assertEqual(
                proplists:get_value("enabled", Expectation),
                proplists:get_value("enabled", Proplist)
            ),
            ?assertEqual(
                proplists:get_value("tagSet", Expectation),
                [lists:sort(Tag) || Tag <- proplists:get_value("tagSet", Proplist)]
            )
        end},
        {"list values", fun() ->
            Value = "{\"misc\": [\"foo\", true, 123]\}",
            Expectation = [{"misc", ["foo", true, 123]}],
            ?assertEqual(Expectation, aws_lib_json:decode(Value))
        end},
        {"array of objects keeps each object", fun() ->
            Value = "{\"Tags\":[{\"Key\":\"a\",\"Value\":\"1\"},{\"Key\":\"b\",\"Value\":\"2\"}]}",
            Expectation = [
                {"Tags", [[{"Key", "a"}, {"Value", "1"}], [{"Key", "b"}, {"Value", "2"}]]}
            ],
            ?assertEqual(Expectation, aws_lib_json:decode(Value))
        end},
        {"array elements keep their order", fun() ->
            ?assertEqual(
                [{"L", ["x", {}, "y"]}],
                aws_lib_json:decode("{\"L\":[\"x\",{},\"y\"]}")
            ),
            ?assertEqual(
                [{"L", [[1, 2], [3]]}],
                aws_lib_json:decode("{\"L\":[[1,2],[3]]}")
            )
        end},
        {"empty objects", fun() ->
            Value = "{\"tags\": [{}]}",
            Expectation = [{"tags", [{}]}],
            ?assertEqual(Expectation, aws_lib_json:decode(Value))
        end}
    ].
