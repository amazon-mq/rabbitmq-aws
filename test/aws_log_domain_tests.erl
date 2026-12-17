%% Copyright Amazon.com, Inc. or its affiliates. All Rights Reserved.
%% SPDX-License-Identifier: Apache-2.0

-module(aws_log_domain_tests).

-include_lib("eunit/include/eunit.hrl").

-include("aws.hrl").

-export([log/2]).

log_domain_test_() ->
    [
        {"AWS_LOG macros", fun() ->
            ?assertEqual([[rabbitmq, aws]], capture_domains(fun() -> ?AWS_LOG_INFO("x") end))
        end},
        {"aws_lib", fun() ->
            ?assertEqual(
                [[rabbitmq, aws]],
                capture_domains(fun() -> aws_lib:expired_imdsv2_token(undefined) end)
            )
        end},
        {"aws_app", fun() ->
            ?assertEqual(
                [[rabbitmq, aws]],
                capture_domains(fun() -> aws_app:boot_step(unknown) end)
            )
        end}
    ].

capture_domains(Fun) ->
    #{level := Level} = logger:get_primary_config(),
    ok = logger:set_primary_config(level, debug),
    ok = logger:add_handler(?MODULE, ?MODULE, #{config => #{pid => self()}}),
    try
        Fun(),
        collect([])
    after
        logger:remove_handler(?MODULE),
        logger:set_primary_config(level, Level)
    end.

collect(Acc) ->
    receive
        {domain, Domain} -> collect([Domain | Acc])
    after 0 -> lists:reverse(Acc)
    end.

log(#{meta := Meta}, #{config := #{pid := Pid}}) ->
    Pid ! {domain, maps:get(domain, Meta, undefined)}.
