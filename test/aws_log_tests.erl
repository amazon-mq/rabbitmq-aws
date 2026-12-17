%% Copyright Amazon.com, Inc. or its affiliates. All Rights Reserved.
%% SPDX-License-Identifier: Apache-2.0

-module(aws_log_tests).

-include_lib("eunit/include/eunit.hrl").

-export([log/2]).

format_term_test_() ->
    [
        {"a small term is formatted in full", fun() ->
            ?assertEqual("{error,<<\"x\">>}", aws_log:format_term({error, <<"x">>}))
        end},
        {"a large term is truncated", fun() ->
            Formatted = aws_log:format_term(binary:copy(<<"a">>, 100000)),
            ?assert(length(Formatted) < 4096)
        end}
    ].

stack_without_args_test_() ->
    [
        {"argument lists become arities", fun() ->
            ?assertEqual(
                [{m, f, 2, [{line, 1}]}, {m, g, 0, []}],
                aws_log:stack_without_args([{m, f, [secret, 1], [{line, 1}]}, {m, g, 0, []}])
            )
        end}
    ].

reason_tag_test_() ->
    [
        {"atom", fun() -> ?assertEqual(badarg, aws_log:reason_tag(badarg)) end},
        {"tagged tuple", fun() ->
            ?assertEqual(badmatch, aws_log:reason_tag({badmatch, secret}))
        end},
        {"anything else", fun() -> ?assertEqual(other, aws_log:reason_tag(<<"secret">>)) end}
    ].

process_arns_crash_test_() ->
    {setup,
        fun() ->
            Env = application:get_env(aws, arn_config),
            ok = application:set_env(aws, arn_config, <<"SECRET-MARKER">>),
            Env
        end,
        fun
            ({ok, ArnConfig}) -> application:set_env(aws, arn_config, ArnConfig);
            (undefined) -> application:unset_env(aws, arn_config)
        end, [
            {"the logged crash does not include argument values", fun() ->
                Messages = capture_messages(fun aws_arn_config:process_arns/0),
                ?assertMatch([_ | _], Messages),
                ?assertEqual(nomatch, string:find(lists:append(Messages), "SECRET-MARKER"))
            end}
        ]}.

capture_messages(Fun) ->
    ok = logger:add_handler(?MODULE, ?MODULE, #{config => #{pid => self()}}),
    try
        Fun(),
        collect([])
    after
        logger:remove_handler(?MODULE)
    end.

collect(Acc) ->
    receive
        {message, Message} -> collect([Message | Acc])
    after 0 -> lists:reverse(Acc)
    end.

log(#{msg := {Format, Args}}, #{config := #{pid := Pid}}) when is_list(Format) ->
    Pid ! {message, lists:flatten(io_lib:format(Format, Args))};
log(_, _) ->
    ok.
