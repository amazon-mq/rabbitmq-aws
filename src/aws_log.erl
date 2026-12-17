%% Copyright Amazon.com, Inc. or its affiliates. All Rights Reserved.
%% SPDX-License-Identifier: Apache-2.0
%% vim:ft=erlang:
%% -*- mode: erlang; -*-

-module(aws_log).

-export([format_term/1, stack_without_args/1, reason_tag/1]).

-define(TERM_CHARS_LIMIT, 2048).

-spec format_term(term()) -> string().
%% @doc Format a term for a log message, truncated to a bounded length.
%% @end
format_term(Term) ->
    lists:flatten(io_lib:format("~tp", [Term], [{chars_limit, ?TERM_CHARS_LIMIT}])).

-spec stack_without_args(list()) -> list().
%% @doc Replace the argument list of each stacktrace frame with its arity.
%% @end
stack_without_args(Stack) ->
    [strip_frame(Frame) || Frame <- Stack].

strip_frame({M, F, Args, Location}) when is_list(Args) ->
    {M, F, length(Args), Location};
strip_frame(Frame) ->
    Frame.

-spec reason_tag(term()) -> atom().
%% @doc The leading atom of an exception reason, such as `badmatch' for
%% `{badmatch, Value}', or `other' when there is none.
%% @end
reason_tag(Reason) when is_atom(Reason) ->
    Reason;
reason_tag(Reason) when is_tuple(Reason), tuple_size(Reason) > 0, is_atom(element(1, Reason)) ->
    element(1, Reason);
reason_tag(_) ->
    other.
