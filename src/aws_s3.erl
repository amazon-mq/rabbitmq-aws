%% Copyright Amazon.com, Inc. or its affiliates. All Rights Reserved.
%% SPDX-License-Identifier: Apache-2.0
%% vim:ft=erlang:
%% -*- mode: erlang; -*-

-module(aws_s3).

-export([fetch_object/2]).

-ifdef(TEST).
-export([object_path/1]).
-endif.

-spec fetch_object(string(), aws_lib:aws_state()) ->
    {ok, binary(), aws_lib:aws_state()} | {error, term(), aws_lib:aws_state()}.
fetch_object(Resource, State) ->
    case aws_lib:api_get_request("s3", object_path(Resource), State) of
        {ok, _Body, _State1} = Response ->
            Response;
        {error, _Reason, _State1} = Error ->
            Error
    end.

-spec object_path(string()) -> string().
object_path(Resource) ->
    [Bucket | Rest] = string:split(Resource, "/"),
    Segments = string:split(lists:append(Rest), "/", all),
    "/" ++ Bucket ++ "/" ++
        lists:append(lists:join("/", [aws_lib_sign:uri_encode(S) || S <- Segments])).
