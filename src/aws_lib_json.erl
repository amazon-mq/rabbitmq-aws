%% Copyright Amazon.com, Inc. or its affiliates. All Rights Reserved.
%% SPDX-License-Identifier: Apache-2.0
%% vim:ft=erlang:
%% -*- mode: erlang; -*-

%% ====================================================================
%% @author Gavin M. Roy <gavinmroy@gmail.com>
%% @copyright 2016, Gavin M. Roy
%% @doc Wrap a JSON parser to provide easy abstractions across
%%      implementations and ensure a consistent return interface.
%% @end
%% ====================================================================
-module(aws_lib_json).

-export([decode/1]).

-spec decode(Value :: string() | binary()) -> list().
%% @doc Decode a JSON string returning a proplist
%% @end
decode(Value) when is_list(Value) ->
    decode(list_to_binary(Value));
decode(<<>>) ->
    [];
decode(Value) when is_binary(Value) ->
    object_to_proplist(rabbit_json:decode(Value)).

%% Each array element is converted on its own, so an array of objects becomes a
%% list of proplists.
object_to_proplist(Object) ->
    [{binary_to_list(K), convert_value(V)} || {K, V} <- maps:to_list(Object)].

convert_value(V) when is_map(V) ->
    object_to_proplist(V);
convert_value(V) when is_list(V) ->
    [convert_element(E) || E <- V];
convert_value(V) when is_binary(V) ->
    binary_to_list(V);
convert_value(V) ->
    V.

convert_element(E) when is_map(E), map_size(E) =:= 0 ->
    {};
convert_element(E) ->
    convert_value(E).
