%% Copyright Amazon.com, Inc. or its affiliates. All Rights Reserved.
%% SPDX-License-Identifier: Apache-2.0
%% vim:ft=erlang:
%% -*- mode: erlang; -*-

%% Single home for the auth validation feature's configuration: every
%% application:get_env read for the feature, with its default and bounds.
-module(aws_auth_validate_config).

-export([
    enabled/0,
    max_concurrent/0,
    max_body_size/0,
    required_user_tag/0,
    allow_private_networks/0,
    connection_timeout_ms/0,
    enabled_methods/0,
    allowed_fields_overrides/0
]).

-define(DEFAULT_MAX_CONCURRENT, 5).
-define(MAX_MAX_CONCURRENT, 100).
-define(DEFAULT_MAX_BODY_SIZE, 65_536).
-define(MAX_MAX_BODY_SIZE, 1_048_576).
-define(DEFAULT_REQUIRED_USER_TAG, administrator).
-define(DEFAULT_CONNECTION_TIMEOUT_MS, 5_000).
%% A cap on the per-request timeout stops an operator-set value from holding a
%% semaphore slot indefinitely.
-define(MAX_CONNECTION_TIMEOUT_MS, 60_000).

-spec enabled() -> boolean().
enabled() ->
    application:get_env(aws, auth_validation_enabled, false) =:= true.

-spec max_concurrent() -> pos_integer().
max_concurrent() ->
    aws_app_env:get_int_env(
        aws, auth_validation_max_concurrent, ?DEFAULT_MAX_CONCURRENT, ?MAX_MAX_CONCURRENT
    ).

-spec max_body_size() -> pos_integer().
max_body_size() ->
    case application:get_env(aws, auth_validation_max_body_size) of
        {ok, N} when is_integer(N), N > 0, N =< ?MAX_MAX_BODY_SIZE -> N;
        _ -> ?DEFAULT_MAX_BODY_SIZE
    end.

-spec required_user_tag() -> atom().
required_user_tag() ->
    case application:get_env(aws, auth_validation_required_user_tag) of
        {ok, Tag} when is_atom(Tag) -> Tag;
        _ -> ?DEFAULT_REQUIRED_USER_TAG
    end.

-spec allow_private_networks() -> boolean().
allow_private_networks() ->
    application:get_env(aws, auth_validation_allow_private_networks, false) =:= true.

-spec connection_timeout_ms() -> pos_integer().
connection_timeout_ms() ->
    case application:get_env(aws, auth_validation_connection_timeout_ms) of
        {ok, Ms} when is_integer(Ms), Ms > 0, Ms =< ?MAX_CONNECTION_TIMEOUT_MS -> Ms;
        _ -> ?DEFAULT_CONNECTION_TIMEOUT_MS
    end.

%% Per-method `{Method, Enabled}' settings from
%% aws.auth_validation.enabled_methods.$method.
-spec enabled_methods() -> [{binary(), term()}].
enabled_methods() ->
    list_env(auth_validation_enabled_methods).

%% Per-method `{Method, Fields}' settings from
%% aws.auth_validation.allowed_fields.$method.
-spec allowed_fields_overrides() -> [{binary(), term()}].
allowed_fields_overrides() ->
    list_env(auth_validation_allowed_fields).

list_env(Key) ->
    case application:get_env(aws, Key) of
        {ok, L} when is_list(L) -> L;
        _ -> []
    end.
