%% Copyright Amazon.com, Inc. or its affiliates. All Rights Reserved.
%% SPDX-License-Identifier: Apache-2.0
%% vim:ft=erlang:
%% -*- mode: erlang; -*-

%% Supervises the node-health worker. When it exceeds its intensity it stops,
%% and `aws_node_health_restarter` starts it again after a delay.
-module(aws_node_health_sup).

-behaviour(supervisor).

-export([start_link/0, init/1]).

start_link() ->
    supervisor:start_link({local, ?MODULE}, ?MODULE, []).

init([]) ->
    %% At most 5 worker restarts in 10 seconds. Past that this supervisor stops,
    %% and `aws_node_health_restarter` starts it again after a delay.
    SupFlags = #{
        strategy => one_for_one,
        intensity => 5,
        period => 10
    },
    ChildSpecs = [worker_spec()],
    {ok, {SupFlags, ChildSpecs}}.

%% The worker reads its own settings from aws_node_health_config, so no config
%% is threaded through here.
worker_spec() ->
    #{
        id => aws_node_health_worker,
        start => {aws_node_health_worker, start_link, []},
        restart => permanent,
        shutdown => 5_000,
        type => worker,
        modules => [aws_node_health_worker]
    }.
