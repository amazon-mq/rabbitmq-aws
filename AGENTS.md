# Instructions for AI Agents

This repository is `amazon-mq/rabbitmq-aws`, a RabbitMQ plugin. It's usually checked out as `deps/aws` inside a `rabbitmq-server` tree, but it's an independent repository with its own conventions. Don't apply the parent repository's `AGENTS.md` or `CLAUDE.md` here. Follow this file, `AGENTS-aws_lib.md` for the `aws_lib*` modules, `CONTRIBUTING.md`, and the style of the code and docs you're editing.

## Before you start

- `README.md`: what the plugin does and how it's configured
- `CODEBASE_SUMMARY.md`: the modules and how they fit together
- `AGENTS-aws_lib.md` and `README-aws_lib.md`: the `aws_lib` AWS client, which depends on the rest of the plugin only through `include/aws.hrl`, `aws_log` and the `aws_prefer_imdsv2` key in the `aws` application environment
- `AUTH_VALIDATION.md`: the auth configuration validation endpoint
- `NODE_HEALTH.md` and `NODE_HEALTH_TESTING.md`: node health detection

## Building and testing

Run these from this directory, inside a `rabbitmq-server` checkout:

```bash
make                                 # compile
make eunit                           # all EUnit tests
make EUNIT_MODS=aws_lib_tests eunit  # one EUnit module
make ct-aws_auth_validate_http       # one Common Test suite
make dialyze
make xref
make check-dep-versions              # print aten, gun and jose versions, fail on another aten
```

All Erlang code must pass `erlfmt -c`. Run `erlfmt -w` on every `.erl` and `.hrl` file you edit.

CI builds and tests against RabbitMQ `v3.13.7`, `v4.2.x`, `v4.3.x`, `v4.4.x` and `main`. The `v3.13.7` leg runs on Erlang/OTP 26, so don't rely on an OTP 27 or later API, or on an option that only recent OTP patch releases accept, without checking it there.

## Dependency pins

The `Makefile` pins `aten`, `gun` and `meck`, but a pin doesn't always decide the version. erlang.mk fetches a dependency once, and the first `make` that needs it decides the version. `rabbitmq-components.mk` also reassigns any `dep_*` it declares, as `v4.2.x` and later do for `gun`. CI builds `rabbitmq-server` from the top level first, so the broker's own declarations decide the runtime dependencies: `make check-dep-versions` printed `gun` `1.3.3` on `v3.13.7`, from `rabbitmq_peer_discovery_etcd`, and `2.9.0` on `main`. Test dependencies such as `meck` are only fetched by the plugin's `make tests`, so its `dep_meck` pin is the one `v3.13.7` uses.

- Check a dependency's API on every series CI covers, not only the pinned version. CI runs `make xref` on each, which catches a call to a removed or renamed function
- Node health depends on the meaning of `aten`'s failure probabilities, not just its API. The thresholds were tuned against the releases in `ATEN_TUNED_VSNS`, and `make check-dep-versions` fails when another `aten` release is built or pinned. Before adding a release to that list, check node health detection again with the in-vivo validation in `NODE_HEALTH_TESTING.md`. The automated tests replay output captured on a live cluster, so they don't show how a new release behaves
- `make check-dep-versions` reports the `aten` in `deps/aten`, and erlang.mk never fetches an existing dependency again. It matches CI only when `deps/aten` was fetched by a top-level `rabbitmq-server` build

## Code conventions

- Every `.erl` and `.hrl` file under `src/`, `include/` and `test/`, and every `.xrl` file under `src/`, starts with the Amazon copyright header, and CI checks it. `test/config_schema_SUITE.erl` is the only exception, because it comes from RabbitMQ under the MPL 2.0
- Log through the `?AWS_LOG_*` macros in `include/aws.hrl`, which set the `[rabbitmq, aws]` logger domain. Use `~ts` for strings and `~tp` for terms
- Never log a credential, a resolved ARN value, a secret or a raw request body
- Keep binaries, byte lists and code point lists apart. `binary_to_list/1` gives UTF-8 bytes, while `os:getenv/1` and `unicode:characters_to_list/1` give code points. Pass the `unicode` option to `re` when the subject can hold non-ASCII text
- Read a feature's application environment in that feature's `*_config` module, as `aws_node_health_config` and `aws_auth_validate_config` do
- Each confirmed bug gets a test that fails without the fix

## Writing documentation

- One line per paragraph, no hard wrapping
- `-` for bullets, and no full stop at the end of a list item
- Wrap module, function, file and key names in backticks, and give functions their arity: `aws_lib:new/1`
- Plain, short sentences

## Git and pull requests

- Branch from `main` and open pull requests against `main`
- Pull requests are merged with a merge commit
- A change users will notice adds its note to `docs/release-notes/<version>.md` in the same commit and carries the `release-notes` label. See `RELEASE.md`
