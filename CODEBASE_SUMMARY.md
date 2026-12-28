# RabbitMQ AWS Plugin - Codebase Summary

## Overview

The `rabbitmq-aws` plugin enables RabbitMQ to fetch sensitive configuration data (certificates, secrets, passwords) from AWS services at startup instead of storing them on disk. It resolves AWS ARNs specified in RabbitMQ configuration and injects the retrieved values directly into the application environment.

**License:** Apache-2.0
**Compatibility:** RabbitMQ 3.13.7, and 4.2.0 or later

## Core Architecture

### Application Structure

```
aws_app (OTP Application)
  └── aws_sup (Supervisor; children are per-feature and toggle-gated)
        ├── aws_auth_validate_semaphore   (when aws.auth_validation.enabled)
        └── aws_node_health_sup_sup       (when aws.node_health.enabled)
              ├── aws_node_health_restarter
              └── aws_node_health_sup       (temporary, started by the restarter)
                    └── aws_node_health_worker
  └── aws_arn_config (Boot Step Handler)
```

The plugin uses RabbitMQ's boot step mechanism to execute before networking starts, ensuring all ARN-based configuration is resolved before RabbitMQ services initialize.

### Key Design Principles

1. **No Disk Storage**: Retrieved certificates and secrets are never written to disk
2. **Boot-Time Resolution**: All ARNs are resolved during RabbitMQ startup
3. **Credential Management**: Supports IAM role assumption for cross-account access
4. **In-Memory Transformation**: Converts PEM data to DER format in memory for Erlang/OTP SSL

## Module Breakdown

### Core Configuration Modules

#### `aws_arn_config.erl`
**Purpose:** Orchestrates the entire ARN resolution process

**Key Functions:**
- `process_arns/0` - Entry point called during boot step
- `maybe_assume_role/1` - Handles optional IAM role assumption
- `run_arn_handlers/2` - Iterates through configured ARNs and resolves them

**Flow:**
1. Check for `aws.arn_config` in application environment
2. Optionally assume IAM role if `assume_role_arn` is configured
3. Resolve each ARN using appropriate AWS service
4. Invoke handler modules to update application configuration
5. Close the reused connection and discard the `aws_lib` state, including any assumed-role credentials

#### `aws_arn_util.erl`
**Purpose:** ARN parsing and resolution routing

**Key Functions:**
- `parse_arn/1` - Parses ARN string into structured map
- `resolve_arn/2` - Routes to appropriate AWS service based on ARN

**Supported ARN Formats:**
- `arn:aws:s3:::bucket/key` - S3 objects
- `arn:aws:secretsmanager:region:account:secret:name` - Secrets Manager
- `arn:aws:acm-pca:region:account:certificate-authority/id` - ACM Private CA

#### `aws_arn_env.erl`
**Purpose:** Application environment manipulation

**Key Functions:**
- `replace/3` - Simple key-value replacement
- `replace/5` - Complex replacement with key transformation

**Transformations:**
- `cacertfile` → `cacerts` (list of DER-encoded certificates)
- `certfile` → `certs_keys` (map with `cert` key)
- `keyfile` → `certs_keys` (map with `key` key)

These transformations align with Erlang/OTP SSL option requirements.

### AWS Service Integration Modules

#### `aws_s3.erl`
Fetches objects from S3 buckets using the `rabbitmq_aws` library.

#### `aws_sms.erl` (Secrets Manager)
Retrieves secrets from AWS Secrets Manager, supporting both `SecretString` and `SecretBinary` formats.

#### `aws_acm_pca.erl`
Fetches CA certificates from ACM Private Certificate Authority.

#### `aws_iam.erl`
Handles IAM role assumption via STS `AssumeRole` API, parsing XML responses and setting temporary credentials.

#### `aws_sts.erl`
Adds custom headers to STS requests (useful for cross-account scenarios).

### Configuration Handler Modules

Each handler module implements the `run/3` or `run/4` function to process resolved ARN data for specific RabbitMQ components:

#### `aws_arn_config_rabbit.erl`
Handles core RabbitMQ `ssl_options` configuration.

#### `aws_arn_config_amqp_client.erl`
Handles `amqp_client` application `ssl_options` configuration.

#### `aws_arn_config_amqp10_client.erl`
Handles `amqp10_client` application `ssl_options` configuration.

#### `aws_arn_config_management.erl`
Handles `rabbitmq_management` plugin SSL and OAuth client secrets.

#### `aws_arn_config_ldap.erl`
Handles `rabbitmq_auth_backend_ldap` SSL options and bind passwords.

#### `aws_arn_config_http.erl`
Handles `rabbitmq_auth_backend_http` SSL options.

#### `aws_arn_config_oauth2.erl`
Handles `rabbitmq_auth_backend_oauth2` HTTPS CA certificates, including per-provider configuration.

### Utility Modules

#### `aws_pem_util.erl`
**Purpose:** PEM to DER conversion

**Key Functions:**
- `decode_data/1` - Decodes PEM certificates to DER format
- `decode_key_data/1` - Decodes PEM private keys to DER format

**Supported Key Types:**
- RSAPrivateKey
- DSAPrivateKey
- ECPrivateKey
- PrivateKeyInfo

**Limitation:** Encrypted PEM files are not supported.

#### `aws_app_env.erl`
Low-level application environment manipulation (update/delete operations).

### Auth Validation Modules

The `aws_auth_validate_*` modules implement the auth configuration validation endpoint. See [AUTH_VALIDATION.md](AUTH_VALIDATION.md).

### AWS Client Modules

The `aws_lib*` modules are the AWS API client: SigV4 signing, credential discovery and the request lifecycle. See [AGENTS-aws_lib.md](AGENTS-aws_lib.md) and [README-aws_lib.md](README-aws_lib.md).

### Node Health Modules

Attribute a partially-degraded cluster node from the node failure detector's per-peer reachability estimates. Off by default; see [NODE_HEALTH.md](NODE_HEALTH.md) for the feature reference.

#### `aws_node_health.erl`
**Purpose:** Pure scorer. Given a window of observer-by-peer probability snapshots, returns a verdict (`clean` | `{suspect, Node}` | `cluster_wide`) plus per-node `inbound`/`confidence`/`suspected` scores, and the `path` that fired. Each inbound sample is the highest probability that a majority of the other nodes in that snapshot, and at least two, all report for the node. A node with no samples and no row in the newest snapshot is left out of every row, and only the nodes in the newest snapshot are candidates. The paths are evaluated P2, then P3, then the cluster-wide guard, then P1. P2 is the sustained-extreme path for continuous faults that pin the probability high, and is tried on each node tied for the highest median and each node that reaches the extreme fraction. A snapshot in which no other node lists a node counts against its extreme fraction. It doesn't fire while another node in the newest snapshot has no samples, unless the candidate's own row is missing, empty or lacks that node, in which case P2 scores it from the other views. P3 is the bidirectional path for a masked fault under cluster-wide congestion: the candidate, picked by own outbound among the nodes tied for the highest inbound, must see every peer degraded and dominate the other nodes' own outbound by a margin, and P3 waits for a usable own gossip row from every other node. P2 and P3 don't name a node when a direction of a link among the other nodes has stalled more than `stall_max` times and no less than a direction of the node's own links, from the stall counts the worker passes in as `stalls`. A direction without counts has not stalled. P1 is the flap-rate path for intermittent faults: the candidate is the node with the most extreme-crossing flaps, leaving out samples that rest on a row that sees every peer as extreme, it needs `flap_min` flaps or one flap and `onset_sustain` newest snapshots at the extreme, and the others must be pristine over the candidate's crossings, with at most `pristine_extreme_max` extreme samples there, and have fewer than `flap_min` flaps over the window, leaving out a node's extreme samples just before it left every row. Attribution runs only with three or more nodes in the newest snapshot; below that, it returns `clean`. It has no side effects. It's tested with synthetic windows, captured fixtures replayed through the worker, and property-based invariants (`prop_aws_node_health_SUITE`: never crashes, verdict and scores never contradict, a symmetric matrix is never attributed, below three nodes is clean).

#### `aws_node_health_worker.erl`
**Purpose:** `gen_server` that each tick samples the local per-peer probabilities (`aten_sink:get_failure_probabilities/0`), gossips its row to the other cluster members, evicts stale rows from both the per-tick snapshot and its persistent state (so node names that never return, e.g. after an ASG instance replacement, do not accumulate), maintains the rolling window, and recomputes the verdict via `aws_node_health`. Applies hysteresis (debounce) so the published `suspected` flag flips only after a suspect has held for `confirm_ticks` consecutive cycles and clears after `clear_ticks` cycles. A published suspect is dropped earlier after `confirm_ticks` raw `cluster_wide` cycles since it was last the raw suspect for `confirm_ticks` consecutive cycles, when another node is confirmed, or when it leaves the window. The `cluster_wide` verdict is debounced independently with the same thresholds (a confirmed single-node suspect takes precedence), holding the debounced result for the collector to read at scrape time. The cycle path is defensive against the degraded-cluster conditions it observes: the sampling call is bounded in a monitored short-lived process, and a failed sample is neither recorded nor gossiped, so the last good row ages out through `stale_ticks`. The peer-list read is wrapped so a metadata-store exception cannot crash the cycle, and a failed read, including a member list without this node, falls back to the last member list. A gossip send to a peer whose distribution buffer is full is moved to a separate process so it cannot suspend the worker. It also gossips, before the sample on every tick and with its `interval_ms`, a separate `peer_stalls` cast that older workers drop. From their arrivals it counts, per peer, the casts that arrive more than the sender's `interval_ms` + 1 s after the previous one, or are overdue by that much, weighted by how long they waited, over a window derived from `net_ticktime`. The counts it receives are kept for that window, and a peer that sends nothing for that window or goes down is forgotten. Gossiped rows whose keys are not node names or whose values are not probabilities in [0,1] are rejected, and only cluster members' rows, and their views of members, enter the window. Older snapshots keep their rows until they leave the window. Sampler, peer list, and local node are injectable for testing.

#### `aws_node_health_sup_sup.erl` and `aws_node_health_restarter.erl`
**Purpose:** `aws_node_health_sup_sup` holds `aws_node_health_restarter` and, as a temporary child, `aws_node_health_sup`. When `aws_node_health_sup` exceeds its intensity it stops without using the restart intensity of `aws_sup`, and the restarter starts it again after a delay. The delay starts at 1 s, doubles up to 5 min, and goes back to 1 s once node health has stayed up for 5 min.

#### `aws_node_health_sup.erl`
**Purpose:** Supervises the node-health worker (`one_for_one`, intensity 5 / period 10).

#### `aws_node_health_metrics.erl`
**Purpose:** `prometheus_collector` that reads the worker at scrape time and emits the `rabbitmq_aws_node_health_peer_down_probability`, `rabbitmq_aws_node_health_peer_down_suspected`, and `rabbitmq_aws_node_health_peer_down_confidence` per-peer gauges plus the unlabelled cluster-level `rabbitmq_aws_node_health_cluster_congested` gauge (1 when the debounced verdict is `cluster_wide`). Crash-safe: a missing or busy worker yields no metrics rather than failing the scrape.

#### `aws_node_health_config.erl`
**Purpose:** Single home for the feature's application-environment reads (the enable toggle and the numeric knobs), their defaults and bounds, and the assembled worker settings.

## Configuration Schema

The plugin uses Cuttlefish schema (`priv/schema/aws.schema`) to translate `rabbitmq.conf` settings into Erlang application environment.

### Supported Configuration Keys

**Core Settings:**
- `aws.arns.prefer_imdsv2` - Prefer EC2 IMDSv2 for metadata (default: true)
- `aws.arns.assume_role_arn` - IAM role to assume before fetching resources

**RabbitMQ Core SSL:**
- `aws.arns.ssl_options.cacertfile`
- `aws.arns.ssl_options.certfile`
- `aws.arns.ssl_options.keyfile`

**AMQP Client SSL:**
- `aws.arns.amqp_client.ssl_options.cacertfile`
- `aws.arns.amqp_client.ssl_options.certfile`
- `aws.arns.amqp_client.ssl_options.keyfile`

**AMQP 1.0 Client SSL:**
- `aws.arns.amqp10_client.ssl_options.cacertfile`
- `aws.arns.amqp10_client.ssl_options.certfile`
- `aws.arns.amqp10_client.ssl_options.keyfile`

**Management Plugin:**
- `aws.arns.management.ssl.cacertfile`
- `aws.arns.management.ssl.certfile`
- `aws.arns.management.ssl.keyfile`
- `aws.arns.management.oauth_client_secret`

**Auth Backend HTTP:**
- `aws.arns.auth_http.ssl_options.{cacertfile,certfile,keyfile}`

**Auth Backend LDAP:**
- `aws.arns.auth_ldap.ssl_options.{cacertfile,certfile,keyfile}`
- `aws.arns.auth_ldap.dn_lookup_bind.password`
- `aws.arns.auth_ldap.other_bind.password`

**Auth Backend OAuth2:**
- `aws.arns.auth_oauth2.https.cacertfile`
- `aws.arns.auth_oauth2.oauth_providers.$name.https.cacertfile`

**STS Custom Headers:**
- `aws.sts.custom_headers.$header` - Custom headers for STS calls

**Node Health Detection:**
- `aws.node_health.enabled` - Main toggle (default: false)
- `aws.node_health.interval_ms` - Sampling/recompute period (default: 1000)
- `aws.node_health.window` - Rolling decision window size (default: 30)
- `aws.node_health.stale_ticks` - Evict a row, this node's own included, not refreshed within this many ticks (default: 5)
- `aws.node_health.confirm_ticks` - Hysteresis: consecutive cycles a node must be the raw suspect before `suspected` is published, and the number of raw `cluster_wide` cycles that drop a published suspect (default: 3)
- `aws.node_health.clear_ticks` - Hysteresis: consecutive cycles without being the raw suspect before a published suspect clears, unless it is dropped earlier (default: 3)

### Schema Translation Logic

The schema performs complex translation to build a list of tuples:
```erlang
[{Module, Arn, SchemaKey, Args}, ...]
```

Each tuple represents:
- **Module**: Handler module to invoke
- **Arn**: ARN string to resolve (or `undefined` for special cases)
- **SchemaKey**: Configuration key for error reporting
- **Args**: Arguments to pass to handler's `run/N` function

## Data Flow

### Startup Sequence

```
1. RabbitMQ Boot
   ↓
2. aws_app:boot_step(aws_arn_config)
   ↓
3. aws_arn_config:process_arns()
   ↓
4. Load aws.arn_config from application environment
   ↓
5. [Optional] aws_iam:assume_role()
   ↓
6. For each ARN:
   a. aws_arn_util:resolve_arn()
   b. Route to AWS service module
   c. Fetch data from AWS
   d. Invoke handler module
   e. Update application environment
   ↓
7. [Optional] Reset AWS credentials
   ↓
8. RabbitMQ continues boot (networking enabled)
```

### ARN Resolution Flow

```
ARN String
   ↓
aws_arn_util:parse_arn()
   ↓
Service Detection (s3, secretsmanager, acm-pca)
   ↓
Service Module (aws_s3, aws_sms, aws_acm_pca)
   ↓
rabbitmq_aws:api_get_request() or api_post_request()
   ↓
Raw Data (PEM, JSON, etc.)
   ↓
Handler Module (aws_arn_config_*)
   ↓
aws_pem_util:decode_data() [if PEM]
   ↓
aws_arn_env:replace()
   ↓
application:set_env()
```

## Testing Strategy

### Unit Tests (EUnit)

**`aws_arn_config_tests.erl`:**
- ARN parsing validation
- S3 ARN format handling
- Nested path support
- Invalid ARN detection
- Environment replacement logic

**`aws_app_tests.erl`:**
- Application start/stop behavior
- Supervisor initialization (using meck)

### Integration Tests (Common Test)

**`config_schema_SUITE.erl`:**
- Cuttlefish schema validation
- Configuration snippet testing

### Test Infrastructure

- Uses `meck` for mocking
- Uses `rabbitmq_ct_helpers` for RabbitMQ-specific test utilities
- Includes test data in `test/config_schema_SUITE_data/`

## Dependencies

### Runtime Dependencies
- `rabbit_common` - RabbitMQ common libraries
- `rabbitmq_aws` - AWS API client library
- `rabbit` - RabbitMQ core
- `rabbitmq_management` - Management plugin (for HTTP API)
- `rabbitmq_prometheus` - Prometheus endpoint (exposes the node-health gauges)
- `aten` - Ra's accrual failure detector; the node-health worker reads its per-peer probabilities (keep the `dep_aten` pin in sync with `rabbitmq/ra`)

### Build Dependencies
- `meck` - Mocking framework
- `rabbitmq_ct_helpers` - Common Test helpers
- `rabbitmq_ct_client_helpers` - Client test utilities

### Standard Library Dependencies
- `crypto` - Cryptographic functions
- `inets` - HTTP client
- `ssl` - SSL/TLS support
- `xmerl` - XML parsing (for STS responses)
- `public_key` - PEM/DER encoding

## Build System

**Build Tool:** erlang.mk (RabbitMQ plugin framework)

**Key Targets:**
- `make` - Build plugin
- `make tests` - Run all tests
- `make dialyze` - Type checking

**Project Metadata:**
- Project name: `aws`
- Module: `aws_app`
- Registered process: `aws_sup`

## CI/CD

**GitHub Actions Workflows:**

1. **build-test.yaml** - Main CI pipeline
   - Tests against RabbitMQ versions: v3.13.7, v4.2.x, v4.3.x, v4.4.x, main
   - Matrix builds with different OTP/Elixir versions
   - Runs daily at 16:00 UTC
   - Restores cached RabbitMQ server builds

2. **build-rabbitmq-server.yaml** - Builds and caches RabbitMQ server for testing

3. **format-check.yaml** - Code formatting validation

## Security Considerations

1. **No Disk Persistence**: Secrets never touch the filesystem
2. **Memory-Only Processing**: PEM to DER conversion happens in memory
3. **Credential Cleanup**: Assumed-role credentials live only in an `aws_lib` state that is discarded when its work finishes: once at boot after ARN resolution, and per request in the auth validation endpoint when a request resolves an ARN
4. **No Encrypted PEM Support**: Encrypted private keys are not supported (design choice)
5. **IAM Role Assumption**: Supports cross-account access patterns
6. **IMDSv2 Preference**: Defaults to more secure EC2 metadata service version

## Error Handling

### Error Propagation
- Errors during ARN resolution prevent RabbitMQ startup
- Detailed error messages include ARN and configuration key
- Stacktraces logged for debugging

### Error Types
- `{invalid_arn_format, _}` - Malformed ARN string
- `{unsupported_service, Service}` - ARN service not implemented
- `{assume_role_failed, _}` - IAM role assumption failed
- `{invalid_pem_data, _}` - PEM decoding failed
- `{error_decoding_certs, _}` - Certificate parsing failed

### HTTP API Errors
- **400 Bad Request** - Invalid JSON or unexpected error
- **405 Method Not Allowed** - Wrong HTTP method
- **422 Unprocessable Entity** - Valid JSON but invalid ARN

## Logging

Uses Erlang's `logger` framework with custom macros defined in `aws.hrl`:

- `?AWS_LOG_DEBUG` - Debug-level logging
- `?AWS_LOG_INFO` - Informational messages
- `?AWS_LOG_WARNING` - Warning messages
- `?AWS_LOG_ERROR` - Error messages

All log messages include module name for traceability.

## Extension Points

### Adding New AWS Services

To support a new AWS service:

1. Create service module (e.g., `aws_newservice.erl`)
2. Implement `fetch_*/N` function
3. Add service detection in `aws_arn_util:resolve_arn/2`
4. Update documentation

### Adding New Configuration Keys

To support a new RabbitMQ configuration key:

1. Add mapping in `priv/schema/aws.schema`
2. Create or update handler module in `aws_arn_config_*.erl`
3. Add to translation function in schema
4. Add tests

## Known Limitations

1. **No Encrypted PEM Support**: Private keys must be unencrypted
2. **Startup-Only Resolution**: ARNs are resolved once at startup, not dynamically
3. **No Certificate Rotation**: Requires RabbitMQ restart to refresh certificates
4. **Single Region per ARN**: Each ARN specifies its own region
5. **No Caching**: Each startup fetches fresh data from AWS

## Future Considerations

Based on the codebase structure, potential enhancements could include:

1. **Dynamic Refresh**: Periodic re-resolution of ARNs without restart
2. **Certificate Rotation**: Automatic certificate renewal
3. **Caching Layer**: Local caching with TTL
4. **Additional Services**: Support for AWS Systems Manager Parameter Store
5. **Encrypted PEM**: Support for password-protected private keys
6. **Metrics**: Expose ARN resolution metrics via management API

## Development Workflow

### Local Development
1. Clone into RabbitMQ server deps directory
2. Run `make` to build
3. Run `make tests` to test
4. Use `make dialyze` for type checking

### Testing with RabbitMQ
The plugin integrates with RabbitMQ's test infrastructure and requires a full RabbitMQ server build for integration testing.

### Code Style
- Erlang/OTP conventions
- Vim modelines for consistent formatting
- Copyright headers on all files
- Type specifications where applicable

## Documentation

- **README.md** - User-facing documentation
- **CONTRIBUTING.md** - Contribution guidelines
- **RELEASE.md** - Release process
- **CHANGELOG.md** - Version history

## Summary

This plugin is a well-architected solution for integrating RabbitMQ with AWS infrastructure services. It follows Erlang/OTP design principles, uses RabbitMQ's extension mechanisms properly, and maintains security by avoiding disk storage of sensitive data. The codebase is modular, testable, and designed for extension while maintaining a focused scope on AWS ARN resolution at startup time.
