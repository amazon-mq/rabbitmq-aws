# Node Health Detection

A cluster node whose networking is partially degraded - a host or uplink dropping a large fraction of packets in both directions - can be hard to spot. It stays "up" (it answers, participates in elections, has normal CPU and memory), yet it silently fails to keep queues synchronised and drags on the cluster. Reachability-based health checks miss it because the node is reachable, just lossy.

This feature turns the signal the broker already has - the node failure detector's per-peer reachability estimate - into per-node metrics an alarm can act on, so a degraded node can be attributed and replaced early. It is **off by default**.

> [!IMPORTANT]
> This detector is designed and calibrated for **three-node clusters** (Amazon MQ's topology). It runs on larger clusters and still attributes a clear single-node fault, but its attribution gates tighten as the node count grows (see Limitations), so on clusters larger than three nodes a real fault can be under-attributed. Larger-cluster support is future work.

## What it does

Each node continuously estimates, for every peer, a probability in `[0.0, 1.0]` that the peer is down (this comes from `aten`, the accrual failure detector that ships with Ra). A single node only has its own row of that picture. The nodes gossip their rows to each other so that each node holds the full observer-by-peer matrix, keeps a bounded rolling window of it, and decides one of:

- `clean` - no node stands out
- `{suspect, Node}` - one node is degraded and attributable
- `cluster_wide` - the degradation is symmetric across the cluster, so it is not blamed on any single node

The decision is exposed as Prometheus gauges (below); nothing is acted on inside the broker.

## Metrics

All are gauges scraped from the standard `rabbitmq_prometheus` endpoint. The first three are labelled by `peer`; the fourth is a cluster-level signal with no label:

| Metric | Meaning |
|---|---|
| `rabbitmq_aws_node_health_peer_down_probability{peer}` | This node's own raw estimate that `peer` is down. One row of the matrix; needs no gossip. |
| `rabbitmq_aws_node_health_peer_down_suspected{peer}` | `1` if the cross-node decision attributes `peer` as the single degraded node, else `0`. |
| `rabbitmq_aws_node_health_peer_down_confidence{peer}` | Confidence in `[0.0, 1.0]` that `peer` is the single degraded node. `0.0` whenever the node is not suspected. |
| `rabbitmq_aws_node_health_cluster_congested` | `1` if the degradation is symmetric across the cluster (`cluster_wide` verdict), i.e. congestion not attributable to any single node, else `0`. No `peer` label. |

A dumb alarm can watch `rabbitmq_aws_node_health_peer_down_suspected` (fire if any node reports a peer suspected for long enough) or threshold `rabbitmq_aws_node_health_peer_down_confidence`. `rabbitmq_aws_node_health_cluster_congested` is the complementary signal: it fires when two or more nodes are elevated with no dominant culprit, which is the case `suspected` deliberately does not attribute. A suspect published before the congestion can stay published for a while after it starts, see the hysteresis below. `rabbitmq_aws_node_health_peer_down_probability` is the raw underlay, useful for dashboards and for confirming the decision.

The suspected/confidence values are the same across all healthy nodes because they share the matrix, so an alarm sees corroborating reports from the peers of the degraded node. A node never reports itself: the three per-peer gauges cover only a node's peers, so `suspected`/`confidence` share the same `peer` domain as `probability`. `rabbitmq_aws_node_health_cluster_congested` is likewise identical across healthy nodes (they share the matrix), so any one node's value suffices.

Both `rabbitmq_aws_node_health_peer_down_suspected` and `rabbitmq_aws_node_health_cluster_congested` are debounced by the same `confirm_ticks`/`clear_ticks` hysteresis, described below. A confirmed single-node suspect takes precedence over `cluster_wide`, so the two never both read `1` at once.

## How the decision is made

For each node the detector computes an inbound score - the median of the *other* nodes' views of it - over the window, and a flap count - the number of upward crossings of the extreme threshold in its inbound series. The three paths plus a guard are evaluated in this order: **P2, then P3, then the cluster-wide guard, then P1.** The two dominant-single-node paths (P2 and P3) run *before* the guard, so a node that clearly dominates is still attributed even when a background peer is also elevated; the guard then catches the genuinely symmetric case, and the weaker P1 flap path is considered only if nothing above matched. Attribution runs only with three or more observed nodes; below that the cross-check majority the algorithm relies on is not available, and the verdict is unconditionally `clean`.

- **P2, sustained fault.** The candidate (highest inbound median) is extreme for most of the window and leads the next node by a wide margin. This is the sustained-hold path for a continuous fault that pins the probability high (verified in vivo: continuous ~50% loss keeps the failure-detector probability pinned near 1.0, it does not re-normalise downward), even when other nodes are mildly elevated by background loss. Its extreme-fraction gate needs most of the window to be extreme, so P2 only engages after the window fills (~`extreme_frac` * `window` ticks); the onset of the same fault is caught earlier by P1, and the two hand off
- **P3, masked fault (bidirectional).** The candidate (highest inbound median) is elevated inbound *and* its own outbound row shows every peer degraded, *and* that own-outbound dominates every other node's by a margin. A real single-node network fault is bidirectional - the faulty node's lost ACKs stall its inbound too, so it sees all peers degraded - whereas a healthy node elevated only by cluster-wide congestion still sees its own peers roughly normally. This attributes a masked fault (a single node worse than a congested background) that P2's margin misses. The dominance requirement is what keeps P3 out under *uniform* congestion, where every node is roughly equally bidirectional so none dominates and the verdict stays `cluster_wide`. P3 also requires every *other* node to have a usable own gossip row in the window, one that yields an own-outbound value: dominance across zeros - an absent row, or a present but empty one from a just-restarted node - is not real dominance, so such a row disqualifies the comparison
- **Cluster-wide guard.** If two or more nodes are elevated with no dominant culprit (P2/P3 both failed to fire), the condition is symmetric (congestion, not a single fault) and the verdict is `cluster_wide` - no node is blamed
- **P1, isolated fault (flap-rate).** P1 selects its candidate by *flap count* (not median): the node whose inbound series crosses the extreme threshold the most times. An intermittent, low-duty-cycle fault has a near-zero median (mostly-zero series with brief high spikes), so choosing by median would name a different, quiet node and count no flaps on the actual culprit; choosing by flap count catches this case directly. P1 fires when the flap candidate has at least `flap_min` crossings *and* every other node is pristine on both signals (median below `pristine` and flap count below `flap_min`), so only a truly isolated flapper is attributed. P1 also fires at the *onset* of a continuous loss fault: packet loss is stochastic, so the probability oscillates across the extreme threshold before it pins high, and those crossings trip P1 within a few seconds - well before P2's extreme-fraction gate can fill. In vivo, continuous 50% loss is attributed by P1 at onset and held by P2 once the window fills, the two handing off

The "every other node pristine" gate on P1, and P3's dominance-with-present-others requirement, are what prevent a false positive under cluster-wide congestion, where a node can read elevated inbound without any real fault.

**Hysteresis.** The per-tick verdict is intentionally noisy (under congestion a healthy node can momentarily win the candidate slot), so the published `suspected` flag is debounced. This applies uniformly to all three paths. A node is only marked suspected after it has been the raw suspect for `confirm_ticks` consecutive cycles. It stays suspected until it has not been the raw suspect for `clear_ticks` consecutive cycles, where a raw `cluster_wide` cycle counts like a `clean` one. It is dropped earlier when raw `cluster_wide` has been seen on `confirm_ticks` cycles since it was last the raw suspect for `confirm_ticks` consecutive cycles, when another node has been the raw suspect for `confirm_ticks` consecutive cycles, or when it leaves the window. In the second case the other node is published on the same cycle. The `cluster_wide` drop counts cycles that need not be consecutive, while `cluster_congested` needs consecutive ones. So with `confirm_ticks` above 1, when the raw verdict alternates between `cluster_wide` and the suspect, the suspect is published until it is dropped, and then `clean` is published, or `cluster_wide` if that state is already held. For the same reason, `clean` can be published for up to `confirm_ticks` - 1 cycles at the start of sustained congestion. A suspect that is the raw suspect for `confirm_ticks` consecutive cycles, between runs of raw `cluster_wide` shorter than both `confirm_ticks` and `clear_ticks`, stays published, and `cluster_congested` reads `0` meanwhile. `rabbitmq_aws_node_health_cluster_congested` is asserted after `confirm_ticks` consecutive raw `cluster_wide` cycles and de-asserted after `clear_ticks` consecutive cycles without one. While a suspect is published the gauge reads `0`, even when the `cluster_wide` state is held, so it can first read `1` when the suspect is dropped.

Attribution needs at least three observed nodes (a two-node view cannot tell which side of a link is bad), so below that the detector returns `clean` rather than guess; Amazon MQ clusters are three-node. It relies on the healthy nodes' views of the suspect, so the suspect's own (unreliable) gossip is not required.

For how the detector is tested - the automated suites and the in-vivo validation procedure, with a reproducible probe that recovers the firing path and a fault-injection driver - see [NODE_HEALTH_TESTING.md](NODE_HEALTH_TESTING.md).

## Configuration

All keys are optional; the feature is disabled unless the toggle is set.

| Key | Default | Accepted range | Meaning |
|---|---|---|---|
| `aws.node_health.enabled` | `false` | `true` / `false` | Main toggle. When off, no worker runs and no metrics are registered. |
| `aws.node_health.interval_ms` | `1000` | 500..60000 | Sampling and recompute period, in ms. Floored at 500 (a single sample may take up to that). |
| `aws.node_health.window` | `30` | 1..600 | Number of snapshots in the rolling decision window. Capped because each tick rescans the whole window per node pair. |
| `aws.node_health.stale_ticks` | `5` | 1..10000 | Drop a peer's row if it has not refreshed within this many ticks. |
| `aws.node_health.confirm_ticks` | `3` | 1..10000 | Hysteresis: consecutive cycles a node must be the raw suspect before `suspected` is published. It also sets how many raw `cluster_wide` cycles drop a published suspect, see Hysteresis. |
| `aws.node_health.clear_ticks` | `3` | 1..10000 | Hysteresis: consecutive cycles without being the raw suspect before a published suspect clears. A suspect can be dropped earlier, see the hysteresis above. |

A numeric value outside its accepted range is replaced by the default, and a warning is logged; the bounds are enforced in code, not by the config schema.

Example:

```
aws.node_health.enabled = true
```

## Limitations

- The detector is calibrated for three-node clusters and its gates do not scale up. P1 requires *every* other node to be pristine, and P3 requires the candidate to dominate *every* other node's own-outbound, so on a larger cluster one unrelated noisy node defeats P1 and a second independently-degraded node defeats P3. The failure mode is under-attribution (a real fault is missed), never a false positive - P2, which needs only a wide margin over the next node, still attributes a clear single-node fault. There is no test coverage or threshold tuning above three nodes; larger-cluster support is future work
- Cluster-wide network congestion is not attributed to a node - by design, since it is not a single-node fault. It is instead surfaced on its own via `rabbitmq_aws_node_health_cluster_congested`, so an operator can still alarm on symmetric congestion without misattributing it. A suspect published before the congestion begins stays published until raw `cluster_wide` has been seen on `confirm_ticks` cycles since it was last the raw suspect for `confirm_ticks` consecutive cycles, or the suspect clears
- The signal measures Erlang-distribution reachability, so it identifies the degraded *node*, not the underlying cause (a GC/CPU stall on a node looks similar to a network fault)
- Gossip relies on the healthy nodes being able to exchange small rows; a fully partitioned node is already covered by the coarser detectors (`net_tick`, cluster partition handling)
- The underlying failure detector reports, for each peer, the fraction of recent inter-arrival gaps that are small relative to the current silence. Under an *intermittent* fault this oscillates (it falls back during the clean intervals), which is why P1 uses flap-rate. Under a *continuous* fault it stays pinned high (verified in vivo at ~50% loss - the probability does *not* re-normalise downward, because most heartbeats still arrive on time over TCP and only a heavy tail stalls), which is why P2 covers the sustained case. The `window`, `flap_min`, and crossing-threshold defaults are validated in vivo: a periodic (intermittent-drop) fault is attributed via P1, and a continuous loss fault is attributed via P1 at onset - stochastic loss flaps the probability before it pins high, so the verdict fires within a few seconds - then held via P2 once the window fills (~`extreme_frac` * `window` ticks, about 24s at the defaults). In each case the verdict holds for the duration of the fault, the healthy nodes are never falsely attributed, and the defaults may warrant tuning for a given cluster's fault profile
- Under sustained *symmetric* congestion, a node with a structural asymmetry (more queue leaders, a load-balancer target) reads a higher inbound probability than its peers, and when its lead crosses P2's `margin` the P2 path can transiently attribute it as a single-node suspect instead of reporting `cluster_wide`. P2 evaluates before the cluster-wide guard and, unlike P3, has no own-outbound dominance check, so bidirectionality (which under uniform congestion is present on every node anyway) does not screen it out. This is a false positive on a healthy node, not a missed fault; it is intermittent (a boundary effect at the margin), and it was observed in vivo under uniform latency+jitter but not under uniform loss. Once published, it stays published while P2 names it at least once every `clear_ticks` cycles, no other node is the raw suspect for `confirm_ticks` consecutive cycles, and raw `cluster_wide` is seen on fewer than `confirm_ticks` cycles since P2 last named it for `confirm_ticks` consecutive cycles. So if P2 keeps naming it for `confirm_ticks` cycles between runs of raw `cluster_wide` shorter than both `confirm_ticks` and `clear_ticks`, it is published on every cycle. Tracked in [issue #191](https://github.com/amazon-mq/rabbitmq-aws/issues/191)
- These metrics are exposed on the shared `rabbitmq_prometheus` `/metrics` endpoint, whose other collectors aggregate cluster-wide state (for example quorum-queue/ra status). Under sustained cluster-wide congestion those collectors can block on cross-node queries and make a `/metrics` scrape slow or briefly unavailable, so a scrape gap during congestion is an artifact of the shared endpoint, not a node-health fault, and is not itself a health signal. The node-health collector does not cause or worsen this: it reads the worker with a bounded (~1s) timeout and degrades to emitting nothing if the worker is slow, and the verdict is still computed each tick and can be read directly from the worker. Observed in vivo under uniform latency+jitter on all nodes: the endpoint stalled for tens of seconds and recovered on its own once the congestion cleared, with no node-health errors and no crashes
