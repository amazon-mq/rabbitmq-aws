# Node Health Detection: Testing

How the node-health detector is tested, at two levels: automated suites that pin the scorer, worker, collector, and config, and an in-vivo procedure that validates the real failure-detector signal and the end-to-end behaviour on a live three-node cluster. See [NODE_HEALTH.md](NODE_HEALTH.md) for the feature itself.

## Automated tests

- `test/aws_node_health_tests.erl` (eunit) - the captured probability fixtures replayed through the worker, with the published verdicts recorded per phase, including the ticks where a fault is not named and where a healthy node is. `run2/0` and `run3/0` replay at three ticks per snapshot, a rate recovered from `aten`'s sample counts, and the other captures at one. Also the pure scorer against synthetic windows: every path (P1, P2, P3), P2's extreme-fraction boundary, the cluster-wide guard, the sub-three-node guard, and the continuous-loss onset-to-sustained hand-off. Each hand-off case asserts the path-specific confidence value (P2's extreme fraction, P1's flap ratio)
- `test/prop_aws_node_health_SUITE.erl` (property-based) - invariants over randomly generated matrices: the scorer never crashes, verdict and scores never disagree, a symmetric matrix is never attributed, and below three nodes the verdict is `clean`
- `test/aws_node_health_restarter_tests.erl` (eunit) - a crash-looping node health is started again after a delay that doubles up to a cap and resets after a stable period
- `test/aws_node_health_worker_tests.erl`, `test/aws_node_health_metrics_tests.erl`, `test/aws_node_health_config_tests.erl` (eunit) - row validation, member filtering and stale-row pruning, the `confirm_ticks` and `clear_ticks` hysteresis, a rolling restart that restarts each of the observer's two peers once and a replaced node, gossip to peers and a raising `peers_fun`, a silent `aten_sink`, the warmup before P2 can attribute, the collector's sample builders, and the config reads and bounds
- `test/aws_node_health_gossip_SUITE.erl` (Common Test) - starts peer nodes and checks that gossip neither suspends the worker when the distribution buffer to a stopped peer is full nor connects to a peer that isn't connected, and that the refused row arrives once the buffer drains
- `test/aws_node_health_SUITE.erl` (Common Test) - boots a real broker, lets `aws_sup` start the worker and register the collector from config, and drives the verdict paths by injecting synthetic peer rows through the worker's public API, then reads the `rabbitmq_aws_node_health_*` families through the real Prometheus text format

Run them as described in `AGENTS.md`, for example `make eunit` for the unit suites, `make ct-prop_aws_node_health` for the property suite, or `make ct-aws_node_health` for the integration suite.

## In-vivo validation

The scorer tests use synthetic windows, and the replay tests use captured ones. The in-vivo procedure validates the two assumptions the synthetic windows encode, on a real cluster: that a continuous packet-loss fault flaps the failure-detector probability at onset and then pins it high (rather than re-normalising downward), and that the paths fire as designed end to end. It also confirms that a degraded node stays attributed for the duration of the fault, with no healthy node misattributed in those runs.

### Recovering the firing path

The published `suspected` and `confidence` gauges do not say which of P1, P2 or P3 attributed a suspect, and at steady state P2 and P3 both approach a confidence of ~1.0. Timing inference is unreliable because each path's warmup depends on how full the window is.

`aws_node_health:analyze/2` reports the path that fired under the `path` key: `p1`, `p2`, `p3`, or `none` when no node is named. The worker's `#state{}` holds the live window and the analysis config, reachable with `sys:get_state/1`, so the probe below runs the real `analyze/2` against them.

> [!NOTE]
> The probe reads `#state{}` fields positionally: the window is field 7, the analysis config is field 11 and the stall counts are field 31 as of this writing. Confirm these indices against `aws_node_health_worker.erl` if the record layout changes.

```erlang
begin
  S = sys:get_state(aws_node_health_worker),
  maps:with([verdict, path, scores], aws_node_health:analyze((element(11, S))#{stalls => maps:map(fun(_, {_, R}) -> R end, element(31, S))}, element(7, S)))
end.
```

Save the expression to a file on the observed node, for example `/tmp/nh_probe.erl`, and run it with `rabbitmqctl eval "$(cat /tmp/nh_probe.erl)"`. The result is the raw verdict before the worker's debounce, and the path that produced it. It is scored again with the stall counts the worker holds at that moment, which peers may have replaced since the last tick, so it can differ from the verdict the worker computed.

`rabbitmqctl` reaches the local node through the node's host name, so on a node with `netem` on its cluster interface the CLI loses packets too, and polls fail or arrive late. A degraded node can't be polled this way, and under uniform loss no node can. In those runs, log from inside the node instead. The expression below starts a process that writes the raw verdict, the path, the published verdict and each node's scores to a file once a second for `Secs` seconds. The record field positions are the same as in the probe, and the published verdict is field 13.

```erlang
begin
  File = "/tmp/nh.log", Secs = 300,
  End = erlang:system_time(second) + Secs,
  spawn(fun() ->
    {ok, Fd} = file:open(File, [write]),
    Loop = fun L() ->
      Now = erlang:system_time(second),
      case Now < End of
        false -> file:close(Fd);
        true ->
          Line = try
            S = sys:get_state(aws_node_health_worker, 1500),
            Raw = aws_node_health:analyze((element(11, S))#{stalls => maps:map(fun(_, {_, R}) -> R end, element(31, S))}, element(7, S)),
            io_lib:format("~w ~w ~w ~w", [maps:get(verdict, Raw), maps:get(path, Raw), maps:get(verdict, element(13, S)), maps:get(scores, Raw)])
          catch C:E -> io_lib:format("error ~w:~w", [C, E]) end,
          io:format(Fd, "~B ~s~n", [Now, Line]),
          timer:sleep(1000), L()
      end
    end,
    Loop()
  end)
end.
```

The worker's verdict covers every node in the window, the observing node included. `aws_node_health_metrics` leaves the observing node out of its own `suspected` and `confidence` gauges, so a log that names the observing node doesn't mean its metrics did.

### Fault injection

Degrade one node with `tc netem` on its cluster interface. A single-interface egress-loss qdisc is unidirectional at the failure detector (the degraded node still receives its peers' heartbeats), which is why P3 does not fire for it; a genuinely bidirectional fault would require loss in both directions.

```
# Apply, on the node to degrade (interface is cluster-specific, e.g. ens5):
sudo tc qdisc add dev ens5 root netem loss 50%

# Remove:
sudo tc qdisc del dev ens5 root
```

For a bidirectional fault, also drop the peers' traffic to the degraded node. On each peer, with the degraded node at `10.0.1.205`:

```
sudo tc qdisc add dev ens5 root handle 1: prio bands 4 priomap 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0
sudo tc qdisc add dev ens5 parent 1:4 handle 40: netem loss 50%
sudo tc filter add dev ens5 parent 1:0 protocol ip prio 1 u32 match ip dst 10.0.1.205/32 flowid 1:4
```

For uniform loss, apply the single-node qdisc above on every node.

Always pair the fault with a self-expiry timer so a dropped session cannot leave a node degraded, and confirm the qdisc is gone afterwards.

At 50% loss, keep a fault under about 75 seconds. A distribution link can then reach `net_tick_timeout` at the default `net_ticktime` of 60 seconds: in one run that happened 86 seconds in, the nodes saw a partial partition, and `pause_minority` paused two of the three nodes. From then on the run measures the partition, not node health. A shorter fault can still partition: one 75-second run of uniform 30% loss partitioned as the fault ended.

`tc` is in the `iproute-tc` package on Amazon Linux 2023.

### Driver

This driver injects loss on one node, polls a healthy node's probe once per interval (printing elapsed time, whether the fault is still applied, and the recovered path), then cleans up. It takes SSH targets, the interface, and the `rabbitmqctl` path as parameters, and assumes the probe expression above is present on the observed node. Supply your own SSH access to the cluster.

```bash
#!/usr/bin/env bash

# In-vivo node-health validation run against a live cluster. Injects packet
# loss on one node, polls a healthy node's probe once per interval (printing
# elapsed time, whether the fault is still applied, and the recovered path),
# then removes the fault. Assumes the probe expression above is saved on the
# observed node, and that you have SSH access to both nodes.

set -o errexit
set -o nounset
set -o pipefail

fault_ssh=${FAULT_SSH:?ssh target of the node to degrade}
poll_ssh=${POLL_SSH:?ssh target of a healthy node to observe}
iface=${IFACE:-ens5}
rabbitmqctl=${RABBITMQCTL:-rabbitmqctl}   # path to rabbitmqctl on poll_ssh
probe=${PROBE:-/tmp/nh_probe.erl}         # path to the probe on poll_ssh
loss=${LOSS:-50%}
duration=${DURATION:-135}                 # seconds the fault stays applied
interval=${INTERVAL:-3}                   # seconds between polls

# The self-expiry timer outlives the run so a dropped session cannot leave a
# node degraded.
ssh "$fault_ssh" "sudo tc qdisc add dev $iface root netem loss $loss; \
  nohup sh -c 'sleep $((duration + 30)); sudo tc qdisc del dev $iface root' >/dev/null 2>&1 &" < /dev/null

onset=$(date +%s)
end=$((onset + duration))

# Each line correlates the fault's presence with the recovered verdict and path.
while (( $(date +%s) < end ))
do
    elapsed=$(( $(date +%s) - onset ))
    netem=$(ssh "$fault_ssh" "sudo tc qdisc show dev $iface | grep -oE 'loss [0-9.]+%' || echo GONE" < /dev/null)
    verdict=$(ssh "$poll_ssh" "$rabbitmqctl eval \"\$(cat $probe)\"" < /dev/null | tr -d '\n' | tr -s ' ')
    echo "t=${elapsed}s netem=[$netem] $verdict"
    sleep "$interval"
done

ssh "$fault_ssh" "sudo tc qdisc del dev $iface root 2>/dev/null; sudo tc qdisc show dev $iface | head -1" < /dev/null
```

### Representative results

A continuous 50% egress-loss fault on a three-node cluster, observed with the driver above. These runs predate the current scorer rules, and used an earlier probe that recomputed the paths and matched the real verdict on every sample:

- Onset: the candidate is attributed within a few seconds via P1. Stochastic loss oscillates the probability across the extreme threshold before it pins high, and those crossings trip the flap path well before the extreme fraction can fill P2's gate
- Sustained: by roughly `extreme_frac * window` ticks (about 24s at the defaults) the extreme fraction fills. The probability is pinned (inbound median 1.0, all window samples extreme), the flap count decays to zero so P1 no longer fires, and P2 holds the suspect for the remainder of the fault. Verified with the fault confirmed present on every poll, the verdict never fell back to `clean`
- P3 never fired for this egress-only fault: the degraded node still saw its peers normally, so its own-outbound minimum stayed near zero
- No healthy node was attributed at any point, and the verdict returned to `clean` after the fault was removed and the window flushed

The onset-via-P1 and sustained-via-P2 behaviours are pinned as regression guards in `test/aws_node_health_tests.erl` (`continuous_loss_onset_is_attributed_via_p1_test/0` and `sustained_egress_fault_is_held_via_p2_without_flaps_test/0`).

### Results at e7e42fb

Runs on RabbitMQ `v3.13.7`, OTP 26, three `m7g.large` nodes and the default settings, observed from every node:

- 50% egress loss on one node: P1 named it within about 15 seconds of onset, and P2 took over about 73 seconds in. No healthy node was named. At 86 seconds a distribution link reached `net_tick_timeout` and the cluster partitioned, as described under fault injection
- 50% egress loss on one node for 60 seconds, with 5% or 10% egress loss on the other two: P1 named it intermittently, and each of the other observers published it for between 19 and 43 of the 60 seconds. P2 and P3 never named it. No healthy node was named
- Bidirectional 50% loss on one node for 75 seconds: P1 named it within about 10 seconds, P3 named it for a few seconds, and P2 held it for the rest of the fault. No healthy node was named
- Uniform loss on every node for 75 seconds: at 30%, a healthy node was published as a suspect by another observer in six of nine runs logged from inside the nodes, by P2, P3 or both, between stretches of `cluster_wide`. At 20%, the verdict stayed `clean`. See [issue #268](https://github.com/amazon-mq/rabbitmq-aws/issues/268)
- A rolling restart of all three nodes: `clean` on every observer throughout
- 50% egress loss on one node for 45 seconds, then a restart of that node: it was named within about 10 seconds, the published suspect cleared within about 10 seconds of stopping the node, and it wasn't named again after it rejoined
- After a fault is removed, the failure-detector probability falls slowly. One observer named the node for about 55 seconds after a bidirectional fault ended, and `cluster_wide` stayed published for up to about 30 seconds after uniform loss ended
