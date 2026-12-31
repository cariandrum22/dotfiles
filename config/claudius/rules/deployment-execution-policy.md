## Deployment execution

### Separate transfer from activation

1. Transfer missing artifacts to all targets in parallel with bounded concurrency. Limit CPU, disk,
   and network impact. Leave active services, profiles, and boot selections unchanged. Check local
   health, free space, and failed services. Resume interrupted transfers from missing artifacts.
   Keep unrelated remote fluctuations out of transfer decisions. Verify every target before cutover.
2. Activate or reboot one redundant peer at a time. Check service, network, and ownership
   prerequisites before each change. Arm an independent rollback timer before switching. Verify
   convergence and recovery on that peer before disarming the timer and advancing to the next peer.

### Retry and stop conditions

- Retry transient connection failures, throttling, and temporary server errors during idempotent
  preparation or reads up to three times with backoff. Stop immediately on authentication or
  identity failures.
- After an intentional reboot, poll until a monotonic deadline inside the rollback window. Require a
  changed boot identifier and healthy services. A successful connection alone can still reach the
  previous boot.
- On failed convergence, ownership conflicts, failed infrastructure changes, or unexpected write
  results, stop the rollout. Execute the planned rollback, verify recovery, and report any
  unresolved state. Never retry a state change blindly.

### Use maintained tools and evidence

- Resolve targets from authoritative inventories. Use versioned, linted, tested deployment tools.
  Extend them with tests when a capability is missing. Reserve temporary and local state directories
  for run data, plans, logs, sockets, and receipts. Never create, copy, or patch deployment drivers
  there. Preserve shared authentication agents and their sockets.
- Reuse accepted checks, scans, and completed phases for the same revision, artifacts, and
  applicable inputs. Verify that saved plans still match the current state. Repeat only invalidated
  checks.
