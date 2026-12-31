## Deployment execution

### Separate transfer from activation

1. Group targets by failure domain using inventory. Transfer missing artifacts in parallel across
   independent roles, with four to eight workers. Start with one peer per group and the standalone
   hosts. Finish and verify that wave before starting the next peers. Never load both members of a
   redundant pair with writes at once. Leave services, profiles, and boot selections unchanged.
   Check local health, free space, and failed services. Resume interrupted transfers from missing
   artifacts. Ignore unrelated remote fluctuations during transfer. Verify all targets before
   cutover.
2. Activate or reboot one redundant peer at a time, in role order. Check routing, forwarding,
   firewall, service, and ownership prerequisites before each change. Allow up to 240 seconds for a
   single remote peer to recover. Arm an independent rollback timer before switching. Verify
   convergence and recovery on that peer before disarming the timer and advancing to the next peer.

Use direct management SSH for routine operations. Reserve alternate access paths for bootstrap and
emergency recovery. For Nix closures, compare `narHash`, `narSize`, and `references` from
`nix path-info --recursive --json` with the expected metadata. Transfer only missing paths. Stop on
mismatches. Avoid rehashing the entire store or resending existing closures. Where available, fetch
signed releases through private endpoints.

Switch online when the boot specification and cold-start topology are unchanged. For changes that
require a reboot, use a guarded one-shot boot and promote the verified entry in place. Avoid a
second reboot or a disruptive live restart of a parent service.

### Protect live traffic during transfer

Use idle CPU and I/O scheduling (`SCHED_IDLE` or `nice -n 19`, and `ionice -c 3`), low-priority
transport (`IPQoS cs1`), and compression (`zstd`). Use all spare capacity when idle. Do not impose a
fixed global bandwidth cap. For store imports, disable automatic optimization during transfer
(`--option auto-optimise-store false`) and pace writeback for paths of 64 MiB or more.

### Preserve remote recovery generations

Keep the active and booted generations, every bootloader reference, and explicit recovery roots.
Also retain the two immediately preceding generations of each system and deployment profile. Only
with explicit authorization, collect older unreferenced generations at idle CPU and I/O priority.
For GRUB, set `boot.loader.grub.configurationLimit = 3`. Keep package collection sources and HTML
manuals out of headless router and worker closures.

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
- For tooling, CI, and documentation changes that leave host modules untouched, run scoped lint,
  type checks, and unit tests. Aim for under 15 seconds locally. Vendor small static schemas used by
  CI to avoid repeated network fetches.
