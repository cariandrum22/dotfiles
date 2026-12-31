## Configuration symmetry and promotion

### Keep peers and environments aligned

- Run the same system modules, middleware, scripts, and application code on every redundant peer.
  Declare node identity, placement, addresses, certificates, and protocol-required roles in
  inventory. Limit mixed versions to a controlled rolling cutover and verify convergence across the
  group.
- Use the same code, infrastructure modules, playbooks, and tools in staging and production.
  Document physical and architectural constraints. Express differences such as capacity, network
  ranges, service inventories, and secret references as data. Do not use host-specific patches,
  branches keyed to environment names, or procedures that depend on manual preparation in one
  environment.

### Promote a verified revision

1. Deploy to live staging. Verify normal operation, restart or reboot recovery, and end-to-end
   behavior. Repeat the deployment and confirm zero changes. Check the plan for unexpected drift.
2. Require all pull request checks to pass and the change to merge into `main`. Verify that the
   revision or immutable artifact to promote matches the one tested in staging. Revalidate any
   changed inputs before promotion.
3. Promote that same revision or artifact with only the documented data differences. Verify service
   health and peer symmetry after rollout.

Obtain explicit, scoped operator approval before any exception. Specify the exact difference, why
the normal procedure cannot work, how to roll back, and the plan and deadline to restore parity.
