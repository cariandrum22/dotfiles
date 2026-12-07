# Assumption and connection map

The `assumptions` component of `/setup-assurance-governance`. The template is
[assumptions.md.template](../assets/assumptions/assumptions.md.template).

## Create the record

If `docs/assurance/assumptions.md` does not exist, create it from the
template. The generic rows name connections that most routes have; their
classification and owner stay `TODO(user)`. Ask the user which route the
record covers; for several routes, repeat the `Route` and `Connections`
sections per route. If the record exists, keep its rows.

## Draft candidates

Read the verification setup (proof projects, extraction or translation
scripts, model checker configurations, harness lists, CI definitions,
deployment manifests) and propose connections the route has but the record
lacks. For each, fill `From`, `To`, and `What must agree`, and link files
that might serve as evidence, marked as candidates. Do not choose a
classification: whether a test or a review closes a connection is a human
judgment.

## Report

List for the user:

- connections with no classification (`TODO(user)` or empty)
- connections marked `assumed`, with their owner and enforcement, and those
  that lack either
- `tested` connections whose evidence does not state its domain or bounds
- evidence links that do not resolve
- an empty composition section where the record covers more than one
  component
- unclosed connections without an owner or a decision reference

Report these as open items. Do not reclassify a connection, and do not
describe the route as closed.
