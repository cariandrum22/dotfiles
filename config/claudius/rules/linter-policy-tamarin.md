## Linter and Formatter Configuration Policy - Tamarin

> This document extends `linter-policy-common.md`. To apply it to a repository, run the
> `/setup-tamarin-lint` skill; this file states what is required and why.

Tamarin has no separate linter or formatter. The quality gates for a `.spthy` theory are
Tamarin's own well-formedness checks and its lemma results.

### Required Tools

1. **Tamarin Prover** (REQUIRED)
   - Symbolic verification tool for security protocols
   - Verify the installation: `tamarin-prover --version` and `tamarin-prover test`
   - Syntax only: `tamarin-prover --parse-only Protocol.spthy`
   - Well-formedness: `tamarin-prover --quit-on-warning Protocol.spthy`
   - Lemmas: `tamarin-prover --quit-on-warning --prove Protocol.spthy`

2. **Maude** (REQUIRED - Backend)
   - Term rewriting engine that Tamarin calls; it must be on `PATH`

3. **GNU `timeout`** (REQUIRED by the gates)
   - Tamarin has no overall time limit of its own, and proof search may not terminate

4. **GraphViz** (OPTIONAL)
   - Needed only by interactive mode (`tamarin-prover interactive`), never by a gate

### Version Pinning

- Take Tamarin and Maude from the dev shell or another pinned source, and use the same
  versions in CI. `tamarin-prover test` checks the installed pair.
- Upgrade as a deliberate change and re-run every gate afterwards. The gates read the
  `summary of summaries` block, whose wording is version-specific.
- Run Tamarin in a UTF-8 locale. In a non-UTF-8 locale, such as the default of a minimal
  container, it aborts while printing with
  `commitBuffer: invalid argument (cannot encode character ...)`.

### Required Gates

| Gate | Command | Where |
| --- | --- | --- |
| Well-formedness of every theory | `./scripts/tamarin-check.sh wellformed` | pre-commit hook, CI |
| Executability lemmas, then all lemmas | `./scripts/tamarin-check.sh prove` | CI or manual; never a hook |

`./scripts/tamarin-check.sh parse` (syntax only) may replace `wellformed` in the hook when
loading a theory is too slow for a commit, by the user's decision; `wellformed` then stays
in CI.

The gates fail closed:

1. **Warnings are failures.** Every run uses `--quit-on-warning`. Well-formedness warnings
   (unbound variables, facts used with different arities, failed message derivation
   checks) usually mean that the model is not the one the author intended. Do NOT drop the
   flag or set `--derivcheck-timeout=0`.
2. **Only `verified` passes.** `falsified - found trace`, `falsified - no trace found` and
   `analysis incomplete` all fail, for `all-traces` and `exists-trace` lemmas alike.
3. **Executability comes first.** An `all-traces` lemma holds vacuously when the protocol
   cannot run. Each theory names at least one `exists-trace` lemma that shows a complete
   run, in `tamarin-executability-lemmas.txt`. The gate proves those first and does not
   rely on any other result of a theory until they are verified. A theory without one
   needs an explicit recorded decision (`<theory path> -`).
4. **Every declared lemma must have a result.** A lemma that is present in the source but
   missing from the summary, for example because a preprocessor flag removed it, fails.
5. **Nothing to check is a failure.** No `.spthy` file, a missing tool, a missing result
   summary and a timeout all fail. A timeout is an unknown result; do NOT raise
   `TAMARIN_PROVE_TIMEOUT` silently to get a run green.
6. **Proving is not a hook.** It can take minutes or hours.

### What a Pass Does and Does Not Show

- A verified lemma is a result about the symbolic model: perfect cryptography as described
  by the declared functions and equations, the adversary given by the rules, and only the
  traces that the restrictions allow.
- It is not a result about an implementation. It does not cover cryptographic
  implementations, parsing, entropy, key storage, timing or other side channels, or
  whether the code follows the modelled message flow.
- It does not show that the lemma states the intended security property. A lemma can be
  verified because it is weaker than intended, because a restriction removed the attack
  traces, or because a compromise rule is missing from the model. That is decided by
  review.
- A lemma about an action fact that no rule produces is verified vacuously. Tamarin 1.12.0
  reports no warning for it, even with `--quit-on-warning`: a secrecy lemma written with a
  misspelled action name is `verified` although the model leaks the secret. The
  executability lemmas do not catch this. The gate script therefore fails when a lemma or
  restriction mentions an action that no rule produces. It compares names only: an action
  that a rule produces with other arguments, or only on an unreachable path, still needs
  review.
- Trace lemmas say nothing about observational equivalence. Privacy properties need
  `--diff` mode, which these gates do not run.
- A result holds for the Tamarin version, flags, preprocessor defines and oracle that
  produced it. Report results as "verified in the symbolic model", never as "the protocol
  is secure".

### Changes That Are Not Fixes

When a lemma is falsified, incomplete or times out, report the lemma and its status. Do NOT
make the gate pass by:

- deleting or weakening the lemma, or changing it to `exists-trace`
- adding or strengthening a `restriction`
- marking a lemma `reuse` or `sources`, or adding `--auto-sources`
- removing an adversary capability or a compromise rule
- annotating a rule `no_derivcheck`
- excluding the theory, guarding the lemma with a preprocessor flag, removing an
  executability entry, or weakening the gate script

Each of these changes the model or the claim. They are decisions for the protocol's
author.

### Items That Need Review

These constructs shape what every other lemma means. Each one carries a comment that
states why it is justified, and reviewers look at every change to them:

- every `restriction`: it removes traces from consideration
- lemmas annotated `sources` or `reuse`: later lemmas are proved assuming them
- lemmas annotated `use_induction`, and proof-guidance settings (`heuristic`, oracles):
  they do not change what is proved, but an oracle file is part of the reproducible input
  and is committed next to the theory
- rules annotated `no_derivcheck`
- preprocessor flags (`#ifdef`, `-D`) that add or remove rules or lemmas
- the equational theory (`functions`, `equations`): it defines what the adversary can
  compute

### Theory Conventions

1. One theory per file; state the protocol, the threat model and the meaning of each
   action fact in a header comment.
2. Model compromise explicitly, with a rule and an action fact for every key or state
   reveal that the threat model allows, and refer to those action facts in the lemmas.
3. Name lemmas after the property they state, and keep executability lemmas recognisable
   (for example `executable_...`).
4. Generate nonces and keys with `Fr(~x)`. Public constants are `$A` or quoted strings.
5. Prefer `let` bindings and pattern matching on message structure over long nested terms.

Minimal theory that passes both gates, with `can_run` registered as its executability
lemma:

```tamarin
theory Minimal
begin

builtins: hashing

rule Gen:
    [ Fr(~k) ] --[ Secret(~k), Done(~k) ]-> [ Out(h(~k)) ]

lemma can_run:
    exists-trace "Ex k #i. Done(k)@i"

lemma secret:
    "All k #i. Secret(k)@i ==> not (Ex #j. K(k)@j)"

end
```

### CI/CD Integration

- CI runs `./scripts/tamarin-check.sh wellformed` and `./scripts/tamarin-check.sh prove`
  as separate steps, with the same Tamarin and Maude versions as the dev shell.
- The prove step's own timeout MUST be longer than `TAMARIN_PROVE_TIMEOUT`, so that the
  script, not the runner, reports the timeout.
- Observational-equivalence theories are excluded from these gates with
  `TAMARIN_CHECK_EXCLUDE` and need their own check; record that they are not covered.
- Without CI, the lemma run happens only when someone invokes it. Do NOT move it into a
  commit hook to compensate.

### Editor Integration

Interactive mode (`tamarin-prover interactive <directory>`) and editor syntax support are
conveniences. No gate depends on them, and a proof constructed interactively counts only
after the gate reproduces it from the committed files.
