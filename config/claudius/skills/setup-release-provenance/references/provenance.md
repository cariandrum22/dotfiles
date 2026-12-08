# Build provenance: route, contents, and limits

## Route

The release workflow uses GitHub artifact attestations through
`actions/attest`. As of its version 4, `actions/attest-build-provenance` is a
wrapper around `actions/attest` that produces the same attestation; upstream
recommends `actions/attest` for new workflows. Pin either by commit SHA.

Alternatives considered:

| Option | State | Why not the default |
| --- | --- | --- |
| `slsa-framework/slsa-github-generator` | archived upstream; its README recommends GitHub artifact attestations | no maintenance |
| GitHub artifact attestations in a reusable workflow | supported | the stronger form (see SLSA levels); use it when several repositories share one build workflow |
| Nix input-addressed builds, `nix build --rebuild` | supported | evidence that a derivation rebuilds to the same output, not a signed statement of which builder produced the released file; add it as separate reproducibility evidence when the build is a Nix derivation |

SLSA levels, as GitHub documents them: an artifact attestation from an
ordinary workflow gives SLSA v1.0 Build Level 2. Build Level 3 needs the
build and the signing in a reusable workflow that the calling workflow
cannot influence; verify such an attestation with `--signer-workflow` or
`--signer-repo` naming the reusable workflow.

## Availability

- Public repositories: all current GitHub plans. Signed with the Sigstore
  public-good instance and recorded in its public transparency log.
- Private and internal repositories: only on GitHub Enterprise Cloud. Signed
  with GitHub's own Sigstore instance, which has no public transparency log.
- Not available on GitHub Enterprise Server.

Check the current plan statement in the `actions/attest` README before
relying on it.

## Permissions

The signing job needs `id-token: write` (to obtain the OIDC token for the
signing certificate) and `attestations: write` (to store the attestation).
`artifact-metadata: write` is needed only for storage records of images
pushed to a registry; a file release does not need it. Keep these
permissions on the job that signs and off the job that runs the build.

## What an attestation records

`gh attestation verify --format json` returns, per verified attestation:

- `verificationResult.signature.certificate`: fields of the signing
  certificate, set from the OIDC token that GitHub issued to the run. The
  workflow cannot alter them. Among them: `sourceRepositoryURI`,
  `sourceRepositoryDigest` (the commit), `sourceRepositoryRef`,
  `buildSignerURI` and `buildSignerDigest` (the workflow file and the commit
  it was read at), `runnerEnvironment` (`github-hosted` or self-hosted),
  `runInvocationURI` (run and attempt), `githubWorkflowTrigger`, and
  `sourceRepositoryVisibilityAtSigning`.
- `verifiedTimestamps`: when a transparency log or timestamp authority saw
  the signature. Also not alterable by the workflow.
- `statement`: the subjects (file names and SHA-256 digests) and the SLSA v1
  provenance predicate (`buildDefinition.externalParameters.workflow`,
  `resolvedDependencies` with the commit, `runDetails.builder.id`,
  `invocationId`). The predicate is written by the workflow run; a
  compromised run could write anything there.

The binding check therefore reads the commit and the run from the
certificate, not from the predicate.

## Verification options

`gh attestation verify <file> --repo <owner>/<repo>` requires the artifact's
digest to have an attestation of that repository with a valid signature.
Pin the rest of the identity as well:

| Option | Pins |
| --- | --- |
| `--signer-workflow <owner>/<repo>/<path>` | the workflow that signed |
| `--signer-digest <sha>` | the commit the signing workflow was read at |
| `--source-ref <ref>` | the ref the run was started for, such as `refs/tags/v1.2.3` |
| `--source-digest <sha>` | the commit the run was started for |
| `--deny-self-hosted-runners` | rejects attestations signed on self-hosted runners |
| `--predicate-type`, `--cert-oidc-issuer` | defaults are SLSA v1 provenance and the GitHub Actions issuer; the check passes them explicitly |

Observed with `gh` 2.106.0 against a public release artifact that carries an
attestation:

| Case | Result |
| --- | --- |
| all pins correct | exit 0 |
| another repository | exit 1, the attestation lookup returns HTTP 404 |
| another signer workflow | exit 1, `verifying with issuer "sigstore.dev"`: no certificate matches the identity |
| another source commit | exit 1, `expected SourceRepositoryDigest ... got ...` |
| another signer digest | exit 1, `expected BuildSignerDigest ... got ...` |
| another source ref | exit 1, `expected SourceRepositoryRef ... got ...` |
| artifact changed by one byte | exit 1, `no attestations found` |
| `gh` not authenticated | exit 4 |

Without `--bundle`, `gh` fetches attestations from the GitHub API, which
also confirms that the repository currently has the name given. With
`--bundle` (offline verification of a downloaded bundle) it compares only
the names recorded at signing time.

## What an attestation does not show

- That the attested commit is the one that was verified. The verified source
  identity lives in the Claim record and the qualification trial; the
  binding check compares the two.
- That the build is reproducible, or that another builder would produce the
  same bytes.
- That the build configuration is the verified configuration. The release
  workflow writes the effective configuration to a file that is attested
  with the artifact; the binding check compares its digest with the one the
  evidence covers.
- That the dependencies, the compiler, or the runner image are correct.
  Those remain connections recorded in the Claim record.
- That anyone reviewed or authorized the release.
- That the tag still names the attested commit. A tag can be moved while
  the release job waits for the environment's approval. The workflow's
  last step therefore checks, just before `gh release create --verify-tag`,
  that the tag resolves (through annotated tags) to `github.sha`, and fails
  otherwise. It first rejects a tag name that is not plain (letters,
  digits, `.`, `_`, `+`, `/`, `-`; no `..`): the name goes into an API path
  unencoded, where `#`, `?`, or `%` would address another ref. A move between that check and the creation of the draft is not
  excluded; the binding check, which pins `--source-digest`, still compares
  the published files with the verified commit, and a tag ruleset that
  forbids moving and deleting `v*` tags closes the gap.
