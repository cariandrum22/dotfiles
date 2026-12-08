# Release binding: check, record, and decision

The release-binding gate asks whether the released artifact is the one the
evidence is about: built from the verified source revision, under the
verified configuration, by the expected builder. The project's adopted
release rules govern what the gate requires; this file describes the
evidence this skill produces for it.

## The release configuration file

The build job writes `release-configuration.txt`: every `RELEASE_CONFIG_*`
environment value of the build, one `KEY=value` line each, sorted bytewise,
with `RELEASE_CONFIG_COMPILER` set to the compiler identity the build used.
The file is attested together with the artifact, by the same run.

The configuration digest is `sha256:` followed by the SHA-256 of that file.
To compute the digest of the configuration a verification step ran under,
write the same keys with the values of that step:

```sh
printf '%s\n' \
  'RELEASE_CONFIG_TARGET=<target triple>' \
  'RELEASE_CONFIG_FEATURES=<features>' \
  'RELEASE_CONFIG_PROFILE=<profile>' \
  "RELEASE_CONFIG_COMPILER=$(<compiler version command>)" |
  LC_ALL=C sort | shasum -a 256
```

Record the result as `Verified configuration digest`: in the Claim record's
"Verified identity" (`- Verified configuration digest: sha256:<hex>`) or in
the trial's "Scope and configuration" table. Use the values of the
verification run the record cites, not the release workflow's values; when
they differ, the digests differ, and "When the configuration differs" below
applies. Settings that the source commit already fixes (lock files,
toolchain files) are bound by the commit and need not be repeated; settings
given on the command line or in the environment are not, so they belong in
the file. A record made before the release workflow existed has no digest:
compute it from that run's recorded settings, or write `n/a: <reason>` and
treat the record as not bound to any release.

## Binding to the tagged commit

The check compares the commit in the signing certificate, which is the
tagged commit, with the `Verified source revision`. Any commit between the
verification and the tag, including one that changes only documentation or
CI, makes them differ, and the check fails. It never accepts a range of
commits or a "documentation only" difference. Do one of these:

- **Tag the verified commit.** The release workflow and the binding check
  must already exist at that commit, because the tag runs the workflow as
  it is there. Set up this skill before the verification run that the
  release will rely on, and record the binding record and the release
  decision after the tag, in later commits; they are not part of the
  release.
- **Re-verify at the release commit.** When the commit to be tagged is not
  the verified one, run the verification again at that commit (the CI runs
  of the commit, or a new trial), record the new source revision and
  configuration digest in a new trial or in the Claim record, then tag that
  commit and copy the new values into the binding record. The earlier
  evidence covers only its own commit.

Never move a tag to a different commit, and never edit the `Verified source
revision` of a binding record to match the attested commit.

## Running the check

```sh
scripts/release-binding-check.sh \
  --artifact <downloaded release file> \
  --configuration <downloaded release-configuration.txt> \
  --repo <owner>/<repo> \
  --signer-workflow <owner>/<repo>/.github/workflows/release.yml \
  --source-ref refs/tags/<version> \
  --record docs/releases/<version>/binding.md
```

Download the files from the draft release (`gh release download <version>`)
into a new, empty directory. The check needs an authenticated `gh` and
network access to the GitHub API. Add `--signer-digest <sha>` when the signing
workflow is a reusable workflow in another repository; otherwise the signer
digest is the verified commit.

It reads four fields of the binding record: `Source record`, `Verified source
revision`, `Verified configuration digest`, and `Configuration difference
basis`. Each must appear exactly once, must not be empty, and must not
contain `TODO` anywhere in its value (guidance comments `<!-- -->` on the
same line are ignored).

| Exit | Meaning |
| --- | --- |
| 0 | the artifact and the configuration file have attestations from the expected repository, workflow, ref, and verified commit, signed on a GitHub-hosted runner in the same run, and the configuration digest matches the record |
| 1 | the binding is not established: no matching attestation, another commit, another workflow or ref, a changed file, different runs, or another configuration digest |
| 2 | nothing was checked: bad arguments, an incomplete record, `gh` missing or not authenticated |

On a failure the check prints what the repository's attestations name
(commit, run, ref, signer) as a diagnostic. The diagnostic is not a
verification result.

## When the configuration differs

The check compares digests and fails on any difference. A configuration
difference that can affect the claimed property needs evidence produced for
the release configuration; then the Claim record or trial records the new
digest and the binding record copies it. A difference that cannot affect the
property needs a recorded basis in the Claim record or trial. Only then may
the binding record name the release configuration's digest, and its
`Configuration difference basis` points to that basis. Never change the
digest in the binding record without such a source.

## What the release decision record cites

The release decision is a decision record made with `/decision-record`,
under the project's release authority. This skill does not draft its
decision. The record cites, under "Evidence considered":

- the binding record `docs/releases/<version>/binding.md`, with the check
  output and who ran it
- the Claim records relied on, with their status for this source revision
  and configuration
- the qualification decisions of the routes those Claims rely on
- every exception decision for unmet requirements of this release, and its
  expiry

Its "Subject" identifies the release: version, tag, commit, artifact digest,
and configuration digest. Its "Not decided here" states that it accepts no
Claim, grants no exception, and qualifies no route.

## What a pass does not show

- That the build is reproducible.
- That a Claim holds for this release: that is the Claim's status for this
  identification, decided by the acceptance authority.
- That compiler, platform, runner image, and deployment conditions match the
  assumptions of the evidence.
- That the attestation could not have been produced by a compromised
  workflow run at the right commit. The certificate shows which workflow
  ran; the protection of that workflow (protected inputs, environment
  reviewers, tag rules) is what limits who can make it run.
