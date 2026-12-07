## CI Policy - GitLab CI/CD

> This document extends `ci-policy-common.md`. Read that baseline first; everything in it
> applies to a GitLab pipeline unchanged.
>
> Verification status: the keywords below were checked against the GitLab CI/CD YAML
> reference (<https://docs.gitlab.com/ci/yaml/>). The example pipeline was not run on a
> GitLab runner, and no setup skill generates `.gitlab-ci.yml`. Validate a pipeline with
> the CI Lint tool of the project before relying on it.

### Pipeline Requirements

1. **When pipelines run.** A `workflow:rules` block runs a pipeline for merge requests
   and for the default branch. Rules that match both a branch and its merge request
   create duplicate pipelines; the block below does not.
2. **Pinned images.** Every `image:` and every `services:` entry names an exact version
   and a digest: `<image>:<version>@sha256:<digest>`. `latest` and a bare major version
   are not pins. Resolve the digest from the registry, for example with
   `docker buildx imagetools inspect <image>:<version>`; do not write it from memory.
3. **Pinned includes.** `include:project` uses a full commit SHA as `ref`. A component
   is included with an exact version.
4. **Check-only and fail-closed.** No job commits or pushes fixes. A gating job does not
   set `allow_failure: true`; the default for a job that is not manual is `false`, keep
   it. No `|| true` in a script.
5. **Timeout.** Every job has `timeout:`. A job-level value takes precedence over the
   project setting.
6. **Superseded pipelines.** Validation jobs set `interruptible: true` so that a newer
   pipeline of the same merge request can cancel them. The default is `false`. Deploy
   jobs stay non-interruptible and use `resource_group` to run one at a time.
7. **Rules.** Use `rules:`. Do not use `only:` and `except:` in new configuration.
8. **Secrets.** Sensitive values are protected CI/CD variables or come from an
   external secrets provider; `variables:` in the YAML file is for non-sensitive
   configuration. Cloud access uses `id_tokens:` with an explicit `aud`, not a stored
   long-lived key.
9. **Retries.** `retry` stays at its default of `0` for gating jobs. A flaky gate is
   fixed, not retried.

### Example Pipeline

The jobs run the same commands as the local gate. In a Nix Flake project that is the dev
shell, so the tool versions are the ones of `flake.lock`. Replace the image placeholders
with pinned references.

```yaml
workflow:
  rules:
    - if: $CI_PIPELINE_SOURCE == "merge_request_event"
    - if: $CI_COMMIT_BRANCH == $CI_DEFAULT_BRANCH

stages:
  - validate
  - test
  - security

variables:
  # The commit message lint and the secret scan read the whole history.
  GIT_DEPTH: "0"

lint:
  stage: validate
  image: <nix image>:<version>@sha256:<digest>
  timeout: 30 minutes
  interruptible: true
  script:
    - >-
      nix --extra-experimental-features 'nix-command flakes' develop -c
      pre-commit run --all-files --show-diff-on-failure

secrets:
  stage: validate
  image: <nix image>:<version>@sha256:<digest>
  timeout: 15 minutes
  interruptible: true
  script:
    - |
      if [ "$(git rev-parse --is-shallow-repository)" != "false" ]; then
        echo "The clone is shallow. Set GIT_DEPTH to 0." >&2
        exit 1
      fi
    - >-
      nix --extra-experimental-features 'nix-command flakes' develop -c
      gitleaks git --redact --no-banner

test:
  stage: test
  image: <language image>:<version>@sha256:<digest>
  timeout: 30 minutes
  interruptible: true
  script:
    - <frozen install command>
    - <test command, which is also the coverage gate>
  artifacts:
    when: always
    expire_in: 30 days
    reports:
      junit: <path to the JUnit report>

trivy:
  stage: security
  image:
    name: aquasec/trivy:0.77.0@sha256:6c905f47039ccead7e05e9c452b9a880e02d5a410d7eb6b70fa71fd9f7f54a36
    entrypoint: [""]
  timeout: 15 minutes
  interruptible: true
  script:
    - >-
      trivy fs --scanners vuln,misconfig --severity HIGH,CRITICAL --exit-code 1
      --ignorefile .trivyignore.yaml .
```

- `GIT_DEPTH: "0"` fetches the complete history; new projects default to a depth of 20.
  The `secrets` job checks the result
  and fails on a shallow clone, because a history scan of a shallow clone passes without
  having seen the history.
- The `test` job has no `coverage:` regular expression as its gate. The test command
  fails below the thresholds of `code-coverage-policy.md`. A `coverage:` expression may be
  added for display; it must start and end with `/`.
- Commit message lint for a merge request uses the same commitlint configuration as the
  hooks: lint the range from `$CI_MERGE_REQUEST_DIFF_BASE_SHA` to `$CI_COMMIT_SHA`, fail
  when the range is empty, and lint `$CI_MERGE_REQUEST_TITLE` from stdin, not with
  `--edit`. No skill generates this job yet. The variable names are from the GitLab
  predefined variables reference; the job was not run.

### Vulnerability Scanning

The Trivy policy is the one of `ci-policy-github-actions.md` and
`linter-policy-terraform.md`:

- HIGH and CRITICAL findings fail the job (`--exit-code 1`); without that flag Trivy
  exits 0 on findings.
- `--scanners vuln,misconfig`. gitleaks is the only secrets scanner.
- Ignores are entries in `.trivyignore.yaml` with a `statement` and, when they wait for a
  fix, `expired_at`. The file must exist; Trivy stops with an error when the named ignore
  file is missing.
- The image is pinned by version and digest. The `entrypoint: [""]` override is needed
  because the image's entrypoint is the `trivy` binary.

Do not add a second secrets scanner or a second dependency scanner next to these.

### Local Execution

The current GitLab Runner command reference lists no `gitlab-runner exec` command. Do
not document local job execution with it. Run the gate locally with the same commands the
jobs run (`nix develop -c pre-commit run --all-files`, the test command), and validate
the YAML with the CI Lint tool of the project.

### Do Not

- Do NOT use an image without a version and digest, and never `latest`.
- Do NOT set `allow_failure: true` on a job that gates a merge.
- Do NOT print a secret variable in a script.
- Do NOT mount the Docker socket of the host into a job or run a privileged runner for
  jobs of untrusted merge requests.
- Do NOT cache a directory whose content decides a gate.
