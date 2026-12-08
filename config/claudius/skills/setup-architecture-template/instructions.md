# Setup Architecture Template

Expand an approved architecture template into a new or existing repository and
verify that every file arrived unchanged.

`$ARGUMENTS`:

- `source=<path>`: the approved template directory (required)
- `manifest=<path>`: the SHA-256 manifest that records the approved identity
  of each template file (required)
- `prefix=<path>`: optional; the path prefix under which the manifest lists
  the template files, when the manifest was written from another root or also
  covers other trees, such as a translation

If `source` or `manifest` is missing, ask for it. Never guess a path and never
search the user's home directory for a template or a manifest. The template
is not stored in this skill.

## Authority and limits

- The user's approval of the template is recorded elsewhere, with the
  manifest. This skill checks file identities against that manifest. It does
  not approve the template, decide that it fits the project, or record any
  decision.
- Copy without transformation: no reformatting, no line-ending or encoding
  change, no renaming. The template's own procedures (for example
  `.agents/skills/*/SKILL.md`) are copied as they are. Do not convert them into
  another skill format, rewrite them for an agent, or merge them with other
  skills. In the target project they are protected inputs and stay byte
  identical.
- Never overwrite an existing file. A conflict stops the run before anything
  is copied.
- The identity manifest of protected inputs belongs to
  `/setup-assurance-governance components=protected-inputs`. This skill only
  proposes lines for it.

## Existing Configuration Policy

Before changing an existing repository file, inspect the current content and ask the user to confirm the proposed change. This applies even when the change is additive, such as merging config keys, appending CI steps, adding package scripts, normalizing workflow names, or updating tool versions.

Do not ask when creating a missing file from this skill's template or when the user explicitly requested applying all changes without confirmation. Preserve project-specific settings and avoid replacing entire files unless the user approves that replacement.

When an existing file is involved, present a concise change plan before editing:

- `file`: target path
- `current_state`: what exists and whether this skill owns it
- `operation`: `skip`, `merge`, `update`, `replace`, or `create-adjacent`
- `proposed_delta`: exact setting, block, command, or path change to add or modify
- `risk`: compatibility, policy, or behavior risk
- `question`: the approval needed from the user

Default to `skip` or `merge`. Use `replace` only when the user explicitly
approves replacing that file.

If the user explicitly requested applying all changes without confirmation, do
not wait for approval after presenting the plan. Still follow the plan, preserve
project-specific settings, and do not use `replace` unless the user explicitly
allowed replacement.

Otherwise, if multiple existing files are affected, batch them in one plan and
wait for approval before editing any of them.

For this skill, a template file that already exists in the target is always
`skip`: the expansion refuses to overwrite it. Report the existing file and
its difference from the template; merging the two is the user's work.

## Steps

### 1. Confirm the inputs

Confirm with the user:

- the template directory and the manifest, as given
- the prefix, if the manifest lists the files under another root. Read the
  manifest and show the user the distinct leading directories; do not choose
  among several trees (for example an original and a translation) yourself
- the destination: the root of the target repository

The manifest must list exactly the files of the template under the prefix. If
the approved identities are spread over several manifests, for example after
a later approved revision of one file, ask the user for the single manifest
that records the current approved set. Do not merge manifests yourself.

### 2. Verify the source

Run the script from the skill directory without installing it:

```sh
bash <skill-dir>/assets/template-expand.sh.template \
  --source "<template dir>" --manifest "<manifest>" [--prefix "<prefix>"] \
  --verify-only
```

`<skill-dir>` is the directory this skill was loaded from. With the shared
configuration it is `setup-architecture-template/` under `~/.claude/skills/`
(Claude Code), `~/.agents/skills/` (Codex), `~/.config/opencode/skills/`
(OpenCode), or `~/.gemini/config/skills/` (Antigravity). If you cannot read
or run files there, for example in a sandbox confined to the workspace, do
not work around the restriction. Print the exact commands of Steps 2 and 4
for the user to run and ask for their output, or propose copying the script
into the repository (for example as `scripts/template-expand.sh`) as a
separate change.

It fails, and copies nothing, when:

- a template file's SHA-256 differs from the manifest
- a manifest entry has no file in the template
- the template holds a file that the manifest does not list (a top-level
  `.git` directory is skipped and reported)
- the template holds a symbolic link or a special file
- a manifest path is absolute, contains `..` or `.` components, or is not
  canonical, also after the prefix is removed
- a manifest line is malformed, uses CRLF, uses an escaped name, or repeats a
  path
- the manifest selects no entry, or neither `sha256sum` nor `shasum` exists

Report any failure to the user as it is. Do not edit the template, the
manifest, or the prefix to obtain a pass.

### 3. Check the destination

List the files of the template that already exist in the destination. If any
exist, stop and report them with their differences. The script refuses the
whole expansion in that case.

### 4. Expand

```sh
bash <skill-dir>/assets/template-expand.sh.template \
  --source "<template dir>" --manifest "<manifest>" [--prefix "<prefix>"] \
  --dest "<repository root>"
```

The script verifies the source again, refuses if any destination path or a
parent of one exists as a file or a symbolic link, copies each file with its
executable bit, verifies every copy against the manifest, and removes what it
created if any copy or check fails. On success it prints one
`<sha256>  <path>` line per file, relative to the destination.

### 5. Propose the protected-input identities

Show the printed lines to the user as candidates for
`docs/assurance/protected-inputs.sha256`. That file and
`scripts/protected-inputs-check.sh` are set up by
`/setup-assurance-governance components=protected-inputs`. Do not create or
edit them here. Adding the lines is a separate, clearly labeled change for
human review, and belongs after the project's gates exist.

### 6. Finish cleanly

Summarize:

- the template, manifest, and prefix used, and the number of files verified
- the files copied, or the failures that stopped the run
- the candidate identity lines
- follow-ups:
  - `/setup-assurance-governance` for the record formats and the
    protected-input manifest
  - `/adr` for decisions that depart from the template
  - `/add-invariant` for the project's first invariants
  - `/check-tcb` before each pull request that touches protected inputs
- that the template's design rules may conflict with generic rules in an
  agent's configuration. Inside the target project, its own `AGENTS.md` and
  design principles govern; report each conflict you notice instead of
  resolving it

## Important Notes

- Verifying identities shows that the files are the ones the manifest lists.
  It does not show that the manifest records an approval, that the template
  suits the project, or that the project meets any requirement.
- The script was run on macOS (bash 3.2, BSD tools, with `sha256sum` and with
  only `shasum`) and on Linux (bash 5, GNU coreutils) against fixtures with
  spaces and non-ASCII names, CRLF content, a tampered file, an extra file, a
  missing file, an existing destination file, a symbolic link in the
  destination path, and path traversal in the manifest.
- Names that contain a newline or a backslash are not supported.
