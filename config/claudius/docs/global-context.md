# Global instructions

Home Manager links `global_context.toml` and the public rules. It skips context updates on each
machine until the owner explicitly enables them after migration. This is independent of settings,
permissions and skills.

## Prepare a migration

1. Use the default profiles. Review instruction paths, imports, fallback files, duplicate policies
   and overrides for each agent in every workspace with custom settings. Look for equivalent
   instructions under different headings as well. Resolve conflicts before enabling sync. Get
   explicit approval for any edits to existing text outside the managed sections.
2. Keep optional private inputs only in `~/.config/claudius/rules.private/` at runtime. Use real
   directories with mode `0700` and Markdown files with mode `0600`. Never put them in a checkout,
   build input or log. Use `shared/` only for material approved for every reader. Other supported
   scopes are `claude-code/`, `codex/`, `antigravity/` and `opencode/`. Check OpenCode's fallback to
   Claude instructions before using Claude-only rules. Gemini-only rules cannot be isolated.
3. Back up the original files privately, including their permissions and a record of absent files.
   Check the backup. From a small trusted workspace outside the destination directories and their
   ancestors, preview `claudius context sync --global --agent all --dry-run`. Repeat the preview in
   workspaces with their own discovery settings. A preview covers only the current workspace.

## Migrate once per machine

Only after approval, run `claudius context sync --global --agent all --backup`. Inspect the result
locally. Ensure each agent reads the three rules once and recognizes the `persist-directive` skill.

| Reader                 | Default managed file                              |
| ---------------------- | ------------------------------------------------- |
| Claude Code            | `~/.claude/CLAUDE.md`                             |
| Codex                  | `~/.codex/AGENTS.md`                              |
| Gemini and Antigravity | `~/.gemini/GEMINI.md`                             |
| Antigravity only       | `~/.gemini/config/AGENTS.md` for dedicated inputs |
| OpenCode               | `~/.config/opencode/AGENTS.md`                    |

Run `claudius context sync --global --agent all --check`. Once the migration is verified,
`claudius-global-context enable` checks again without editing instructions and records enrollment in
`~/.local/state/claudius/context-sync.enabled`. Use the command to enroll each machine. Never copy
the enrollment file between machines.

## Updates and recovery

After linking the new generation, Home Manager runs `claudius-global-context activate` as the user.
The helper uses an empty working directory under local state. It requires existing managed sections,
runs the pinned CLI with `context sync --global --agent all`, then repeats with `--check`. It
suppresses CLI output and restores enrollment only on success. Review workspaces separately when
their settings change.

Use `claudius-global-context disable` to suspend updates. If sync stops, inspect the affected files,
private inputs, permissions and recovery copies locally. Restore from the protected backup when
necessary. Switching generations alone cannot restore mutable files. Repeat the preview and
verification before enabling updates again.
