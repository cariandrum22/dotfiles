# Stylelint (`stylelint` component)

Add stylelint as the linter for hand-written CSS and SCSS, with a strict
`.stylelintrc.yml`, the `lint:css` gate, and the `stylelint` hook.

Component `stylelint` of `/setup-typescript-quality`. The Existing Configuration Policy in
the skill's `instructions.md` applies to every step below. Package-manager
detection, hook wiring, and CI follow [gates.md](gates.md).

## Responsibility split with Biome

Biome also formats and lints CSS and SCSS. On one surface:

- Formatting belongs to the surface's formatter (Biome, or Prettier on a
  surface that keeps Prettier). stylelint does not format: its stylistic rules
  were removed in stylelint 16, and this config adds none.
- Linting belongs to stylelint once this component is selected. Biome's CSS
  linter is then turned off (`css.linter.enabled: false`, see
  [biome.md](biome.md) step 2), so no problem is reported twice.
- Without this component, Biome's recommended CSS rules are the stylesheet
  lint. Select `stylelint` only when the surface needs what Biome does not
  provide: an enforced property order, design-token enforcement for colors,
  fonts, and sizes, selector specificity and nesting limits, class naming
  patterns, or SCSS-specific rules.

Do not add this component to a surface whose styles are written only with
PandaCSS or another CSS-in-JS API; there are no stylesheets to lint.

## Steps

### 1. Find the stylesheets

List the tracked stylesheets (`git ls-files '*.css' '*.scss'`), leaving out
generated and vendored files. Choose the narrowest glob that covers all of
them. This glob is `<stylesheet-glob>` below.

| Layout | `<stylesheet-glob>` |
|---|---|
| Vite, React, or similar frontend | `src/**/*.{css,scss}` |
| React Router framework mode | `app/**/*.{css,scss}` |
| Rails asset directory | `app/assets/stylesheets/**/*.{css,scss}` |

If no stylesheet exists, stop: the gate would fail on an empty file set, and
that failure is correct. Do NOT add `--allow-empty-input`.

### 2. Install packages

If any of these is missing from `devDependencies`, tell the user to add them
with the "add an exact dev dependency" command from [gates.md](gates.md):

```text
stylelint stylelint-config-standard-scss stylelint-order stylelint-declaration-strict-value
```

`stylelint-config-standard-scss` must match the major version of `stylelint`
(its peer dependency names one major). Do NOT run the install command
yourself.

### 3. Create `.stylelintrc.yml`

If no stylelint config exists, create `.stylelintrc.yml` in the surface root
from [stylelintrc.yml.template](../assets/stylelint/stylelintrc.yml.template).
The template also lints plain `.css` files.

If a Stylelint config already exists (`.stylelintrc*` or `stylelint.config.*`),
inspect it and ask the user before changing it. Merge missing rules and plugins
without replacing project-specific syntax, ignore patterns, or framework
overrides.

What the template enforces:

- `stylelint-config-standard-scss` as the base.
- Flat specificity: no ID selectors, at most three compound selectors, nesting
  depth three, no `!important`.
- Design tokens: colors, fonts, `z-index`, and `border-radius` must be
  variables or functions (`stylelint-declaration-strict-value`).
- Composition: no `@extend`; Sass built-ins are called through their modules.
- Property order by group (`stylelint-order`).
- Every `stylelint-disable` comment must name an enabled rule, still suppress
  something, and carry a reason (`reportNeedlessDisables`,
  `reportInvalidScopeDisables`, `reportDescriptionlessDisables`).

### 4. Add the scripts

Add the scripts that are absent. Do not overwrite existing scripts with the
same names; report the mismatch and ask the user how to proceed.

```json
{
  "scripts": {
    "lint:css": "stylelint \"<stylesheet-glob>\" --max-warnings=0",
    "lint:css:fix": "stylelint \"<stylesheet-glob>\" --fix"
  }
}
```

- `lint:css` is the gate. Keep the glob inside escaped double quotes so that
  stylelint expands it, the same way on every shell.
- `--max-warnings=0` makes rules configured with warning severity fail.
- Do not add `--allow-empty-input`, `--quiet`, or `--cache` to the gate.
- `lint:css:fix` is a developer command.

### 5. Add the hook

Wire the hook as described in [gates.md](gates.md) section 3:

- Nix git-hooks.nix: [hooks.nix.template](../assets/stylelint/hooks.nix.template)
- pre-commit: [pre-commit-hooks.yaml.template](../assets/stylelint/pre-commit-hooks.yaml.template)

Hook added:

- **stylelint**: runs `<pm-run> lint:css`.

### 6. Add to CI

Follow [gates.md](gates.md) section 4. When CI does not run the repository
hooks and `.github/workflows/ci.yml` exists, inspect it and ask the user before
changing it. Add this step to the lint job only when there is no equivalent
stylesheet lint step. Do NOT duplicate an existing stylelint or `lint:css`
step. Preserve the existing workflow triggers, jobs, dependency setup, and job
structure unless the user approves changing them:

```yaml
- name: Lint stylesheets
  run: <pm-run> lint:css
```

### 7. Validate

Run `<pm-run> lint:css` and do the gate proof in [gates.md](gates.md)
section 5. A missing config (exit code 78) and a glob that matches no file
(exit code 1) both fail; treat either as a setup error to fix, not as a state
to suppress. List existing violations for the user; `<pm-run> lint:css:fix`
fixes the fixable ones.
