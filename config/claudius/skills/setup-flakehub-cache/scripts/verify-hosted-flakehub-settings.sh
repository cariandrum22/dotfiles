#!/usr/bin/env bash
# Read-only. Run from a checkout of OWNER/REPO. Never enable shell tracing.
set -euo pipefail
unset GH_DEBUG
repo=${1:-}
prefix=${2:-}
if [[ $# != 2 || ! $repo =~ ^[A-Za-z0-9-]+/[A-Za-z0-9_.-]+$ || ! $prefix =~ ^[A-Z][A-Z0-9_]*$ || ${prefix}_ == GITHUB_* ]]; then
  echo "usage: $0 OWNER/REPO ENV_PREFIX" >&2
  exit 2
fi
base="repos/$repo"
variable="${prefix}_FLAKEHUB_CACHE"
status=0

block() {
  echo "BLOCK writer: $1"
  if ((status == 0)); then status=1; fi
}

# Filter before printing or storing anything. A denied query is not an empty list.
read_api() {
  if ! result="$(gh api --method GET --paginate "$base$1" | jq -sce "$2")"; then
    echo "UNKNOWN $1" >&2
    status=2
    result=null
  fi
  printf '%s %s\n' "$base$1" "$result"
}

read_api "" '.[0] | select(.default_branch and .visibility) | {visibility,default_branch}'
branch="$(jq -er '.default_branch' <<<"$result")" || exit 2
escaped="$(jq -nr --arg branch "$branch" '$branch | @uri')"
read_api "/branches/$escaped" '.[0] | {protected,sha:.commit.sha}'
[[ $(jq '.protected' <<<"$result") == true ]] || block "default branch unprotected or unknown"

# Classic protection and active rules can supply complementary requirements.
# Absence of the optional classic endpoint supplies no evidence.
classic=null
if protection="$(gh api --method GET "$base/branches/$escaped/protection" 2>/dev/null)"; then
  classic="$(jq -ce '{
    approvals: (.required_pull_request_reviews.required_approving_review_count // 0),
    checks: ([.required_status_checks.contexts[]?, .required_status_checks.checks[]?.context] | unique)
  }' <<<"$protection")" || exit 2
fi
echo "Classic protection: $classic"
read_api "/rules/branches/$escaped" '[.[][] |
  if .type == "pull_request" then
    {type, approvals: (.parameters.required_approving_review_count // 0)}
  elif .type == "required_status_checks" then
    {type, checks: [.parameters.required_status_checks[]?.context]}
  else {type} end]'
effective="$(jq -c --argjson classic "$classic" '
  [.[]?, $classic] | {
    approvals: ([.[].approvals | numbers] | max // 0),
    checks: ([.[].checks[]? | strings | select(test("\\S"))] | unique)
  }' <<<"$result")" || exit 2
echo "Default branch requirements: $effective"
if ! jq -e '.approvals >= 1' <<<"$effective" >/dev/null; then
  block "at least one approving review required on the default branch"
fi
if ! jq -e '.checks | length > 0' <<<"$effective" >/dev/null; then
  block "at least one required status check needed on the default branch"
fi

read_api "/actions/permissions" '.[0] | {sha_pinning_required}'
[[ $(jq '.sha_pinning_required' <<<"$result") == true ]] || echo "REVIEW SHA pinning"
read_api "/actions/oidc/customization/sub" '.[0] | {use_immutable_subject,sub_claim_prefix,include_claim_keys,use_default}'
for kind in variables secrets; do
  read_api "/actions/$kind?per_page=100" "[.[] | .${kind}[] | .name]"
  if jq -e --arg key "$variable" 'index($key) != null' <<<"$result" >/dev/null; then
    echo "REVIEW existing $kind name $variable"
  fi
done

read_api "/environments?per_page=100" '[.[].environments[] | {name,deployment_branch_policy,protection_rules}]'
environments=$result
for name in flakehub-cache-writer flakehub-cache-reader; do
  if ! jq -e --arg name "$name" 'any(.[]?; .name == $name)' <<<"$environments" >/dev/null; then
    block "missing or unknown environment $name"
  fi
done

while IFS= read -r environment; do
  name="$(jq -r '.name | @uri' <<<"$environment")"
  read_api "/environments/$name/secrets?per_page=100" '[.[].secrets[].name]'
  if [[ $name == flakehub-cache-* && $result != '[]' ]]; then
    block "$name secrets present or unknown"
  fi
  if [[ $(jq '.deployment_branch_policy.custom_branch_policies' <<<"$environment") == true ]]; then
    read_api "/environments/$name/deployment-branch-policies?per_page=100" '[.[].branch_policies[] | {name,type}]'
    if [[ $name == flakehub-cache-writer ]] && ! jq -e --arg branch "$branch" '. == [{name:$branch,type:"branch"}]' <<<"$result" >/dev/null; then
      block "writer policy must allow exactly the default branch"
    fi
  elif [[ $name == flakehub-cache-writer ]]; then
    block "writer requires a custom default-branch-only policy"
  fi
done < <(jq -c '.[]?' <<<"$environments")

echo "REVIEW FlakeHub App access, cache authorization and external IAM trust separately"
script_dir="$(cd -- "$(dirname -- "$0")" && pwd)"
python=python3
if command -v python3.15 >/dev/null; then python=python3.15; fi
"$python" -I -B "$script_dir/../assets/flakehub-cache-check.py.template" --preflight || status=2
exit "$status"
