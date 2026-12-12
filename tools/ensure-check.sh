#!/usr/bin/env bash
set -euo pipefail

# Usage: bash tools/ensure-check.sh {linux-release|all} <commit-sha>
# Wait for the latest run of this workflow that checked the caller's commit.
check=$1
commit=$2
# Limit the wait to 10 minutes for Linux or 15 minutes for all platforms.
case "$check" in
  linux-release) wait_seconds=600 ;;
  all) wait_seconds=900 ;;
  *) echo "::error::Unknown check: $check"; exit 1 ;;
esac
[[ "$commit" =~ ^[0-9a-f]{40}$ ]] || { echo "::error::Expected a full commit SHA."; exit 1; }

api="repos/$GH_REPO/actions"
workflow="$api/workflows/R-CMD-check-$check.yaml"

# GitHub filters by workflow and head SHA. Push and manual runs check that SHA;
# a pull request can check a synthetic merge commit instead. Of the matching
# runs, take the newest ID, even if an older run was successful.
run_id=$(gh api --method GET --paginate "$workflow/runs" -f head_sha="$commit" -F per_page=100 |
  jq -rs '[.[].workflow_runs[] | select(.event == "push" or .event == "workflow_dispatch")] | max_by(.id).id // empty')

# Dispatch accepts a branch or tag. Keep the ID returned by GitHub so we
# follow this specific run even if someone starts another one afterwards.
if [[ -z "$run_id" ]]; then
  run_id=$(gh api --method POST "$workflow/dispatches" -H 'X-GitHub-Api-Version: 2026-03-10' \
    -f ref="$GITHUB_REF_NAME" --jq '.workflow_run_id')
fi

url="$GITHUB_SERVER_URL/$GH_REPO/actions/runs/$run_id"
echo "Waiting for $url ($commit)"
# A queued or running check can still succeed. Once it finishes, its
# conclusion decides whether the calling workflow can continue.
deadline=$((SECONDS + wait_seconds))
while :; do
  state=$(gh api "$api/runs/$run_id" --jq '[.head_sha, .status, (.conclusion // "")] | @tsv')
  read -r actual_sha status conclusion <<< "$state"
  # The branch or tag may have moved between lookup and dispatch.
  # Stop before using a result for a different commit.
  [[ "$actual_sha" == "$commit" ]] || { echo "::error::Expected $commit, got $actual_sha: $url"; exit 1; }
  [[ "$status" != completed ]] || break
  if (( SECONDS >= deadline )); then echo "::error::Timed out waiting for $url"; exit 1; fi
  sleep 15
done
[[ "$conclusion" == success ]] || { echo "::error::$check ended with $conclusion: $url"; exit 1; }

# All platforms only needs to pass. For Linux R-release, downstream jobs
# also need the producing run ID and the ID of its unexpired package artifact.
if [[ "$check" == linux-release ]]; then
  artifact=$(gh api --method GET "$api/runs/$run_id/artifacts" -f name=checked-package \
    --jq '.artifacts[] | select(.expired == false) | .id')
  [[ "$artifact" =~ ^[0-9]+$ ]] || { echo "::error::No available checked-package artifact: $url"; exit 1; }
  printf 'artifact-id=%s\nartifact-run-id=%s\n' "$artifact" "$run_id" >> "$GITHUB_OUTPUT"
fi
