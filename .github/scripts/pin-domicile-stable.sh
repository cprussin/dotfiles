#!/usr/bin/env bash
# In flake.lock, point the `domicile` input at the newest commit of domicile's
# `stable` that is safe to deploy, and refresh the Claude desktop apt indexes.
#
#   .github/scripts/pin-domicile-stable.sh
#
# Safe:
#
# - Its own push moved `stable` and filled domicile's Nix cache.  A commit
#   `stable` skipped, for running the slow checked engine, is in its history
#   all the same once a later one moves it.
# - The builds and tests of its push to main passed.  `stable` moves before
#   they end, and the next push cancels them, so an older commit than the tip
#   is often the newest that qualifies.
#
# - Claude desktop opens on it.
#
# The indexes are refreshed even when no commit qualifies: the vendor changes
# them under the lock, which then fails every eval.
#
# Sets the step output `title` to the commit title for what changed, and leaves
# it unset when nothing did.  Sets `unopened` to a commit Claude desktop didn't
# open on.  Needs `gh`, `jq` and `nix`.
set -euo pipefail

REPO=cprussin/domicile
CHECKS='["Nix build","Cargo test","Turbo test","End to end"]'

nix flake update claude-desktop-apt-amd64 claude-desktop-apt-arm64
title="Refresh the Claude desktop apt index lock"
indexes="$(cat flake.lock)"

current="$(jq -r '.nodes.domicile.locked.rev' flake.lock)"
status="$(gh api "repos/$REPO/compare/$current...stable" --jq .status)"
case "$status" in
  (ahead | identical) ;;
  (*) echo "stable is $status, not ahead of the pinned ${current:0:7}" >&2; exit 1 ;;
esac

# Whether commit $1 is safe to deploy.
safe() {
  local runs stable
  runs="$(gh api "repos/$REPO/actions/runs?head_sha=$1&event=push&per_page=100" \
    --jq '[.workflow_runs[] | {id, name, conclusion}]')"
  # "Pinned engine" is the slowest and mostly canceled, so only its failure
  # counts.
  jq -e --argjson checks "$CHECKS" '
    . as $runs
    | all($checks[]; . as $check
        | any($runs[]; .name == $check and .conclusion == "success"))
      and all($runs[]; .name != "Pinned engine" or .conclusion != "failure")
  ' >/dev/null <<<"$runs" || return 1
  stable="$(jq -r 'first(.[] | select(.name == "Stable") | .id) // empty' <<<"$runs")"
  [ -n "$stable" ] || return 1
  # Skipped when the run left `stable` where it was.
  gh api "repos/$REPO/actions/runs/$stable/jobs?per_page=100" |
    jq -e 'any(.jobs[]; (.name | startswith("nix-cache")) and .conclusion == "success")' >/dev/null
}

pin=""
commits="$(gh api "repos/$REPO/commits?sha=stable&per_page=100" --jq '.[].sha')"
for sha in $commits; do
  [ "$sha" != "$current" ] || break
  if safe "$sha"; then
    pin="$sha"
    break
  fi
  echo "${sha:0:7} is not ready"
done

if [ -n "$pin" ]; then
  # `--override-input` also records the commit as the input's own URL, so put
  # back the `stable` that flake.nix names.
  original="$(jq -c '.nodes.domicile.original' flake.lock)"
  nix flake lock --override-input domicile "github:$REPO/$pin"
  jq --argjson original "$original" '.nodes.domicile.original = $original' \
    flake.lock >flake.lock.new
  mv flake.lock.new flake.lock
  nix flake lock --no-update-lock-file
  if env -u GH_TOKEN .github/scripts/open-claude-desktop.sh; then
    title="Pin domicile stable ${pin:0:7}"
  else
    printf '%s\n' "$indexes" >flake.lock
    echo "unopened=${pin:0:7}" >>"${GITHUB_OUTPUT:-/dev/null}"
  fi
else
  echo "nothing newer than ${current:0:7} is ready"
fi

if git diff --quiet -- flake.lock; then
  echo "flake.lock is current"
else
  echo "$title"
  echo "title=$title" >>"${GITHUB_OUTPUT:-/dev/null}"
fi
