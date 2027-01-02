#!/usr/bin/env bash
# Closes the open pull requests whose whole change is already in HEAD, which is
# what is left when their work reached master in a squash of another pull request.
# Run it from a full clone, on a clean checkout of master. --dry-run closes none.
#
# A change is in HEAD when merging it gives HEAD's files again. Where it can't be
# merged, as both sides wrote the same lines and master then went on next to them,
# each place that it touches has to read in HEAD as it does in the pull request,
# up to one line around it: its added lines there and its removed lines gone.
# Anything less stays open, since one missing line may be the one that matters.
set -euo pipefail

repo=${GITHUB_REPOSITORY:-alii/arc}
dry_run=${1:-}
patch=$(mktemp)
trap 'rm -f "$patch"' EXIT

landed() { # <commit>
  local base merged status=0
  base=$(git merge-base HEAD "$1") || return 1
  merged=$(git merge-tree --write-tree HEAD "$1") || status=$?
  case $status in
    0) [ "$merged" = "$(git rev-parse 'HEAD^{tree}')" ] ;;
    1)
      git diff --binary "$base" "$1" > "$patch"
      git apply --cached --check --reverse -C1 "$patch" 2> /dev/null
      ;;
    *)
      echo "::error::git merge-tree failed on $1" >&2
      exit 1
      ;;
  esac
}

refs=$(gh api --paginate "repos/$repo/pulls?state=open&per_page=100" \
  --jq '.[].number | "+refs/pull/\(.)/head:refs/landed/\(.)"')
[ -n "$refs" ] || exit 0
# shellcheck disable=SC2086 # one argument for each pull request
git fetch --quiet origin $refs

for ref in $refs; do
  pr=${ref##*/}
  if ! landed "refs/landed/$pr"; then
    echo "#$pr stays open"
    continue
  fi
  reopened=$(gh api --paginate "repos/$repo/issues/$pr/events?per_page=100" --jq '.[] | select(.event == "reopened") | .id')
  if [ -n "$reopened" ]; then
    echo "#$pr is on master, but somebody reopened it, so it stays open"
    continue
  fi
  echo "#$pr is on master"
  [ "$dry_run" = --dry-run ] && continue
  gh api --silent -X PATCH "repos/$repo/pulls/$pr" -f state=closed
  gh api --silent "repos/$repo/issues/$pr/comments" \
    -f body="Closed because master already has everything this changes, as of $(git rev-parse HEAD). If that's wrong, reopen it and it will be left alone."
done
