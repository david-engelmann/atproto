#!/usr/bin/env bash
# Compare the official lexicons on bluesky-social/atproto and
# bluesky-social/bsky with the SHAs pinned in lexicons/official-nsids.json.
# Never bumps the pins.
#
#   .github/scripts/lexicon-drift.sh [REPORT.md]
#
# Exit 0: the pins are current. Exit 3: lexicons changed upstream; the
# report (default stdout) lists them. Any other status: the check failed.
#
# This diffs the two lexicons/ trees with git. The compare API lists at
# most 300 changed files and does not say when it left some out, so it can
# miss lexicon changes once upstream is far enough ahead.
set -euo pipefail

manifest="${LEXICON_MANIFEST:-lexicons/official-nsids.json}"
base_url="${LEXICON_BASE_URL:-https://github.com/bluesky-social}"
report="${1:-/dev/stdout}"
work="$(mktemp -d)"
trap 'rm -rf "$work"' EXIT

changed=0
body="$work/report.md"
: >"$body"

check_repo() {
  local repo="$1" key="$2" pin head files dir="$work/$1"
  pin="$(jq -r ".${key}" "$manifest")"
  if [[ ! "$pin" =~ ^[0-9a-f]{40}$ ]]; then
    echo "Invalid ${key} in ${manifest}: ${pin}" >&2
    exit 1
  fi
  git init -q "$dir"
  git -C "$dir" remote add origin "${base_url}/${repo}.git"
  git -C "$dir" fetch -q --depth=1 --filter=blob:none origin "$pin"
  git -C "$dir" fetch -q --depth=1 --filter=blob:none origin HEAD
  head="$(git -C "$dir" rev-parse FETCH_HEAD)"
  files="$(git -C "$dir" diff --no-renames --name-status "$pin" "$head" -- lexicons)"
  echo "bluesky-social/${repo}: pinned ${pin:0:8}, head ${head:0:8}," \
    "$(grep -c . <<<"$files" || true) lexicon file(s) changed" >&2
  [[ -z "$files" ]] && return
  changed=1
  {
    echo "**bluesky-social/${repo}** ([\`${pin:0:8}...${head:0:8}\`](https://github.com/bluesky-social/${repo}/compare/${pin}...${head})), \`${key}\` → \`${head}\`"
    echo
    echo '```'
    echo "$files"
    echo '```'
    echo
  } >>"$body"
}

check_repo atproto sha
check_repo bsky bsky_sha

if [[ "$changed" -eq 0 ]]; then
  echo "The lexicon pins are current." >"$report"
  exit 0
fi

{
  echo "The official lexicons changed after the SHAs pinned in \`lexicons/official-nsids.json\` (A added, M modified, D deleted)."
  echo
  cat "$body"
  echo "To catch up: run \`scripts/gen-official-nsids.py ATPROTO_SHA BSKY_SHA\`, bind what changed (or add a reason to \`lexicons/coverage-skips.json\`), and update the pins quoted in the docs. \`dune build @lexicon-coverage\` checks the result."
} >"$report"
exit 3
