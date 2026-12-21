#!/usr/bin/env bash
# Prints, as a JSON array, the pull request's current labels plus every label
# .github/labeler.yml would apply to its changed files.
#
# CI gates test jobs on these labels. Labels applied by the labeler workflow
# use GITHUB_TOKEN, so they never trigger a new CI run, and the event payload
# of a run may predate them. Resolving them here keeps CI independent of that
# race.
set -euo pipefail

: "${GH_REPO:?}" "${PR_NUMBER:?}"

files="$(gh api --paginate "repos/${GH_REPO}/pulls/${PR_NUMBER}/files" --jq '.[].filename')"
current="$(gh api --paginate "repos/${GH_REPO}/issues/${PR_NUMBER}/labels" --jq '.[].name')"
rules="$(yq -o=json '.' .github/labeler.yml | jq -r '
  to_entries[]
  | .key as $label
  | .value[]?
  | ."changed-files"[]?
  | ."any-glob-to-any-file"?
  | select(. != null)
  | (if type == "array" then .[] else . end)
  | "\($label)\t\(.)"
')"

matched=()
while IFS=$'\t' read -r label glob; do
  [[ -n "${label}" ]] || continue
  # minimatch lets "**/" match zero directories; bash needs at least one.
  shallow_glob="${glob//\*\*\//}"
  while IFS= read -r file; do
    # shellcheck disable=SC2053 # the right-hand side is intentionally a glob
    if [[ -n "${file}" && ( "${file}" == ${glob} || "${file}" == ${shallow_glob} ) ]]; then
      matched+=("${label}")
      break
    fi
  done <<<"${files}"
done <<<"${rules}"

printf '%s\n' "${current}" "${matched[@]}" | sed '/^$/d' | sort -u | jq -R . | jq -cs .
