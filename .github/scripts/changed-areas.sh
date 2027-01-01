#!/usr/bin/env bash
# Reads changed paths on stdin, one per line, and prints which test suites to
# run as `backend=<bool>` and `frontend=<bool>`.
#
# Fails safe: an unrecognised path, or no paths at all, runs both suites.
set -euo pipefail

# Prints the suites one path affects: backend, frontend, both or none.
# The first matching pattern wins.
area_of() {
  case "$1" in
    # contract/ is read by both test suites, so a change can break either.
    contract/* | .github/*) echo both ;;
    *.md) echo none ;;
    backend/*) echo backend ;;
    frontend/*) echo frontend ;;
    # Not an input to either suite. The Dockerfile is only exercised on push.
    browser-automation/* | Dockerfile | .gitignore) echo none ;;
    *) echo both ;;
  esac
}

# One area per changed path.
areas() {
  local path
  while IFS= read -r path; do
    if [[ -n "$path" ]]; then area_of "$path"; fi
  done
}

found="$(areas)"

# Succeeds if the suite named by $1 has to run.
needed() {
  [[ -z "$found" ]] || grep -qxE "$1|both" <<<"$found"
}

for suite in backend frontend; do
  if needed "$suite"; then echo "$suite=true"; else echo "$suite=false"; fi
done
