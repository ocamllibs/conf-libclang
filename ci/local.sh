#!/bin/bash
# Runs the CI locally with Docker, in a copy of the working tree:
#   ci/local.sh [-j JOBS] [REGEX]
# runs the generate job in debian:13, then the jobs of _ci/jobs.tsv whose
# name matches REGEX (default: all), JOBS at a time (default 2). Logs and a
# summary are written in $LOCAL_CI_DIR (default ./_local_ci).
set -euo pipefail

jobs=2
if [ "${1:-}" = -j ]; then jobs=$2; shift 2; fi
filter=${1:-.}
src=$(cd "$(dirname "$0")/.." && pwd)
out=${LOCAL_CI_DIR:-$src/_local_ci}
work=$out/src
mkdir -p "$out/logs"
rm -rf "$work"
mkdir -p "$work"
# Copy the tracked and untracked files (not the ignored ones)
(cd "$src" && git ls-files -co --exclude-standard -z) |
  (cd "$src" && xargs -0 cp --parents -t "$work")
(cd "$work" && git init -q && git add -A &&
  git -c user.name=ci -c user.email=ci@localhost commit -qm local)

echo "generate"
docker run --rm -v "$work:/w" -w /w -e OPAM_VERSION=2.6.1 debian:13 bash -ec '
  export DEBIAN_FRONTEND=noninteractive
  apt-get update -qq
  apt-get install -qq -y --no-install-recommends ca-certificates curl git \
    gcc libc6-dev ocaml-nox ocaml-findlib ocaml-dune libstdcompat-ocaml-dev \
    >/dev/null
  git config --global --add safe.directory /w
  dune build --root . ./generate.exe
  ./_build/default/generate.exe --ci
  if [ -n "$(git status --porcelain -- "conf-libclang.*")" ]; then
    git status --short -- "conf-libclang.*"
    echo "The opam files are not up to date" >&2; exit 1
  fi
  curl -sSfL -o _ci/opam \
    https://github.com/ocaml/opam/releases/download/$OPAM_VERSION/opam-$OPAM_VERSION-x86_64-linux
  chmod +x _ci/opam
  _ci/opam lint --warnings=-46 conf-libclang.*/opam
  ocamlfind ocamlopt -package unix,stdcompat -linkpkg -ccopt -static \
    -o _ci/configure utils.ml configure.ml 2>&1 | grep -v "statically linked" || true
  chown -R '"$(id -u):$(id -g)"' /w
' > "$out/logs/generate.log" 2>&1 || { tail "$out/logs/generate.log"; exit 1; }

run_job () {
  local name=$1 image=$2; shift 2
  local env=() kind
  for v in "$@"; do env+=(-e "$v"); done
  case "$name" in survey:*) kind=survey;; *) kind=test;; esac
  local log="$out/logs/${name//[:\/]/_}.log"
  if docker run --rm -v "$work:/w:ro" -w /w "${env[@]}" "$image" \
      sh -c "cp -r /w /tmp/w && cd /tmp/w && sh ci/$kind.sh" > "$log" 2>&1
  then echo "OK   $name"; else echo "FAIL $name ($log)"; fi
}
export -f run_job
export out work

grep -E "^[^	]*($filter)" "$work/_ci/jobs.tsv" |
  while IFS= read -r line; do printf '%s\0' "$line"; done |
  xargs -0 -P "$jobs" -I{} bash -c 'IFS=$'"'"'\t'"'"' read -ra f <<< "$1"; run_job "${f[@]}"' _ {} |
  tee "$out/summary.txt"
echo "$(grep -c '^OK' "$out/summary.txt") passed, $(grep -c '^FAIL' "$out/summary.txt" || true) failed"
