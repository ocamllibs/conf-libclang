#!/bin/sh
# Tests conf-libclang.$N on this image, with the opam repository, opam and
# configure binaries generated in _ci/ by the generate job:
# - the depexts computed by opam for this system are $EXPECTED_DEPEXTS;
# - opam install --depext-only installs them;
# - configure $N finds LLVM $EXPECTED_VERSION;
# - CMake finds the LLVM and Clang packages (find_package(Clang), as used
#   by frama-clang).
set -eu

PREPARE=test
. "$(dirname "$0")/prepare.sh"

ci=$PWD/_ci
work=$(mktemp -d)
export OPAMROOT="$work/opamroot" OPAMYES=1 OPAMCONFIRMLEVEL=unsafe-yes \
  OPAMROOTISOK=1
opam=$ci/opam

"$opam" init --bare --disable-sandboxing -n local "$ci/repo" >/dev/null
"$opam" switch create t --empty >/dev/null
echo "os-distribution=$("$opam" var os-distribution)" \
  "os-version=$("$opam" var os-version)"

depexts=$("$opam" list -s --external --resolve="conf-libclang.$N" \
  | LC_ALL=C sort | tr '\n' ' ' | sed 's/ $//')
echo "depexts: $depexts (expected: $EXPECTED_DEPEXTS)"
if [ "$depexts" != "$EXPECTED_DEPEXTS" ]; then
  echo "opam does not select the expected depexts." >&2
  exit 1
fi

"$opam" install --depext-only "conf-libclang.$N"

# opam does not always fail when a system package cannot be installed
# (e.g. zypper and a missing package): check with the package manager.
missing=
for package in $depexts; do
  case "$OS_ID" in
  debian|ubuntu) dpkg -s "$package" >/dev/null 2>&1;;
  fedora|ol|centos|opensuse-leap|opensuse-tumbleweed)
    rpm -q --whatprovides "$package" >/dev/null 2>&1;;
  alpine) apk info -e "$package" >/dev/null 2>&1;;
  arch) pacman -Q "$package" >/dev/null 2>&1;;
  esac || missing="$missing $package"
done
if [ -n "$missing" ]; then
  echo "System packages not installed:$missing" >&2
  exit 1
fi

cd "$work"
"$ci/configure" "$N"
cat conf-libclang.config
llvm_config=$(sed -n 's/^ *config: "\(.*\)"$/\1/p' conf-libclang.config)
version=$(sed -n 's/^ *version: "\([0-9]*\)\..*"$/\1/p' conf-libclang.config)
if [ "$version" != "$EXPECTED_VERSION" ]; then
  echo "configure found LLVM $version, expected $EXPECTED_VERSION." >&2
  exit 1
fi

cmake -S "$ci/../ci/cmake" -B "$work/cmake" -DLLVM_CONFIG="$llvm_config"
