# Sourced by ci/survey.sh and ci/test.sh: refresh the package index of the
# image and, with PREPARE=test, install the tools needed by ci/test.sh.
# Sets OS_ID (ID of /etc/os-release).

. /etc/os-release
OS_ID=$ID

case "$OS_ID" in
debian|ubuntu)
  export DEBIAN_FRONTEND=noninteractive
  if [ "$OS_ID" = debian ] && [ "${VERSION_ID:-}" = 11 ]; then
    # Debian 11 is archived (its security pool is gone from deb.debian.org)
    rm -f /etc/apt/sources.list.d/*
    {
      echo "deb http://archive.debian.org/debian bullseye main"
      echo "deb http://archive.debian.org/debian-security bullseye-security main"
    } > /etc/apt/sources.list
  fi
  apt-get update -qq
  if [ "$PREPARE" = test ]; then
    apt-get install -qq -y --no-install-recommends gcc g++ libc6-dev make \
      cmake patch ca-certificates curl unzip >/dev/null
  fi;;
fedora|ol|centos)
  if [ "$PREPARE" = test ]; then
    dnf install -y -q gcc gcc-c++ make cmake patch diffutils which unzip \
      >/dev/null
  fi;;
alpine)
  apk update -q
  if [ "$PREPARE" = test ]; then
    apk add -q bash gcc g++ musl-dev make cmake patch curl unzip
  else
    apk add -q curl jq
  fi;;
arch)
  pacman -Sy >/dev/null
  if [ "$PREPARE" = test ]; then
    pacman -Su --noconfirm -q gcc make cmake patch diffutils which unzip \
      >/dev/null
  fi;;
opensuse-leap|opensuse-tumbleweed)
  zypper -q --non-interactive refresh >/dev/null
  if [ "$PREPARE" = test ]; then
    zypper -q --non-interactive install -y gcc gcc-c++ make cmake patch tar \
      gzip diffutils which curl unzip >/dev/null
  fi;;
*)
  echo "Unknown distribution $OS_ID" >&2
  exit 1;;
esac
