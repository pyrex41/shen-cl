#!/usr/bin/env bash
#
# Fetch a supported Shen-Language/shen-sources kernel release, verify its
# SHA-256, and extract it unmodified.
#
# USAGE
#   [SHEN_KERNEL=<version>] scripts/fetch-kernel.sh [kernel.tar.gz]
#   [SHEN_KERNEL=<version>] scripts/fetch-kernel.sh --check
# The kernel is extracted into `kernel/<version>/`. With no argument the
# archive is downloaded from the GitHub release. Pass a local copy of the
# release tarball to build offline; its hash is still verified. --check only
# verifies that the version is supported.
set -euo pipefail

# Supported community ShenOSKernel releases (Shen-Language/shen-sources tag
# shen-<version>), unmodified: version, archive SHA-256, release commit.
# The default is SHEN_KERNEL in the Makefile.
KERNELS="
43.7 55911dd95b719aa0eaeff8fbd926fcbbb9cfafab04dc01f6e283750b9461e487 7b1d1305a4acab575cffda344c6048b14b0e37c7
43.4 15e7972e6bf0cd65d37c2eba85750b8839d2dbadda41027eae0c88e5017a2756 f34b307b490880eedcfe1f5e5d3cc24ca3d2602e
43.1 900eedef44f440af78f9395ed06e689ce1604546fc309f5bc7c8bc84cc651920 715824a52b55e9c81a9501df8548ff3edd8411f5
"
KERNEL_VERSION="${SHEN_KERNEL:-43.7}"
KERNEL_SHA256="$(echo "$KERNELS" | awk -v v="$KERNEL_VERSION" '$1 == v {print $2}')"
if [ -z "$KERNEL_SHA256" ]; then
  echo "ERROR: unsupported SHEN_KERNEL '${KERNEL_VERSION}'; supported: $(echo "$KERNELS" | awk 'NF {printf "%s ", $1}')" >&2
  exit 1
fi
if [ "${1:-}" = "--check" ]; then
  exit 0
fi
KERNEL_TAG="shen-${KERNEL_VERSION}"
KERNEL_FOLDER="ShenOSKernel-${KERNEL_VERSION}"
KERNEL_ARCHIVE="${KERNEL_FOLDER}.tar.gz"
KERNEL_URL="https://github.com/Shen-Language/shen-sources/releases/download/${KERNEL_TAG}/${KERNEL_ARCHIVE}"

REPO_ROOT="$(cd "$(dirname "$0")/.." && pwd)"
WORK="$(mktemp -d)"
trap 'rm -rf "$WORK"' EXIT

ARCHIVE="${1:-}"
if [ -z "$ARCHIVE" ]; then
  echo "Downloading ${KERNEL_URL}"
  curl -fsSL "$KERNEL_URL" -o "$WORK/$KERNEL_ARCHIVE"
  ARCHIVE="$WORK/$KERNEL_ARCHIVE"
fi

if command -v sha256sum >/dev/null 2>&1; then
  GOT="$(sha256sum "$ARCHIVE" | awk '{print $1}')"
else
  GOT="$(shasum -a 256 "$ARCHIVE" | awk '{print $1}')"
fi
if [ "$GOT" != "$KERNEL_SHA256" ]; then
  echo "ERROR: ${KERNEL_ARCHIVE} SHA-256 mismatch" >&2
  echo "  expected ${KERNEL_SHA256}" >&2
  echo "  got      ${GOT}" >&2
  exit 1
fi
echo "Verified ${KERNEL_ARCHIVE} (sha256 ${KERNEL_SHA256}; tag ${KERNEL_TAG})"

tar -xzf "$ARCHIVE" -C "$WORK"
if [ "$(cat "$WORK/$KERNEL_FOLDER/VERSION")" != "$KERNEL_VERSION" ]; then
  echo "ERROR: archive VERSION is not ${KERNEL_VERSION}" >&2
  exit 1
fi

DEST="$REPO_ROOT/kernel/$KERNEL_VERSION"
# Earlier versions extracted a single kernel straight into kernel/.
if [ -f "$REPO_ROOT/kernel/VERSION" ]; then
  rm -rf "$REPO_ROOT/kernel"
fi
mkdir -p "$REPO_ROOT/kernel"
rm -rf "$DEST"
mv "$WORK/$KERNEL_FOLDER" "$DEST"
echo "Kernel ${KERNEL_VERSION} extracted to ${DEST}"
echo "Next: make precompile SHEN=<working-shen> && make build-sbcl"
