#!/usr/bin/env bash
# q installer - sets up Racket + q dependencies
set -euo pipefail

Q_DIR="${Q_DIR:-$HOME/.q}"
RACKET_VERSION="${RACKET_VERSION:-9.3}"
# Optional override for a reviewed installer not in the table below. The
# downloaded archive is always verified before execution; unknown tuples
# fail closed unless an exact published SHA-256 is supplied.
RACKET_INSTALLER_SHA256="${RACKET_INSTALLER_SHA256:-}"

echo "=== q installer ==="

sha256_of() {
    if command -v sha256sum >/dev/null 2>&1; then
        sha256sum "$1" | awk '{print $1}'
    elif command -v shasum >/dev/null 2>&1; then
        shasum -a 256 "$1" | awk '{print $1}'
    else
        echo "No SHA-256 tool available; refusing to install an unverified archive." >&2
        exit 1
    fi
}

known_installer_sha256() {
    case "${RACKET_VERSION}:${1}" in
        # Racket 9.3 CS (v1.02.00 default)
        9.3:x86_64)  echo '30dc59d9b5af083eacf793253d35782c5231e8bfb7a7331fe32ccd9a41fd792f' ;;
        9.3:aarch64) echo '26e4d1c3bf8954c4413fb6737af5d211d44c1e158e34e4c90e0af1cde6353c9a' ;;
        # Explicit Racket 8.10 compatibility lane
        8.10:x86_64) echo '497f0f518fa4c5f8529269580a6a79366f21315af26cf3ed1ae8b47e05ceac72' ;;
        *) return 1 ;;
    esac
}

# Check for Racket
if command -v racket &>/dev/null; then
    echo "✓ $(racket --version)"
else
    echo "Installing Racket ${RACKET_VERSION}..."
    if [[ "$(uname)" == "Darwin" ]]; then
        # Homebrew casks are signed and updated by the Racket maintainers.
        brew install --cask racket
    elif [[ "$(uname)" == "Linux" ]]; then
        machine=$(uname -m)
        case "$machine" in
            x86_64|amd64) plat=x86_64 ;;
            aarch64|arm64) plat=aarch64 ;;
            *) echo "Unsupported Linux architecture: $machine" >&2; exit 1 ;;
        esac
        expected=$(known_installer_sha256 "$plat" || true)
        if [[ -z "$expected" && -z "$RACKET_INSTALLER_SHA256" ]]; then
            echo "No published SHA-256 for Racket ${RACKET_VERSION}/${plat}." >&2
            echo "Set RACKET_INSTALLER_SHA256 to the official published value." >&2
            exit 1
        fi
        expected="${RACKET_INSTALLER_SHA256:-$expected}"
        url="https://download.racket-lang.org/installers/${RACKET_VERSION}/racket-${RACKET_VERSION}-${plat}-linux-cs.sh"
        archive=$(mktemp "${TMPDIR:-/tmp}/racket-${RACKET_VERSION}-${plat}-XXXXXX.sh")
        trap 'rm -f "$archive"' EXIT
        curl -fsSL --retry 3 "$url" -o "$archive"
        actual=$(sha256_of "$archive")
        if [[ "$actual" != "$expected" ]]; then
            echo "Installer checksum mismatch for $url" >&2
            echo "expected: $expected" >&2
            echo "actual:   $actual" >&2
            exit 1
        fi
        sudo sh "$archive" --in-place --create-links /usr/local
        rm -f "$archive"
        trap - EXIT
    else
        echo "Unsupported OS. Please install Racket manually: https://racket-lang.org/install/"
        exit 1
    fi
fi

# Install q
echo "Installing q..."
if [[ -d "${Q_DIR}" ]]; then
    echo "Updating existing q installation at ${Q_DIR}"
    cd "${Q_DIR}" && git pull
else
    git clone https://github.com/coinerd/q.git "${Q_DIR}"
fi

cd "${Q_DIR}"
raco pkg install --auto --batch

# Add to PATH
echo ""
echo "Add q to your PATH:"
echo "  export PATH=\"${Q_DIR}:\$PATH\""
echo ""
echo "Or create an alias:"
echo "  alias q='racket ${Q_DIR}/main.rkt'"
echo ""
echo "Run 'racket main.rkt --help' to get started."
echo "Run 'racket main.rkt doctor' to check your setup."
