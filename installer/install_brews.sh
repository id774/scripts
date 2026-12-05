#!/bin/sh

########################################################################
# install_brews.sh: Bulk Homebrew Library Install Script
#
#  Description:
#  This script installs a set of essential tools and libraries on macOS
#  using Homebrew. It ensures that required software is installed and
#  configured for development, text processing, system administration,
#  and other tasks.
#
#  Author: id774 (More info: https://id774.net)
#  Source Code: https://github.com/id774/scripts
#  License: The GPL version 3, or LGPL version 3 (Dual License).
#  Contact: idnanashi@gmail.com
#
#  Usage:
#  Run this script in a terminal to set up your macOS environment.
#  Examples:
#     ./install_brews.sh
#
#  Requirements:
#  - macOS with Homebrew installed and available in PATH.
#
#  Exit Status:
#  0: Success - The batch workflow completed.
#  1: Error - macOS validation failed.
#  126: Error - A required command exists but is not executable.
#  127: Error - A required command is not found.
#
#  Notes:
#  - This script ensures the use of GNU Coreutils on macOS for consistent
#    behavior across platforms.
#  - Force-links OpenSSL to ensure compatibility with applications requiring
#    the latest version.
#  - `trash` is installed for safer file deletions, replacing `rm`.
#  - This is a batch installer. A Homebrew update, package install, link, or
#    cleanup failure is reported, but does not prevent later independent
#    operations from being attempted.
#  - Executed Homebrew operations are printed before they run.
#  - The selected brew executable path is also logged after prerequisite checks.
#
#  Version History:
#  v2.1 2026-10-20
#       Show executed Homebrew installation and maintenance commands
#       and the selected brew executable path.
#  v2.0 2026-09-27
#       Add Markdown and AWS CLI to the Homebrew package set and document
#       package-order guidance.
#  v1.9 2026-09-20
#       Align Homebrew prerequisite and best-effort batch handling with the
#       established package-installer contract.
#  v1.8 2026-09-07
#       Check uname before system detection and clarify batch completion.
#  v1.7 2026-07-11
#       Replace the awk {n,} interval expression in usage() with a portable
#       equivalent, since mawk on some systems matches it incorrectly.
#  v1.6 2026-02-05
#       Remove preflight network connectivity check.
#  v1.5 2025-06-23
#       Unified usage output to display full script header and support common help/version options.
#  v1.4 2025-04-13
#       Unify log level formatting using [INFO], [WARN], and [ERROR] tags.
#  v1.3 2025-03-27
#       Added explicit 'brew cleanup' step to remove old versions and caches.
#  v1.2 2025-03-22
#       Unify usage information by extracting help text from header comments.
#  v1.1 2025-03-16
#       Added macOS system check and network connectivity validation.
#  v1.0 2025-01-16
#       Initial stable release. Added support for installing essential tools like
#       OpenSSL, Coreutils, Vim, and MeCab via Homebrew.
#  v0.1 2016-04-18
#       Initial release.
#
########################################################################

# Display full script header information extracted from the top comment block
usage() {
    check_commands awk
    awk '
        BEGIN { in_header = 0 }
        /^#+$/ && length($0) >= 10 { if (!in_header) { in_header = 1; next } else exit }
        in_header && /^# ?/ { print substr($0, 3) }
    ' "$0"
    exit 0
}

# Check if the system is macOS
check_system() {
    check_commands uname
    if [ "$(uname)" != "Darwin" ]; then
        echo "[ERROR] This script is intended for macOS only." >&2
        exit 1
    fi
}

# Check if required commands are available and executable
check_commands() {
    for cmd in "$@"; do
        cmd_path=$(command -v "$cmd" 2>/dev/null)
        if [ -z "$cmd_path" ]; then
            echo "[ERROR] Command '$cmd' is not installed. Please install $cmd and try again." >&2
            exit 127
        elif [ ! -x "$cmd_path" ]; then
            echo "[ERROR] Command '$cmd' is not executable. Please check the permissions." >&2
            exit 126
        fi
    done
}

# Install a single Homebrew package, continuing on failure
install_brew() {
    package=$1
    echo "[INFO] Installing $package..."
    set -- brew install "$package"
    echo "[INFO] Executing: $*"
    if ! "$@"; then
        echo "[WARN] The installation of $package failed. The script will continue." >&2
    fi
    return 0
}

# Main entry point of the script
main() {
    case "$1" in
        -h|--help|-v|--version) usage ;;
    esac

    check_system
    check_commands brew
    echo "[INFO] Using brew: $(command -v brew)"

    # Check Homebrew environment
    echo "[INFO] Running 'brew doctor' to check the system's Homebrew environment..."
    if ! brew doctor; then
        echo "[WARN] The brew doctor command failed. The script will continue." >&2
    fi

    # Update Homebrew
    echo "[INFO] Updating Homebrew packages..."
    set -- brew update
    echo "[INFO] Executing: $*"
    if ! "$@"; then
        echo "[WARN] The brew update command failed. The script will continue." >&2
    fi

    # Install essential tools and libraries
    echo "[INFO] Installing essential tools and libraries using Homebrew..."
    # Roughly order general-purpose tools before larger frameworks and server tools.
    # Put external-service clients last when practical. The order is only a guide.
    install_brew openssl
    set -- brew link openssl --force
    echo "[INFO] Executing: $*"
    if ! "$@"; then
        echo "[WARN] The attempt to link openssl failed. The script will continue." >&2
    fi
    install_brew wget
    install_brew nkf
    install_brew markdown
    install_brew vim
    install_brew nvim
    install_brew freetype
    install_brew rsync
    install_brew smartmontools
    install_brew mecab
    install_brew cabocha
    install_brew ta-lib
    install_brew trash
    install_brew coreutils
    install_brew findutils
    install_brew moreutils
    install_brew binutils
    install_brew awscli

    # Cleanup old versions and caches to free up disk space
    echo "[INFO] Cleaning up old versions and caches..."
    set -- brew cleanup
    echo "[INFO] Executing: $*"
    if ! "$@"; then
        echo "[WARN] The brew cleanup command failed. The script will continue." >&2
    fi

    echo "[INFO] Homebrew package installation completed."
    return 0
}

# Execute main function
main "$@"
