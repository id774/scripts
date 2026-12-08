#!/bin/sh

########################################################################
# apt-upgrade.sh: Automated System Update and Upgrade Script
#
#  Description:
#  This script automates the process of updating and upgrading a Debian-based
#  system using `apt-get`. It performs the following steps:
#    1. Checks if the environment supports `apt-get`.
#    2. Updates the package list (`apt-get update`).
#    3. Upgrades installed packages using `apt-get upgrade` or
#       `apt-get dist-upgrade`, depending on the selected option.
#    4. Cleans up unnecessary cached packages (`apt-get autoclean`).
#    5. Removes unused packages and dependencies (`apt-get autoremove`).
#
#  Author: id774 (More info: https://id774.net)
#  Source Code: https://github.com/id774/scripts
#  License: The GPL version 3, or LGPL version 3 (Dual License).
#  Contact: idnanashi@gmail.com
#
#  Usage:
#  Perform a standard upgrade:
#      ./apt-upgrade.sh
#
#  Perform a full upgrade:
#      ./apt-upgrade.sh -f
#      ./apt-upgrade.sh --full-upgrade
#
#  Options:
#      -f, --full-upgrade: Perform a full upgrade.
#      -h, --help:         Display help and exit.
#      -v, --version:      Display version information and exit.
#  A full upgrade may install or remove packages as needed to resolve
#  changes in package dependencies.
#
#  Requirements:
#  - Debian-based system with apt-get(8) available.
#  - User with sudo(8) privileges.
#  - Network connectivity for package index and downloads.
#
#  Exit Status:
#  0: Package maintenance completed or usage information was displayed.
#  1: Sudo privilege or apt-get maintenance operation failed.
#  126: A required command exists but is not executable.
#  127: A required command is not installed.
#
#  Version History:
#  v2.0 2026-12-08
#       Add -f and --full-upgrade options to support full system upgrades.
#  v1.7 2026-09-20
#       Use the shared apt-get prerequisite contract and propagate package
#       maintenance failures.
#  v1.6 2026-07-11
#       Replace the awk {n,} interval expression in usage() with a portable
#       equivalent, since mawk on some systems matches it incorrectly.
#  v1.5 2025-06-23
#       Unified usage output to display full script header and support common help/version options.
#  v1.4 2025-04-13
#       Unify log level formatting using [INFO], [WARN], and [ERROR] tags.
#  v1.3 2025-03-22
#       Unify usage information by extracting help text from header comments.
#  v1.2 2025-03-13
#       Redirected error messages to stderr for better logging and debugging.
#  v1.1 2025-03-05
#       Added sudo privilege check when --sudo option is specified.
#  v1.0 2024-12-09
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

# Check if the user has sudo privileges (password may be required)
check_sudo() {
    check_commands sudo
    if ! sudo -v 2>/dev/null; then
        echo "[ERROR] This script requires sudo privileges. Please run as a user with sudo access." >&2
        exit 1
    fi
}

# System update and upgrade
apt_upgrade() {
    sudo apt-get update &&
    sudo apt-get -y "$1" &&
    sudo apt-get autoclean &&
    sudo apt-get -y autoremove
}

# Main entry point of the script
main() {
    upgrade_command=upgrade
    case "$1" in
        -h|--help|-v|--version) usage ;;
        -f|--full-upgrade) upgrade_command=dist-upgrade ;;
        -*) usage ;;
    esac
    check_commands apt-get
    check_sudo
    if ! apt_upgrade "$upgrade_command"; then
        echo "[ERROR] System package upgrade failed." >&2
        return 1
    fi
    return 0
}

# Execute main function
main "$@"
