#!/bin/sh

########################################################################
# restart-sshd.sh: Restart SSH Daemon
#
#  Description:
#  This script restarts the SSH daemon. It supports both macOS (using
#  launchctl) and Linux systems (using systemctl).
#
#  Author: id774 (More info: https://id774.net)
#  Source Code: https://github.com/id774/scripts
#  License: The GPL version 3, or LGPL version 3 (Dual License).
#  Contact: idnanashi@gmail.com
#
#  Usage:
#      ./restart-sshd.sh
#
#  Requirements:
#    - sudo(8)
#    - awk(1) for usage() header extraction
#    - macOS: /System/Library/LaunchDaemons/ssh.plist with launchctl(1)
#    - Linux: systemctl(1)
#
#  Exit Status:
#  0. SSH daemon restart completed successfully.
#  1. Required privilege, platform resource, or restart operation failed.
#  126. Required command is not executable.
#  127. Required command is not installed.
#
#  Version History:
#  v2.2 2026-09-20
#       Return failure when the platform SSH restart operation fails.
#  v2.1 2026-07-11
#       Replace the awk {n,} interval expression in usage() with a portable
#       equivalent, since mawk on some systems matches it incorrectly.
#  v2.0 2025-08-04
#       Fix OS detection by matching 'Darwin' explicitly instead of using wildcard.
#  v1.9 2025-06-23
#       Unified usage output to display full script header and support common help/version options.
#  v1.8 2025-04-13
#       Unify log level formatting using [INFO], [WARN], and [ERROR] tags.
#  v1.7 2025-03-22
#       Unify usage information by extracting help text from header comments.
#  v1.6 2025-03-17
#       Encapsulated all logic into functions and introduced main function.
#  v1.5 2025-03-13
#       Redirected error messages to stderr for better logging and debugging.
#  v1.4 2025-03-05
#       Added sudo privilege check when --sudo option is specified.
#  v1.3 2025-01-03
#       Added existence check for launchctl command in macOS environment
#       to improve error handling and reliability.
#  v1.2 2023-12-23
#       Refactored for POSIX compliance. Replaced Bash-specific syntax with POSIX standard commands
#       and structures. Enhanced portability and compatibility across different UNIX-like systems.
#  v1.1 2023-12-06
#       Improved system environment check and added command/file existence verification.
#  v1.0 2022-09-13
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

# Check for necessary commands and files before execution
command_exists() {
    command -v "$1" >/dev/null 2>&1
}

# Restart SSH daemon on macOS
restart_macos_sshd() {
    SSH_PLIST="/System/Library/LaunchDaemons/ssh.plist"
    if ! command_exists launchctl; then
        echo "[ERROR] SSH cannot be restarted on macOS because the launchctl command was not found." >&2
        exit 1
    fi

    if [ -f "$SSH_PLIST" ]; then
        if ! { sudo launchctl unload -w "$SSH_PLIST" && sudo launchctl load -w "$SSH_PLIST"; }; then
            echo "[ERROR] Failed to restart SSH daemon on macOS." >&2
            return 1
        fi
    else
        echo "[ERROR] SSH plist file not found: $SSH_PLIST" >&2
        exit 1
    fi
}

# Restart SSH daemon on Linux
restart_linux_sshd() {
    if command_exists systemctl; then
        if ! sudo systemctl restart ssh.service; then
            echo "[ERROR] Failed to restart SSH daemon." >&2
            return 1
        fi
    else
        echo "[ERROR] SSH cannot be restarted because systemctl was not found." >&2
        exit 1
    fi
}

# Main entry point of the script
main() {
    case "$1" in
        -h|--help|-v|--version) usage ;;
    esac

    check_sudo

    UNAME=$(uname)
    case "$UNAME" in
        Darwin)
            restart_macos_sshd || return 1
            ;;
        *)
            restart_linux_sshd || return 1
            ;;
    esac
    return 0
}

# Execute main function
main "$@"
