#!/bin/sh

########################################################################
# install_clamscan.sh: ClamAV AutoScan Setup Script
#
#  Description:
#  This script automates the setup for ClamAV scans by:
#  - Deploying the clamscan wrapper and clamscan.sh worker.
#  - Configuring clamscan exclusions.
#  - Installing /etc/cron.d/clamscan unless it already exists.
#  - Managing log rotation for ClamAV logs.
#  - Ensuring the necessary directories and log files exist.
#  - Setting appropriate permissions.
#  - Disabling competing one-shot updates when the freshclam daemon
#    is enabled and active.
#
#  Author: id774 (More info: https://id774.net)
#  Source Code: https://github.com/id774/scripts
#  License: The GPL version 3, or LGPL version 3 (Dual License).
#  Contact: idnanashi@gmail.com
#
#  Usage:
#  Ensure the SCRIPTS environment variable is set before running:
#      export SCRIPTS=/path/to/scripts
#      ./install_clamscan.sh
#      ./install_clamscan.sh --uninstall
#
#  Requirements:
#  - The user must have `sudo` installed.
#  - This script is intended for Linux systems only.
#  - Installation requires a running systemd system manager.
#
#  Notes:
#  - Log files are preserved when --uninstall is used.
#
#  Version History:
#  v3.3 2026-11-23
#       Require systemd and disable competing one-shot updates only when
#       the FreshClam daemon is enabled and active.
#  v3.2 2026-09-06
#       Fix CLI handling, system detection, and ClamAV deployment consistency.
#  v3.1 2026-07-11
#       Replace the awk {n,} interval expression in usage() with a portable
#       equivalent, since mawk on some systems matches it incorrectly.
#  v3.0 2025-08-01
#       Add --uninstall option to remove installed ClamAV AutoScan components.
#  v2.6 2025-07-30
#       Deploy clamscan.sh to /etc/cron.exec, config to /etc/cron.config/clamscan.conf.
#  v2.5 2025-06-23
#       Unified usage output to display full script header and support common help/version options.
#  v2.4 2025-05-11
#       Always overwrite clamscan cron job in /etc/cron.weekend during installation.
#  v2.3 2025-04-27
#       Add error checking for deployment steps and improve logrotate configuration handling.
#  v2.2 2025-04-21
#       Added detailed [INFO] log messages to each step for improved visibility during execution.
#  v2.1 2025-04-13
#       Unify log level formatting using [INFO], [WARN], and [ERROR] tags.
#  v2.0 2025-04-05
#       Changed cron job setup from /etc/cron.weekly to /etc/cron.weekend for ClamAV scans.
#  v1.9 2025-03-22
#       Unify usage information by extracting help text from header comments.
#  v1.8 2025-03-15
#       Unified structure, added system checks, improved error handling.
#  v1.7 2025-03-13
#       Redirected error messages to stderr for better logging and debugging.
#  v1.6 2024-03-17
#       Refactored script for improved readability and maintainability.
#  [Further version history truncated for brevity]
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

# Check if the system is Linux
check_system() {
    check_commands uname
    if [ "$(uname -s 2>/dev/null)" != "Linux" ]; then
        echo "[ERROR] This script is intended for Linux systems only." >&2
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

# Check if SCRIPTS variable is set
check_scripts() {
    if [ -z "$SCRIPTS" ]; then
        echo "[ERROR] SCRIPTS environment variable is not set. Please set it to the directory containing ClamAV related files." >&2
        exit 1
    fi
}

# Check if the user has sudo privileges
check_sudo() {
    check_commands sudo
    if ! sudo -v 2>/dev/null; then
        echo "[ERROR] This script requires sudo privileges. Please run as a user with sudo access." >&2
        exit 1
    fi
}

# Create core directories with correct ownership and permissions
create_cron_dirs() {
    echo "[INFO] Ensuring core directories exist with proper ownership and permissions..."
    # /etc/cron.exec
    sudo mkdir -p /etc/cron.exec
    sudo chown root:adm /etc/cron.exec
    sudo chmod 0750 /etc/cron.exec
    # /etc/cron.config
    sudo mkdir -p /etc/cron.config
    sudo chown root:adm /etc/cron.config
    sudo chmod 0750 /etc/cron.config
}

# Disable competing one-shot updates only when the daemon can take over.
disable_conflicting_freshclam_once() {
    if ! systemctl cat clamav-freshclam-once.timer >/dev/null 2>&1 ||
       ! systemctl cat clamav-freshclam-once.service >/dev/null 2>&1; then
        return 0
    fi

    failed=0
    if systemctl is-failed --quiet clamav-freshclam-once.service; then
        failed=1
    fi
    if [ "$failed" -eq 0 ] &&
       ! systemctl is-enabled --quiet clamav-freshclam-once.timer &&
       ! systemctl is-active --quiet clamav-freshclam-once.timer &&
       ! systemctl is-enabled --quiet clamav-freshclam-once.service &&
       ! systemctl is-active --quiet clamav-freshclam-once.service; then
        return 0
    fi

    if [ "$(systemctl is-enabled clamav-freshclam.service 2>/dev/null)" != enabled ] ||
       ! systemctl is-active --quiet clamav-freshclam.service; then
        echo "[WARN] The FreshClam daemon is not both enabled and active. One-shot updates will remain unchanged." >&2
        return 0
    fi

    if [ "$failed" -eq 1 ]; then
        echo "[INFO] Executing: sudo systemctl reset-failed clamav-freshclam-once.service"
        if ! sudo systemctl reset-failed clamav-freshclam-once.service; then
            echo "[ERROR] Failed to reset the ClamAV one-shot update service." >&2
            return 1
        fi
    fi

    echo "[INFO] Executing: sudo systemctl disable --now clamav-freshclam-once.timer"
    if ! sudo systemctl disable --now clamav-freshclam-once.timer; then
        echo "[ERROR] Failed to disable the ClamAV one-shot update timer." >&2
        return 1
    fi

    echo "[INFO] Executing: sudo systemctl disable --now clamav-freshclam-once.service"
    if ! sudo systemctl disable --now clamav-freshclam-once.service; then
        echo "[ERROR] Failed to disable the ClamAV one-shot update service." >&2
        return 1
    fi

    return 0
}

# Deploy ClamAV setup files
install() {
    check_system
    check_commands cp chmod chown mkdir touch systemctl
    check_scripts
    check_sudo

    if ! systemctl --system list-units --no-legend >/dev/null 2>&1; then
        echo "[ERROR] systemd system manager is unavailable." >&2
        exit 1
    fi

    if ! disable_conflicting_freshclam_once; then
        exit 1
    fi

    echo "[INFO] Setting up ClamAV AutoScan environment..."

    echo "[INFO] Creating /var/log/sysadmin directory."
    sudo mkdir -p /var/log/sysadmin
    sudo chmod 0750 /var/log/sysadmin
    sudo chown root:adm /var/log/sysadmin

    create_cron_dirs

    echo "[INFO] Deploying clamscan.sh to /etc/cron.exec."
    if ! sudo cp "$SCRIPTS/cron/bin/clamscan.sh" /etc/cron.exec/; then
        echo "[ERROR] Failed to copy clamscan.sh." >&2
        exit 1
    fi
    sudo chown root:adm /etc/cron.exec/clamscan.sh
    sudo chmod 0740 /etc/cron.exec/clamscan.sh

    if ! sudo cp "$SCRIPTS/cron/bin/clamscan" /etc/cron.exec/; then
        echo "[ERROR] Failed to copy clamscan." >&2
        exit 1
    fi
    sudo chown root:adm /etc/cron.exec/clamscan
    sudo chmod 0740 /etc/cron.exec/clamscan

    echo "[INFO] Deploying clamscan configuration to /etc/cron.config/clamscan.conf."
    if ! sudo cp "$SCRIPTS/cron/etc/clamscan.conf" /etc/cron.config/clamscan.conf; then
        echo "[ERROR] Failed to copy clamscan.conf." >&2
        exit 1
    fi
    sudo chown root:adm /etc/cron.config/clamscan.conf
    sudo chmod 0640 /etc/cron.config/clamscan.conf

    if [ -f /etc/cron.d/clamscan ]; then
        echo "[INFO] Skipping cron job installation: /etc/cron.d/clamscan already exists."
    else
        echo "[INFO] Installing cron job to /etc/cron.d/clamscan"
        if ! sudo cp "$SCRIPTS/cron/etc/cron.d/clamscan" /etc/cron.d/clamscan; then
            echo "[ERROR] Failed to copy cron configuration." >&2
            exit 1
        fi
    fi
    sudo chmod 0640 /etc/cron.d/clamscan
    sudo chown root:adm /etc/cron.d/clamscan

    echo "[INFO] Setting up ClamAV log files."
    for log_file in /var/log/clamav/clamscan.log /var/log/clamav/clamav.log; do
        if [ ! -f "$log_file" ]; then
            echo "[INFO] Creating log file: $log_file"
            sudo touch "$log_file"
        fi
        sudo chmod 0640 "$log_file"
        sudo chown clamav:adm "$log_file"
    done

    echo "[INFO] Deploying logrotate configuration for ClamAV."
    if [ -f /etc/logrotate.d/clamscan ]; then
        echo "[INFO] Skipping logrotate configuration: /etc/logrotate.d/clamscan already exists."
    else
        if ! sudo cp "$SCRIPTS/cron/etc/logrotate.d/clamscan" /etc/logrotate.d/; then
            echo "[ERROR] Failed to copy logrotate configuration." >&2
            exit 1
        fi
        sudo chmod 0640 /etc/logrotate.d/clamscan
        sudo chown root:adm /etc/logrotate.d/clamscan
    fi

    echo "[INFO] ClamAV AutoScan setup completed successfully."
}

# Uninstall ClamAV AutoScan components
uninstall() {
    check_commands rm
    check_sudo

    echo "[INFO] Removing ClamAV AutoScan components..."

    if [ -f /etc/cron.exec/clamscan.sh ]; then
        sudo rm -v /etc/cron.exec/clamscan.sh
    else
        echo "[INFO] /etc/cron.exec/clamscan.sh not found. Skipping."
    fi

    if [ -f /etc/cron.exec/clamscan ]; then
        sudo rm -v /etc/cron.exec/clamscan
    else
        echo "[INFO] /etc/cron.exec/clamscan not found. Skipping."
    fi

    if [ -f /etc/cron.config/clamscan.conf ]; then
        sudo rm -v /etc/cron.config/clamscan.conf
    else
        echo "[INFO] /etc/cron.config/clamscan.conf not found. Skipping."
    fi

    if [ -f /etc/cron.d/clamscan ]; then
        sudo rm -v /etc/cron.d/clamscan
    else
        echo "[INFO] /etc/cron.d/clamscan not found. Skipping."
    fi

    if [ -f /etc/logrotate.d/clamscan ]; then
        sudo rm -v /etc/logrotate.d/clamscan
    else
        echo "[INFO] /etc/logrotate.d/clamscan not found. Skipping."
    fi

    echo "[INFO] Uninstallation completed. Log files under /var/log/clamav are preserved."
}

# Main entry point of the script
main() {
    case "$1" in
        -h|--help|-v|--version)
            usage
            ;;
        -u|--uninstall)
            uninstall
            ;;
        "")
            install
            ;;
        *)
            usage
            ;;
    esac

    return 0
}

# Execute main function
main "$@"
