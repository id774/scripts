#!/bin/sh

########################################################################
# install_munin-sync.sh: Munin Sync Installation Script
#
#  Description:
#  This script installs or uninstalls the munin-sync system by setting up
#  or removing necessary directories, deploying or deleting scripts and
#  configurations, and configuring or removing cron jobs for periodic execution.
#  It ensures the correct permissions are set and removed cleanly.
#
#  Author: id774 (More info: https://id774.net)
#  Source Code: https://github.com/id774/scripts
#  License: The GPL version 3, or LGPL version 3 (Dual License).
#  Contact: idnanashi@gmail.com
#
#  Usage:
#      ./install_munin-sync.sh               # Install mode
#      ./install_munin-sync.sh --uninstall   # Uninstall mode
#      ./install_munin-sync.sh --help        # Show script help
#
#  Functions:
#  - setup_directories: Creates necessary directories for storing scripts,
#    configurations, and log files with appropriate permissions.
#  - deploy_scripts: Copies the munin-sync.sh script to the appropriate
#    location and sets the correct ownership and permissions.
#  - deploy_configurations: Copies the munin-sync.conf configuration file
#    to the appropriate location and ensures correct permissions.
#  - setup_cron_jobs: Configures cron jobs to periodically execute the
#    munin-sync.sh script.
#  - uninstall: Removes the files and directories owned by this installer,
#    including the cron job, scripts, configs, and sending data.
#
#  Requirements:
#  - Linux system.
#  - The invoking user must have sudo privileges.
#  - Install mode requires SCRIPTS to point to the repository source files.
#  - Install mode requires an existing Munin installation providing
#    /var/lib/munin and the munin user/group used for deployed files.
#
#  Exit Status:
#  0: Success or usage/help/version display.
#  1: System, prerequisite, sudo, installation, or uninstallation failure.
#  126: Required command exists but is not executable.
#  127: Required command is not found.
#
#  Notes:
#  - The configuration file (/var/lib/munin/etc/munin-sync.conf) will not be
#    overwritten if it already exists.
#    Please edit it manually if changes are needed after initial deployment.
#  - The munin-sync.sh script is installed under /var/lib/munin/bin and owned by the 'munin' user.
#  - Cron jobs are configured under /etc/cron.d/ and run every 5 minutes as the 'munin' user.
#  - Log and configuration directories are created with restricted permissions for security.
#  - /var/lib/munin/bin, /var/lib/munin/etc, and /var/lib/munin/sending
#    are dedicated to this installer and are removed in full by --uninstall.
#  - The --uninstall option will remove the following:
#       /var/lib/munin/bin/
#       /var/lib/munin/etc/
#       /var/lib/munin/sending/
#       /etc/cron.d/munin-sync
#
#  Version History:
#  v2.5 2026-09-09
#       Fail installation when required permission or ownership updates fail.
#  v2.4 2026-09-08
#       Align prerequisite checks and restrict uninstall to Linux.
#  v2.3 2026-09-06
#       Show usage for unsupported arguments instead of starting installation.
#  v2.2 2026-07-11
#       Replace the awk {n,} interval expression in usage() with a portable
#       equivalent, since mawk on some systems matches it incorrectly.
#  v2.1 2025-09-24
#       Use FQDN instead of short hostname for sending directory.
#  v2.0 2025-08-01
#       Add --uninstall option to remove all installed components.
#  v1.3 2025-06-23
#       Unified usage output to display full script header and support common help/version options.
#  v1.2 2025-04-27
#       Add strict error checking for deployment steps.
#  v1.1 2025-04-10
#       Do not overwrite existing configuration file.
#  v1.0 2025-04-07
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
        echo "[ERROR] SCRIPTS environment variable is not set." >&2
        exit 1
    fi
}

# Check if the user has sudo privileges (password may be required)
check_sudo() {
    check_commands sudo
    if ! sudo -v 2>/dev/null; then
        echo "[ERROR] This script requires sudo privileges. Please run as a user with sudo access." >&2
        exit 1
    fi
}

# Check if /var/lib/munin exists
check_munin_dir() {
    if [ ! -d "/var/lib/munin" ]; then
        echo "[ERROR] /var/lib/munin directory does not exist. Please ensure Munin is installed properly." >&2
        exit 1
    fi
}

# Setup necessary directories
setup_directories() {
    echo "[INFO] Setting up directories..."
    if ! sudo mkdir -p /var/lib/munin/bin; then
        echo "[ERROR] Failed to create /var/lib/munin/bin." >&2
        exit 1
    fi
    if ! sudo chmod 0750 /var/lib/munin/bin; then
        echo "[ERROR] Failed to set permissions on /var/lib/munin/bin." >&2
        exit 1
    fi
    if ! sudo chown munin:munin /var/lib/munin/bin; then
        echo "[ERROR] Failed to set ownership on /var/lib/munin/bin." >&2
        exit 1
    fi

    if ! sudo mkdir -p /var/lib/munin/etc; then
        echo "[ERROR] Failed to create /var/lib/munin/etc." >&2
        exit 1
    fi
    if ! sudo chmod 0750 /var/lib/munin/etc; then
        echo "[ERROR] Failed to set permissions on /var/lib/munin/etc." >&2
        exit 1
    fi
    if ! sudo chown munin:munin /var/lib/munin/etc; then
        echo "[ERROR] Failed to set ownership on /var/lib/munin/etc." >&2
        exit 1
    fi

    SENDING_DIR="/var/lib/munin/sending/$(hostname -f)"
    if ! sudo mkdir -p "$SENDING_DIR"; then
        echo "[ERROR] Failed to create $SENDING_DIR." >&2
        exit 1
    fi
    if ! sudo chmod 0750 /var/lib/munin/sending; then
        echo "[ERROR] Failed to set permissions on /var/lib/munin/sending." >&2
        exit 1
    fi
    if ! sudo chmod 0750 "$SENDING_DIR"; then
        echo "[ERROR] Failed to set permissions on $SENDING_DIR." >&2
        exit 1
    fi
    if ! sudo chown munin:munin /var/lib/munin/sending; then
        echo "[ERROR] Failed to set ownership on /var/lib/munin/sending." >&2
        exit 1
    fi
    if ! sudo chown munin:munin "$SENDING_DIR"; then
        echo "[ERROR] Failed to set ownership on $SENDING_DIR." >&2
        exit 1
    fi
}

# Deploy the munin-sync script
deploy_scripts() {
    echo "[INFO] Deploying scripts..."
    if ! sudo cp "$SCRIPTS/cron/bin/munin-sync.sh" /var/lib/munin/bin/; then
        echo "[ERROR] Failed to copy munin-sync.sh." >&2
        exit 1
    fi
    if ! sudo chmod 0750 /var/lib/munin/bin/munin-sync.sh; then
        echo "[ERROR] Failed to set permissions on /var/lib/munin/bin/munin-sync.sh." >&2
        exit 1
    fi
    if ! sudo chown munin:munin /var/lib/munin/bin/munin-sync.sh; then
        echo "[ERROR] Failed to set ownership on /var/lib/munin/bin/munin-sync.sh." >&2
        exit 1
    fi
}

# Deploy the configuration file
deploy_configurations() {
    echo "[INFO] Deploying configurations..."
    CONFIG_FILE="/var/lib/munin/etc/munin-sync.conf"

    if ! sudo test -f "$CONFIG_FILE"; then
        if ! sudo cp "$SCRIPTS/cron/etc/munin-sync.conf" "$CONFIG_FILE"; then
            echo "[ERROR] Failed to copy configuration file." >&2
            exit 1
        fi
    else
        echo "[INFO] Configuration file already exists: $CONFIG_FILE"
        echo "[INFO] Skipping copy to preserve existing configuration."
    fi

    if ! sudo chmod 0640 "$CONFIG_FILE"; then
        echo "[ERROR] Failed to set permissions on $CONFIG_FILE." >&2
        exit 1
    fi
    if ! sudo chown munin:munin "$CONFIG_FILE"; then
        echo "[ERROR] Failed to set ownership on $CONFIG_FILE." >&2
        exit 1
    fi
}

# Setup cron jobs for munin-sync
setup_cron_jobs() {
    echo "[INFO] Setting up cron jobs..."
    CRON_FILE="/etc/cron.d/munin-sync"

    if ! sudo test -f "$CRON_FILE"; then
        if ! sudo tee "$CRON_FILE" > /dev/null <<EOF
1-56/5 * * * * munin test -x /var/lib/munin/bin/munin-sync.sh && /var/lib/munin/bin/munin-sync.sh
EOF
        then
            echo "[ERROR] Failed to create cron job file." >&2
            exit 1
        fi
    else
        echo "[INFO] Cron job already exists: $CRON_FILE"
        echo "[INFO] Skipping creation to preserve existing configuration."
    fi
    if ! sudo chmod 0640 "$CRON_FILE"; then
        echo "[ERROR] Failed to set permissions on $CRON_FILE." >&2
        exit 1
    fi
    if ! sudo chown root:adm "$CRON_FILE"; then
        echo "[ERROR] Failed to set ownership on $CRON_FILE." >&2
        exit 1
    fi
}

# Perform installation steps
install() {
    check_system
    check_munin_dir
    check_commands cp chmod chown mkdir tee hostname
    check_scripts
    check_sudo

    setup_directories
    deploy_scripts
    deploy_configurations
    setup_cron_jobs

    echo "[INFO] Installation completed successfully."
}

# Uninstall munin-sync components
uninstall() {
    check_system
    check_commands rm
    check_sudo

    echo "[INFO] Uninstalling munin-sync..."

    # These directories are dedicated to munin-sync and are removed in full.
    for path in \
        /var/lib/munin/bin \
        /var/lib/munin/etc \
        /var/lib/munin/sending \
        /etc/cron.d/munin-sync; do
        if sudo test -e "$path"; then
            echo "[INFO] Removing $path"
            sudo rm -rf "$path" || {
                echo "[ERROR] Failed to remove $path" >&2
                exit 1
            }
        else
            echo "[INFO] The path $path was not found and will be skipped."
        fi
    done

    echo "[INFO] Uninstallation completed successfully."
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
