#!/bin/sh

########################################################################
# install_smart_check.sh: SMART Check Setup Script
#
#  Description:
#  This script sets up scheduled SMART self-tests by deploying
#  smart_check.sh, the smart_check cron script, a configuration file, a cron
#  definition, a log file, and a log rotation definition. It can be run
#  repeatedly. A repeated run updates the scripts and restores ownership and
#  permissions, but keeps the existing configuration, cron definition, and
#  log rotation definition.
#
#  Author: id774 (More info: https://id774.net)
#  Source Code: https://github.com/id774/scripts
#  License: The GPL version 3, or LGPL version 3 (Dual License).
#  Contact: idnanashi@gmail.com
#
#  Usage:
#      ./install_smart_check.sh
#      ./install_smart_check.sh --uninstall
#
#  Options:
#      -u, --uninstall   Remove the installed files except the logs.
#      -h, --help        Display this help message.
#      -v, --version     Display this help message.
#
#  Requirements:
#  - Linux system.
#  - The invoking user must have sudo privileges.
#  - Installation requires SCRIPTS to point to the repository.
#  - smartmontools must be installed.
#  - The get-device command must be installed and available in PATH.
#
#  Exit Status:
#  0: Success or usage display.
#  1: Prerequisite, installation, or uninstallation failure.
#  126: Required command exists but is not executable.
#  127: Required command is not found.
#
#  Notes:
#  - Deploys:
#      - smart_check.sh and smart_check to /etc/cron.exec
#      - smart_check.conf to /etc/cron.config
#      - logrotate configuration to /etc/logrotate.d/smart_check
#      - cron definition to /etc/cron.d/smart_check
#  - The short test starts at 02:11 every Saturday, and the long test starts at
#    03:11 on the first day of each month.
#  - The initial configuration contains only the root file system. Add the
#    mount points of other disks to /etc/cron.config/smart_check.conf.
#  - The --uninstall option also removes the configuration file. The log file
#    /var/log/sysadmin/smart_check.log is preserved.
#
#  Version History:
#  v1.0 2026-12-27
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

# Set the mode and the standard ownership of a deployed path
set_attributes() {
    if ! sudo chown root:adm "$2"; then
        echo "[ERROR] Failed to set ownership on $2." >&2
        exit 1
    fi
    if ! sudo chmod "$1" "$2"; then
        echo "[ERROR] Failed to set permissions on $2." >&2
        exit 1
    fi
}

# Create required directories with proper permissions
setup_directories() {
    echo "[INFO] Setting up directories."
    for dir in /etc/cron.exec /etc/cron.config /var/log/sysadmin; do
        if ! sudo mkdir -p "$dir"; then
            echo "[ERROR] Failed to create $dir." >&2
            exit 1
        fi
        set_attributes 0750 "$dir"
    done
}

# Deploy the main script and the script started by cron
deploy_scripts() {
    echo "[INFO] Deploying scripts."
    for script in smart_check.sh cron/bin/smart_check; do
        if ! sudo cp "$SCRIPTS/$script" /etc/cron.exec/; then
            echo "[ERROR] Failed to copy $script to /etc/cron.exec." >&2
            exit 1
        fi
        set_attributes 0740 "/etc/cron.exec/${script##*/}"
    done
}

# Deploy a configuration file without overwriting an existing one
deploy_configuration() {
    if sudo test -f "$2"; then
        echo "[INFO] Configuration file already exists: $2"
        echo "[INFO] Skipping copy to preserve existing configuration."
    else
        echo "[INFO] Deploying $2."
        if ! sudo cp "$SCRIPTS/$1" "$2"; then
            echo "[ERROR] Failed to copy $1 to $2." >&2
            exit 1
        fi
    fi
    set_attributes 0640 "$2"
}

# Set up log file and permissions
setup_log_file() {
    LOG_FILE=/var/log/sysadmin/smart_check.log

    if ! sudo test -f "$LOG_FILE"; then
        echo "[INFO] Creating $LOG_FILE."
        if ! sudo touch "$LOG_FILE"; then
            echo "[ERROR] Failed to create $LOG_FILE." >&2
            exit 1
        fi
    fi
    set_attributes 0640 "$LOG_FILE"
}

# Perform installation steps
install() {
    check_system
    check_commands cp chmod chown mkdir touch smartctl get-device
    check_scripts
    check_sudo

    echo "[INFO] Starting smart_check installation."

    setup_directories
    deploy_scripts
    deploy_configuration etc/smart_check.conf /etc/cron.config/smart_check.conf
    setup_log_file
    deploy_configuration cron/etc/logrotate.d/smart_check /etc/logrotate.d/smart_check

    # Deploy the cron definition last so that an incomplete installation is
    # never scheduled.
    deploy_configuration cron/etc/cron.d/smart_check /etc/cron.d/smart_check

    echo "[INFO] Installation completed successfully."
    echo "[INFO] List the disks to check in /etc/cron.config/smart_check.conf."
    echo "[INFO] Confirm them with: sudo /etc/cron.exec/smart_check.sh --dry-run"
}

# Remove installed files except logs
uninstall() {
    check_system
    check_commands rm
    check_sudo

    echo "[INFO] Starting smart_check uninstallation."

    # Remove the cron definition first so that the job is no longer scheduled.
    for path in \
        /etc/cron.d/smart_check \
        /etc/cron.exec/smart_check \
        /etc/cron.exec/smart_check.sh \
        /etc/cron.config/smart_check.conf \
        /etc/logrotate.d/smart_check
    do
        if sudo test -e "$path"; then
            echo "[INFO] Removing $path."
            if ! sudo rm -f "$path"; then
                echo "[ERROR] Failed to remove $path." >&2
                exit 1
            fi
        else
            echo "[INFO] $path was not found. Skipping."
        fi
    done

    echo "[INFO] Uninstallation completed. The log file /var/log/sysadmin/smart_check.log is preserved."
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
