#!/bin/sh

########################################################################
# install_munin.sh: Install and configure Munin monitoring
#
#  Description:
#  This script installs and configures Munin and Munin-node,
#  ensuring necessary permissions and configurations are applied
#  automatically without requiring manual edits. Apache, this script's
#  required and managed web server, is installed together with Munin so
#  the Apache service and htpasswd it provides are ready for configuration.
#
#  Author: id774 (More info: https://id774.net)
#  Source Code: https://github.com/id774/scripts
#  License: The GPL version 3, or LGPL version 3 (Dual License).
#  Contact: idnanashi@gmail.com
#
#  Usage:
#  Run the script directly:
#      ./install_munin.sh
#
#  This script installs Munin, configures it, and restarts necessary services.
#
#  Notes:
#  - The script is designed for Debian-based systems.
#  - Internet connectivity is required for package installation.
#  - Ensure that $SCRIPTS is set correctly before execution.
#  - Apache is installed and managed by this script as a required service.
#  - Munin Node uses IPv4 when its configuration specifies a wildcard
#    listening address, preserving inline comments and symbolic links.
#    Explicit listening addresses and unchanged files are not rewritten.
#  - This script also sets up monitoring of the local host by creating the
#    following files. It creates the second file only if the
#    process_monitoring plugin is installed. It never changes either file
#    if it already exists.
#      /etc/munin/munin-conf.d/localhost.conf
#      /etc/munin/plugin-conf.d/local
#  - If one of these files cannot be created, the script displays a warning
#    and continues without it.
#  - Settings in other Munin configuration files are outside the scope of
#    this check. The created files may override them. If you keep settings
#    for the local host or the plugin in other files, move them to the two
#    files above before running this script.
#
#  Exit Status:
#  - If the system is not Linux, the script exits with an error.
#  - If required commands are missing, the script exits with an error.
#  - Errors from underlying commands should be resolved based on their output.
#
#  Version History:
#  v1.9 2026-12-28
#       Set up monitoring of the local host during installation.
#  v1.8 2026-12-22
#       Replace Munin Node wildcard addresses with IPv4 while preserving
#       comments, symbolic links, and unchanged configuration files.
#  v1.7 2026-09-11
#       Provision Apache with Munin so htpasswd and the restarted Apache
#       service are established by package installation instead of startup
#       checks.
#  v1.6 2026-07-11
#       Replace the awk {n,} interval expression in usage() with a portable
#       equivalent, since mawk on some systems matches it incorrectly.
#  v1.5 2025-06-23
#       Unified usage output to display full script header and support common help/version options.
#  v1.4 2025-04-26
#       Exit immediately on critical failures and
#       ensure success message is shown only if all steps succeed.
#  v1.3 2025-04-13
#       Unify log level formatting using [INFO], [WARN], and [ERROR] tags.
#  v1.2 2025-03-26
#       Improve robustness with verbose and forced symbolic link operations in Apache config.
#  v1.1 2025-03-22
#       Unify usage information by extracting help text from header comments.
#  v1.0 2025-03-13
#       Initial release.
#  [Further version history truncated for brevity]
#  v0.1 2011-07-07
#       First.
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

# Check if SCRIPTS variable is set
check_scripts() {
    if [ -z "$SCRIPTS" ]; then
        echo "[ERROR] SCRIPTS environment variable is not set." >&2
        echo "Please set the SCRIPTS variable to the install and configure Munin monitoring script." >&2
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

# Check if sed supports --follow-symlinks
check_sed_follow_symlinks() {
    if ! sudo sed --follow-symlinks '' /dev/null >/dev/null 2>&1; then
        echo "[ERROR] sed does not support --follow-symlinks." >&2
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

# Install Munin and dependencies
install_munin() {
    echo "[INFO] Installing Munin and dependencies..."
    if ! sudo apt-get -y install munin munin-node apache2; then
        echo "[ERROR] Failed to install Munin packages." >&2
        exit 1
    fi
    # The installed apache2 package establishes the Apache service and pulls in
    # apache2-utils, which provides htpasswd. Do not recheck those package
    # postconditions here.
}

# Configure Munin
configure_munin() {
    echo "[INFO] Configuring Munin..."
    if ! sudo cp -v "$SCRIPTS/etc/munin-apache.conf" /etc/munin/apache.conf; then
        echo "[ERROR] Failed to copy apache.conf for Munin." >&2
        exit 1
    fi
    test -f /home/backup/etc/munin/apache.conf && sudo cp /home/backup/etc/munin/apache.conf /etc/munin/apache.conf
    sudo chown root:root /etc/munin/apache.conf
    test -f /etc/munin/apache24.conf && sudo rm -vf /etc/munin/apache24.conf && sudo ln -snf /etc/munin/apache.conf /etc/munin/apache24.conf
}

# Configure Munin Node to support systems with IPv6 disabled
configure_munin_node() {
    echo "[INFO] Configuring Munin Node..."
    if ! sudo test -f /etc/munin/munin-node.conf; then
        echo "[ERROR] Failed to configure Munin Node." >&2
        exit 1
    fi

    sudo grep -q \
        '^[[:space:]]*host[[:space:]][[:space:]]*\*[[:space:]]*\(#.*\)\{0,1\}$' \
        /etc/munin/munin-node.conf
    case $? in
        0)
            # Wildcard address found, proceed with the update
            ;;
        1)
            # No wildcard address found, skip the update
            return 0
            ;;
        *)
            # Configuration inspection failed, abort installation
            echo "[ERROR] Failed to configure Munin Node." >&2
            exit 1
            ;;
    esac

    if ! sudo sed --follow-symlinks -i \
        's/^[[:space:]]*host[[:space:]][[:space:]]*\*[[:space:]]*\(#.*\)\{0,1\}$/host 0.0.0.0\1/' \
        /etc/munin/munin-node.conf; then
        echo "[ERROR] Failed to configure Munin Node." >&2
        exit 1
    fi
}

# Check whether a path exists, even if it is a broken symbolic link
path_exists() {
    sudo test -e "$1" || sudo test -L "$1"
}

# Tell Munin to collect data from the local host
create_node_definition() {
    NODE_CONF="/etc/munin/munin-conf.d/localhost.conf"

    if path_exists "$NODE_CONF"; then
        echo "[INFO] Keeping the existing file: $NODE_CONF"
        return 0
    fi

    HOST_FQDN=$(hostname -f 2>/dev/null)
    if [ -z "$HOST_FQDN" ]; then
        echo "[WARN] $NODE_CONF was not created because the host name could not be determined. The script will continue." >&2
        return 0
    fi

    echo "[INFO] Creating $NODE_CONF..."
    if ! sudo tee "$NODE_CONF" > /dev/null <<EOF
[$HOST_FQDN]
    address 127.0.0.1
    use_node_name yes
EOF
    then
        # An incomplete file would be kept as an existing file on the next run
        sudo rm -f "$NODE_CONF"
        echo "[WARN] $NODE_CONF could not be created. The script will continue." >&2
        return 0
    fi
    sudo chmod 0644 "$NODE_CONF"
}

# Choose which processes the process_monitoring plugin monitors
create_plugin_configuration() {
    PLUGIN_CONF="/etc/munin/plugin-conf.d/local"

    if path_exists "$PLUGIN_CONF"; then
        echo "[INFO] Keeping the existing file: $PLUGIN_CONF"
        return 0
    fi

    echo "[INFO] Creating $PLUGIN_CONF..."
    if ! sudo tee "$PLUGIN_CONF" > /dev/null <<'EOF'
[process_monitoring]
user root
env.postgres 0
env.mysql 0
env.xrdp 0
EOF
    then
        # An incomplete file would be kept as an existing file on the next run
        sudo rm -f "$PLUGIN_CONF"
        echo "[WARN] $PLUGIN_CONF could not be created. The script will continue." >&2
        return 0
    fi
    sudo chmod 0644 "$PLUGIN_CONF"
}

# Set up monitoring of the local host
configure_local_monitoring() {
    create_node_definition

    if [ -f /usr/local/share/munin/plugins/process_monitoring ]; then
        create_plugin_configuration
    fi
}

# Configure authentication
configure_authentication() {
    echo "[INFO] Configuring Munin authentication..."
    if [ ! -r /etc/apache2/.htpasswd ]; then
        echo "[INFO] Creating new Munin admin user..."
        if ! sudo htpasswd -cb /etc/apache2/.htpasswd admin adminpassword; then
            echo "[ERROR] Failed to create .htpasswd for Munin." >&2
            exit 1
        fi
    fi
    sudo chown root:www-data /etc/apache2/.htpasswd
    sudo chmod 0640 /etc/apache2/.htpasswd
}

# Restart services
restart_services() {
    echo "[INFO] Restarting services..."
    if ! sudo systemctl restart munin-node; then
        echo "[ERROR] Failed to restart munin-node." >&2
        exit 1
    fi
    if ! sudo systemctl restart apache2; then
        echo "[ERROR] Failed to restart apache2." >&2
        exit 1
    fi
}

# Main entry point of the script
main() {
    case "$1" in
        -h|--help|-v|--version) usage ;;
    esac

    # Perform initial checks
    check_system
    check_scripts
    check_commands systemctl apt-get cp chown chmod rm ln grep sed tee hostname
    check_sudo
    check_sed_follow_symlinks

    # Run the installation process
    install_munin
    configure_munin
    configure_munin_node
    configure_local_monitoring
    configure_authentication
    restart_services
    "$SCRIPTS/installer/munin_plugins_links.sh" -c

    echo "[INFO] Munin installation and configuration completed successfully."
    return 0
}

# Execute main function
main "$@"
