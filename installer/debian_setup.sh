#!/bin/sh

########################################################################
# debian_setup.sh: Debian batch setup script
#
#  Description:
#  Apply and configure the following on Debian-based systems:
#    - Shell & accounts:
#        * Set /bin/zsh as the login shell for the current user and for root.
#    - Dotfiles & editors:
#        * Install base dotfiles and SSH files, including keys for the admin
#          account, via installer/install_dotfiles.sh.
#        * dot_zsh: clone or update id774/dot_zsh, symlink to $HOME/dot_zsh, then run install_dotzsh.sh.
#        * dot_vim: when Vim is available, run installer/install_dotvim.sh.
#        * dot_emacs: when Emacs is available and local configs are absent, clone id774/dot_emacs,
#          symlink to $HOME/dot_emacs, then run install_dotemacs.sh.
#    - Sysadmin utilities & helpers:
#        * Deploy sysadmin scripts by uninstalling then reinstalling to refresh
#          (setup_sysadmin_scripts.sh).
#        * Set up a consistent python command symlink (setup_python_symlink.sh).
#    - Security & AV:
#        * Suppress noisy freshclam syslog entries (disable_freshclam_syslog.sh).
#        * Apply security-related configs:
#            - iptables rules (setup_iptables.sh)
#            - PAM hardening for su (setup_pamd.sh)
#            - secure TTY configuration (setup_securetty.sh)
#            - rsyslog configuration for cron (setup_rsyslog_cron.sh)
#    - Monitoring & services:
#        * Clone or update id774/munin-plugins, symlink to $HOME/munin-plugins,
#          install process_monitoring and systemd_failed only when their
#          deployed plugin files are missing, then install/configure Munin.
#          Existing plugin files are preserved during batch setup.
#        * Configure memcached daemon settings (setup_memcached_conf.sh).
#    - User environment & system messaging:
#        * Install standard crontab entries (setup_crontab.sh).
#        * Install common shell aliases (setup_aliases.sh).
#        * Configure system MOTD (setup_motd.sh).
#    - Scheduled jobs:
#        * Reinstall selected configured cron jobs after applying system
#          configuration. Select each job only when sudo test -f succeeds
#          for its selection file. A nonzero check result skips that job,
#          including when the check fails because of insufficient
#          permissions. For deferred-sync, /etc/opt/deferred-sync/sync.conf
#          is the selection file.
#        * Refresh jobs in this order through their existing installers:
#          deferred-sync, get_resources, chkrootkit, clamscan,
#          apache_log_analysis, fix-permissions, munin-symlink, munin-sync,
#          run_tests, rsync_backup, and smart_check.
#    - Python user environment:
#        * When /opt/python/current/bin/python exists, configure IPython dotfiles (setup_dot_ipython.sh).
#    - Permissions & kernel tuning:
#        * Enforce ownership root:root for /usr/src and /usr/local/src.
#        * Apply kernel parameters via configure_sysctl.sh --apply.
#    - Cleanup:
#        * Remove the user's ~/.bash_history.
#
#  Author: id774 (More info: https://id774.net)
#  Source Code: https://github.com/id774/scripts
#  License: The GPL version 3, or LGPL version 3 (Dual License).
#  Contact: idnanashi@gmail.com
#
#  Usage:
#  Run the script directly:
#      ./debian_setup.sh
#
#  Ensure that required setup scripts exist in the designated directory.
#  This script verifies system compatibility and necessary privileges before execution.
#
#  Notes:
#  - The script is designed for Debian-based systems (Debian, Ubuntu, etc.).
#  - Internet connectivity is required for downloading dotfiles and system utilities.
#  - Review and modify the installation scripts as needed before execution.
#  - Reinstalling configured jobs does not install jobs that are not selected.
#  - deferred-sync reinstallation requires $HOME/deferred-sync/install.sh.
#  - Cron installers run as the invoking user and perform their own privilege
#    escalation. The caller must already have their required normal access
#    rights. Job selection does not verify access inside each installer.
#
#  Exit Status:
#  - If the system is not Linux, the script exits with an error.
#  - If required commands are missing, the script exits with an error.
#  - If the user lacks sudo privileges, execution is halted.
#  - Errors from underlying scripts should be resolved based on their output.
#  - Individual cron installer failures are reported without stopping setup.
#
#  Version History:
#  v2.7 2026-12-27
#       Refresh the smart_check cron job when it is configured.
#  v2.6 2026-12-18
#       Copy SSH files with install_dotfiles.sh, including keys for the admin
#       account.
#  v2.5 2026-11-16
#       Refresh selected cron jobs and log setup script execution.
#       Install missing Munin plugins without overwriting deployed copies.
#  v2.4 2026-09-20
#       Keep local dotfile and monitoring failures from stopping unrelated
#       setup, localize optional prerequisites, and require executable commands.
#  v2.3 2026-09-06
#       Check uname before using it for system detection.
#  v2.2 2026-07-11
#       Replace the awk {n,} interval expression in usage() with a portable
#       equivalent, since mawk on some systems matches it incorrectly.
#  v2.1 2026-06-03
#       Remove automatic TrueCrypt and VeraCrypt installation from the Debian setup workflow.
#  v2.0 2025-08-20
#       Expanded header documentation to enumerate all applied configuration
#       steps and system tuning tasks for consistency and transparency.
#  v1.5 2025-08-16
#       Add safe_symlink helper and replace non-POSIX `ln -snf` with safe symlink creation.
#       Update check_commands to include chsh and mkdir.
#  v1.4 2025-06-23
#       Unified usage output to display full script header and support common help/version options.
#  v1.3 2025-04-13
#       Unify log level formatting using [INFO], [WARN], and [ERROR] tags.
#  v1.2 2025-03-26
#       Add setup logic for munin-plugins repository and install process_monitoring plugin.
#  v1.1 2025-03-22
#       Unify usage information by extracting help text from header comments.
#  v1.0 2025-03-13
#       Initial release.
#  [Further version history truncated for brevity]
#  v0.1 2011-09-28
#       First version.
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

# Verify script environment
setup_environment() {
    SCRIPTS="$HOME/scripts"
    if [ ! -d "$SCRIPTS" ]; then
        echo "[ERROR] Directory '$SCRIPTS' does not exist. Please create it or specify the correct path." >&2
        exit 1
    fi
}

# Check whether an optional command resolves to an executable path
command_is_usable() {
    optional_cmd_path=$(command -v "$1" 2>/dev/null)
    [ -n "$optional_cmd_path" ] && [ -x "$optional_cmd_path" ]
}

# Check if the user has sudo privileges
check_sudo() {
    check_commands sudo
    if ! sudo -v 2>/dev/null; then
        echo "[ERROR] This script requires sudo privileges. Please run as a user with sudo access." >&2
        exit 1
    fi
}

# Create safe symlink. $1: source, $2: linkpath
safe_symlink() {
    src="$1"; link="$2"

    # Require source
    if [ ! -e "$src" ]; then
        echo "[INFO] The script will skip the link operation because the source $src was not found."
        return 0
    fi

    # Fast path if readlink exists and already correct
    if command_is_usable readlink && [ -L "$link" ]; then
        tgt="$(readlink "$link" 2>/dev/null || echo)"
        if [ "$tgt" = "$src" ]; then
            echo "[INFO] Unchanged: $link -> $src"
            return 0
        fi
    fi

    # Remove existing file or symlink. Never remove directories
    if [ -L "$link" ] || [ -f "$link" ]; then
        ${SUDO:-} rm -f "$link" || { echo "[ERROR] Failed to remove $link" >&2; return 1; }
    elif [ -d "$link" ]; then
        echo "[WARN] $link is a directory. The script will stop this link operation to avoid removing the directory." >&2
        return 1
    fi

    # Create symlink
    if ${SUDO:-} ln -s "$src" "$link"; then
        echo "[INFO] Linked $link -> $src"
    else
        echo "[WARN] Failed to create symlink $link -> $src" >&2
        return 1
    fi
}

# Set zsh as the default shell for the user and root
set_zsh_to_default() {
    if [ ! -x /bin/zsh ] || ! command_is_usable getent || \
       ! command_is_usable cut || ! command_is_usable chsh; then
        echo "[INFO] Skipping default shell setup: a required command is not available."
        return 0
    fi

    if [ "$(getent passwd "$USER" | cut -d: -f7)" != "/bin/zsh" ]; then
        chsh -s /bin/zsh
    fi

    if [ "$(getent passwd root | cut -d: -f7)" != "/bin/zsh" ]; then
        sudo chsh -s /bin/zsh root
    fi
}

# Install various dotfiles configurations
install_dot_files() {
    echo "[INFO] Executing: $SCRIPTS/installer/install_dotfiles.sh --ssh --ssh-admin-auth --ssh-admin-key"
    "$SCRIPTS/installer/install_dotfiles.sh" --ssh --ssh-admin-auth --ssh-admin-key
}

install_dot_zsh() {
    if [ ! -d "$HOME/local/github" ] && ! mkdir -p "$HOME/local/github"; then
        echo "[ERROR] Failed to create $HOME/local/github." >&2
        return 1
    fi
    if ! cd "$HOME/local/github"; then
        echo "[ERROR] Failed to change directory to $HOME/local/github." >&2
        return 1
    fi

    if [ ! -d "dot_zsh" ]; then
        if ! command_is_usable git; then
            echo "[INFO] Skipping dot_zsh setup: 'git' is not available."
            return 0
        fi
        if ! git clone https://github.com/id774/dot_zsh.git; then
            echo "[ERROR] Failed to clone dot_zsh." >&2
            return 1
        fi
    else
        if [ -d "dot_zsh/.git" ] && command_is_usable git; then
            if ! (cd dot_zsh && git pull); then
                echo "[ERROR] Failed to update dot_zsh." >&2
            fi
        fi
    fi

    if ! cd "$HOME/local/github/dot_zsh"; then
        echo "[ERROR] Failed to change directory to $HOME/local/github/dot_zsh." >&2
        return 1
    fi
    safe_symlink "$HOME/local/github/dot_zsh" "$HOME/dot_zsh"
    echo "[INFO] Executing: $HOME/local/github/dot_zsh/install_dotzsh.sh"
    "$HOME/local/github/dot_zsh/install_dotzsh.sh"
}

install_dot_vim() {
    if command_is_usable vim; then
        echo "[INFO] Executing: $SCRIPTS/installer/install_dotvim.sh"
        "$SCRIPTS/installer/install_dotvim.sh"
    fi
}

install_dot_emacs() {
    if [ ! -d "$HOME/local/github/dot_emacs" ] && [ ! -d "/usr/local/etc/emacs.d/elisp" ] && command_is_usable emacs; then
        if ! command_is_usable git; then
            echo "[INFO] Skipping dot_emacs setup: 'git' is not available."
            return 0
        fi

        if [ ! -d "$HOME/local/github" ] && ! mkdir -p "$HOME/local/github"; then
            echo "[ERROR] Failed to create $HOME/local/github." >&2
            return 1
        fi
        if ! cd "$HOME/local/github"; then
            echo "[ERROR] Failed to change directory to $HOME/local/github." >&2
            return 1
        fi
        if ! git clone https://github.com/id774/dot_emacs.git; then
            echo "[ERROR] Failed to clone dot_emacs." >&2
            return 1
        fi
        safe_symlink "$HOME/local/github/dot_emacs" "$HOME/dot_emacs"
        echo "[INFO] Executing: $HOME/local/github/dot_emacs/install_dotemacs.sh"
        "$HOME/local/github/dot_emacs/install_dotemacs.sh"
    fi
}

# Setup various system utilities
setup_sysadmin_scripts() {
    echo "[INFO] Executing: $SCRIPTS/installer/setup_sysadmin_scripts.sh uninstall"
    "$SCRIPTS/installer/setup_sysadmin_scripts.sh" uninstall
    echo "[INFO] Executing: $SCRIPTS/installer/setup_sysadmin_scripts.sh install"
    "$SCRIPTS/installer/setup_sysadmin_scripts.sh" install
}

setup_python_symlink() {
    echo "[INFO] Executing: $SCRIPTS/installer/setup_python_symlink.sh"
    "$SCRIPTS/installer/setup_python_symlink.sh"
}

setup_munin() {
    plugin_ready=1

    if [ ! -d "$HOME/local/github" ] && ! mkdir -p "$HOME/local/github"; then
        echo "[ERROR] Failed to create $HOME/local/github." >&2
        plugin_ready=0
    fi

    if [ "$plugin_ready" -eq 1 ] && ! cd "$HOME/local/github"; then
        echo "[ERROR] Failed to change directory to $HOME/local/github." >&2
        plugin_ready=0
    fi

    if [ "$plugin_ready" -eq 1 ]; then
        if [ ! -d "munin-plugins" ]; then
            if ! command_is_usable git; then
                echo "[INFO] Skipping munin-plugins setup: 'git' is not available."
                plugin_ready=0
            elif ! git clone https://github.com/id774/munin-plugins.git; then
                echo "[ERROR] Failed to clone munin-plugins." >&2
                plugin_ready=0
            fi
        else
            if [ -d "munin-plugins/.git" ] && command_is_usable git; then
                if ! (cd munin-plugins && git pull); then
                    echo "[ERROR] Failed to update munin-plugins." >&2
                fi
            fi
        fi
    fi

    if [ "$plugin_ready" -eq 1 ]; then
        safe_symlink "$HOME/local/github/munin-plugins" "$HOME/munin-plugins"

        if [ ! -f /usr/local/share/munin/plugins/process_monitoring ]; then
            echo "[INFO] Executing: $HOME/local/github/munin-plugins/installer/install_process_monitoring.sh"
            "$HOME/local/github/munin-plugins/installer/install_process_monitoring.sh"
        fi

        if [ ! -f /usr/local/share/munin/plugins/systemd_failed ]; then
            echo "[INFO] Executing: $HOME/local/github/munin-plugins/installer/install_systemd_failed.sh"
            "$HOME/local/github/munin-plugins/installer/install_systemd_failed.sh"
        fi
    fi

    echo "[INFO] Executing: $SCRIPTS/installer/install_munin.sh"
    "$SCRIPTS/installer/install_munin.sh"
}

setup_config_files() {
    # Security hardening
    echo "[INFO] Executing: $SCRIPTS/installer/setup_iptables.sh"
    "$SCRIPTS/installer/setup_iptables.sh"
    echo "[INFO] Executing: $SCRIPTS/installer/setup_pamd.sh"
    "$SCRIPTS/installer/setup_pamd.sh"
    echo "[INFO] Executing: $SCRIPTS/installer/setup_securetty.sh"
    "$SCRIPTS/installer/setup_securetty.sh"
    echo "[INFO] Executing: $SCRIPTS/installer/setup_rsyslog_cron.sh"
    "$SCRIPTS/installer/setup_rsyslog_cron.sh"
    echo "[INFO] Executing: $SCRIPTS/installer/setup_rsyslog_logrotate.sh"
    "$SCRIPTS/installer/setup_rsyslog_logrotate.sh"

    # System services and daemons
    echo "[INFO] Executing: $SCRIPTS/installer/setup_memcached_conf.sh"
    "$SCRIPTS/installer/setup_memcached_conf.sh"
    echo "[INFO] Executing: $SCRIPTS/installer/setup_ntp_restart_policy.sh"
    "$SCRIPTS/installer/setup_ntp_restart_policy.sh"
    echo "[INFO] Executing: $SCRIPTS/installer/disable_freshclam_syslog.sh"
    "$SCRIPTS/installer/disable_freshclam_syslog.sh"

    # User environment and utilities
    echo "[INFO] Executing: $SCRIPTS/installer/setup_crontab.sh"
    "$SCRIPTS/installer/setup_crontab.sh"
    echo "[INFO] Executing: $SCRIPTS/installer/setup_aliases.sh"
    "$SCRIPTS/installer/setup_aliases.sh"
    echo "[INFO] Executing: $SCRIPTS/installer/setup_motd.sh"
    "$SCRIPTS/installer/setup_motd.sh"
}

# Reinstall a cron job selected by a successful privileged file check
reinstall_cronjob() {
    if ! sudo test -f "$1"; then
        return 0
    fi

    echo "[INFO] Executing: $2"

    if ! SCRIPTS="$SCRIPTS" "$2"; then
        echo "[ERROR] Failed to reinstall cron job: $2" >&2
        return 1
    fi
}

# Reinstall configured cron jobs
reinstall_cronjobs() {
    reinstall_cronjob /etc/opt/deferred-sync/sync.conf "$HOME/deferred-sync/install.sh"
    reinstall_cronjob /etc/cron.hourly/get_resources "$SCRIPTS/installer/install_get_resources.sh"
    reinstall_cronjob /etc/cron.weekly/chkrootkit "$SCRIPTS/installer/install_chkrootkit.sh"
    reinstall_cronjob /etc/cron.d/clamscan "$SCRIPTS/installer/install_clamscan.sh"
    reinstall_cronjob /etc/cron.daily/apache_log_analysis "$SCRIPTS/installer/install_apache_log_analysis.sh"
    reinstall_cronjob /etc/cron.daily/fix-permissions "$SCRIPTS/installer/install_fix-permissions.sh"
    reinstall_cronjob /etc/cron.d/munin-symlink "$SCRIPTS/installer/install_munin-symlink.sh"
    reinstall_cronjob /etc/cron.d/munin-sync "$SCRIPTS/installer/install_munin-sync.sh"
    reinstall_cronjob /etc/cron.d/run_tests "$SCRIPTS/installer/install_run_tests.sh"
    reinstall_cronjob /etc/cron.hourly/rsync_backup "$SCRIPTS/installer/install_rsync_backup.sh"
    reinstall_cronjob /etc/cron.d/smart_check "$SCRIPTS/installer/install_smart_check.sh"
}

setup_dot_ipython() {
    if [ -x /opt/python/current/bin/python ]; then
        echo "[INFO] Executing: $SCRIPTS/installer/setup_dot_ipython.sh"
        "$SCRIPTS/installer/setup_dot_ipython.sh"
    fi
}

# Set permissions for key directories
set_permissions() {
    sudo chown -R root:root /usr/src
    sudo chown -R root:root /usr/local/src
}

# Configure system settings
configure_sysctl() {
    echo "[INFO] Executing: $SCRIPTS/installer/configure_sysctl.sh --apply"
    "$SCRIPTS/installer/configure_sysctl.sh" --apply
}

# Erase history files
erase_history() {
    rm -vf "$HOME/.bash_history"
}

# Main entry point of the script
main() {
    case "$1" in
        -h|--help|-v|--version) usage ;;
    esac

    check_system
    setup_environment
    check_sudo
    set_zsh_to_default
    install_dot_files
    install_dot_zsh
    install_dot_vim
    install_dot_emacs
    setup_sysadmin_scripts
    setup_python_symlink
    setup_munin
    setup_config_files
    reinstall_cronjobs
    setup_dot_ipython
    set_permissions
    configure_sysctl
    erase_history

    echo "[INFO] Debian setup completed."
    return 0
}

# Execute main function
main "$@"
