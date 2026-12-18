#!/bin/sh

########################################################################
# macos_setup.sh: macOS Batch Setup Script
#
#  Description:
#  Apply the following macOS setup steps in order:
#    - Dotfiles & editors:
#        * Install base dotfiles and SSH files, including keys for the admin
#          account, via installer/install_dotfiles.sh.
#        * dot_zsh: clone/update id774/dot_zsh, create $HOME/dot_zsh symlink,
#          then run install_dotzsh.sh.
#        * dot_vim: when Vim is available, run installer/install_dotvim.sh.
#        * dot_emacs: when Emacs is available and local configs are absent,
#          clone id774/dot_emacs, create symlink, then run install_dotemacs.sh.
#    - Sysadmin utilities:
#        * Deploy sysadmin scripts (uninstall → install) via setup_sysadmin_scripts.sh.
#        * Create emergency administrator account via create_emergencyadmin.sh.
#    - Python/IPython:
#        * When /opt/python/current/bin/python exists, configure IPython dotfiles
#          via setup_dot_ipython.sh.
#    - Finder & system tweaks:
#        * Apply Finder preferences via macos_finder_settings.sh.
#        * Enable system folder localizations via macos_system_folder_localizations.sh.
#        * Fix zsh compinit cache issues via fix_compinit.sh.
#    - Permissions:
#        * Enforce root:wheel ownership on /opt/python, /opt/ruby, /opt/node,
#          and /usr/local/src when those directories exist.
#    - Cleanup:
#        * Remove the user's shell history (~/.bash_history only).
#
#  Author: id774 (More info: https://id774.net)
#  Source Code: https://github.com/id774/scripts
#  License: The GPL version 3, or LGPL version 3 (Dual License).
#  Contact: idnanashi@gmail.com
#
#  Usage:
#      ./macos_setup.sh
#
#  Requirements:
#  - Must be run on macOS (Darwin).
#  - SUDO privileges are required.
#  - The $HOME/scripts directory must contain all referenced installer scripts.
#
#  Notes:
#  - This script installs/configures dot_zsh, dot_vim, and dot_emacs when applicable.
#  - It also deploys sysadmin utilities, IPython profile (when present),
#    applies Finder/localization tweaks, fixes zsh compinit cache,
#    normalizes ownership of key directories, and cleans shell history.
#
#  Exit Conditions:
#  - Exits with error if not run on macOS.
#  - Exits if required commands are missing or not executable.
#  - Exits if sudo privileges are not granted.
#
#  Version History:
#  v2.6 2026-12-18
#       Copy SSH files with install_dotfiles.sh, including keys for the admin
#       account.
#  v2.5 2026-11-16
#       Log setup scripts before execution.
#  v2.4 2026-09-25
#       Add /opt/node ownership normalization and skip missing permission targets.
#  v2.3 2026-09-20
#       Keep local dotfile failures from stopping unrelated setup, localize
#       optional prerequisites, and require resolved commands to be executable.
#  v2.2 2026-09-06
#       Check uname before using it for system detection.
#  v2.1 2026-07-11
#       Replace the awk {n,} interval expression in usage() with a portable
#       equivalent, since mawk on some systems matches it incorrectly.
#  v2.0 2025-08-23
#       Expanded header documentation to enumerate all applied configuration
#       steps and tweaks. Refined cleanup to remove only ~/.bash_history.
#  v1.2 2025-06-23
#       Unified usage output to display full script header and support common help/version options.
#  v1.1 2025-04-13
#       Unify log level formatting using [INFO], [WARN], and [ERROR] tags.
#  v1.0 2025-03-23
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
    ln -snf "$HOME/local/github/dot_zsh" "$HOME/dot_zsh"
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
        if ! cd; then
            echo "[ERROR] Failed to change directory to $HOME." >&2
            return 1
        fi
        ln -snf "$HOME/local/github/dot_emacs"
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

setup_dot_ipython() {
    if [ -x /opt/python/current/bin/python ]; then
        echo "[INFO] Executing: $SCRIPTS/installer/setup_dot_ipython.sh"
        "$SCRIPTS/installer/setup_dot_ipython.sh"
    fi
}

setup_emergencyadmin() {
    echo "[INFO] Executing: $SCRIPTS/installer/create_emergencyadmin.sh"
    "$SCRIPTS/installer/create_emergencyadmin.sh"
}

finder_settings() {
    echo "[INFO] Executing: $SCRIPTS/installer/macos_finder_settings.sh"
    "$SCRIPTS/installer/macos_finder_settings.sh"
}

folder_localization() {
    echo "[INFO] Executing: $SCRIPTS/installer/macos_system_folder_localizations.sh enable"
    "$SCRIPTS/installer/macos_system_folder_localizations.sh" enable
}

fix_compinit() {
    echo "[INFO] Executing: $SCRIPTS/fix_compinit.sh"
    "$SCRIPTS/fix_compinit.sh"
}

# Set permissions for key directories
set_permissions() {
    for dir in /opt/python /opt/ruby /opt/node /usr/local/src; do
        [ -d "$dir" ] || continue
        sudo chown -R root:wheel "$dir"
    done
}

# Erase history files
erase_history() {
    sudo rm -vf "$HOME/.bash_history"
}

# Main entry point of the script
main() {
    case "$1" in
        -h|--help|-v|--version) usage ;;
    esac

    check_system
    setup_environment
    check_sudo
    install_dot_files
    install_dot_zsh
    install_dot_vim
    install_dot_emacs
    setup_sysadmin_scripts
    setup_dot_ipython
    setup_emergencyadmin
    finder_settings
    fix_compinit
    folder_localization
    set_permissions
    erase_history

    echo "[INFO] macOS setup completed."
    return 0
}

# Execute main function
main "$@"
