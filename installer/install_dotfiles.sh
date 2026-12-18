#!/bin/sh

########################################################################
# install_dotfiles.sh: Deploy and Configure User Dotfiles
#
#  Description:
#  This script automates the deployment and configuration of user dotfiles
#  across various environments, including macOS, Linux, and other Unix-like systems.
#  It ensures consistent user configurations by copying predefined dotfiles
#  to appropriate locations, managing permissions, and applying necessary settings.
#
#  Author: id774 (More info: https://id774.net)
#  Source Code: https://github.com/id774/scripts
#  License: The GPL version 3, or LGPL version 3 (Dual License).
#  Contact: idnanashi@gmail.com
#
#  Usage:
#      ./install_dotfiles.sh [-s] [-a] [-k]
#
#  Options:
#      -s, --ssh:            Copy ~/.ssh/config and ~/.ssh/known_hosts to the
#                            accounts that receive dotfiles.
#      -a, --ssh-admin-auth: Copy ~/.ssh/authorized_keys to the admin account.
#      -k, --ssh-admin-key:  Copy ~/.ssh/id_rsa and ~/.ssh/id_rsa.pub to the
#                            admin account.
#      -h, --help:           Display help and exit.
#      -v, --version:        Display version information and exit.
#  These SSH options can be used together. If none is given, no SSH files are
#  copied. An unsupported option shows an error and this usage.
#
#  Features:
#  - Deploys dotfiles such as .zshrc, .vimrc, .gitconfig, .emacs, etc.
#  - Ensures required directories exist and have correct permissions.
#  - Configures Emacs settings, including site-lisp and backup directories.
#  - Supports multiple users on Linux/macOS.
#  - Uses POSIX-compliant scripting practices for better compatibility.
#
#  Notes:
#  - Deploys dotfiles and configures user environments.
#  - Automatically detects and sets up configurations for multiple users.
#  - Run with appropriate permissions if modifying system-wide settings.
#  - SSH files missing from ~/.ssh are skipped without stopping the script.
#  - id_rsa and id_rsa.pub are copied only when both exist.
#
#  Warning:
#  - With -a, the admin account allows SSH login with the same keys as the
#    account running the script.
#  - With -k, the admin account has the same private key as the account
#    running the script.
#  - Files are copied to /home/admin and /Users/admin if they exist, without
#    checking that an admin user exists.
#
#  Version History:
#  v3.5 2026-12-18
#       Stop copying SSH files by default. Add options to copy them, including
#       SSH keys for the admin account.
#  v3.4 2026-08-22
#       Use POSIX find for first-level home directory operations.
#  v3.3 2026-07-11
#       Replace the awk {n,} interval expression in usage() with a portable
#       equivalent, since mawk on some systems matches it incorrectly.
#  v3.2 2025-10-01
#       Refine bulk_deploy to apply chmod only on top level home directories using find.
#  v3.1 2025-09-05
#       Add xinputrc to dotfiles deployment
#  v3.0 2025-08-23
#       Add known_hosts deployment using a single shared ssh file copier.
#  v2.9 2025-07-21
#       Add logic to deploy user's ~/.ssh/config to target accounts if it exists.
#  v2.8 2025-07-12
#       Add emergencyadmin and munin users to dotfiles deployment targets.
#       Add ownership correction to deploy_dotfiles_to_mac.
#  v2.7 2025-06-23
#       Unified usage output to display full script header and support common help/version options.
#  v2.6 2025-04-25
#       Exit on failure during dotfile deployment and show success only if all steps succeed.
#  v2.5 2025-04-21
#       Added detailed [INFO] log messages to each step for improved visibility during execution.
#  v2.4 2025-04-13
#       Unify log level formatting using [INFO], [WARN], and [ERROR] tags.
#  v2.3 2025-03-22
#       Unify usage information by extracting help text from header comments.
#  v2.2 2025-03-13
#       Redirected error messages to stderr for better logging and debugging.
#       Optimize home directory ownership handling.
#  v2.1 2025-03-05
#       Added sudo privilege check when --sudo option is specified.
#  v2.0 2025-03-04
#       Improved POSIX compliance by quoting variables and using safer constructs. Ensured robust directory
#       creation and permission handling. Streamlined deployment logic for better maintainability.
#  [Further version history truncated for brevity]
#  v1.0 2010-03-02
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

# Check if the user has sudo privileges (password may be required)
check_sudo() {
    check_commands sudo
    if ! sudo -v 2>/dev/null; then
        echo "[ERROR] This script requires sudo privileges. Please run as a user with sudo access." >&2
        exit 1
    fi
}

# Check if SCRIPTS variable is set
check_scripts() {
    if [ -z "$SCRIPTS" ]; then
        echo "[ERROR] SCRIPTS environment variable is not set." >&2
        echo "Please set the SCRIPTS variable to the path of your script collection." >&2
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

# Set up system-specific environment options
setup_environment() {
    case "$(uname -s)" in
        Darwin)
            OPTIONS="-v"
            ;;
        *)
            OPTIONS="-vd"
            ;;
    esac
}

# Create directories if they do not exist
mkdir_if_not_exist() {
    while [ "$#" -gt 0 ]
    do
        sudo test -d "$1" || sudo mkdir -p "$1"
        shift
    done
}

# Deploy user dotfiles such as .zshrc, .vimrc, etc.
deploy_dotfile() {
    for DOT_FILES in zshrc screenrc vimrc gvimrc gitconfig gitignore condarc gemrc Rprofile emacs xinputrc; do
        if test -d "$1"; then
            if ! sudo cp "$OPTIONS" "$SCRIPTS/dot_files/dot_$DOT_FILES" "$1/.$DOT_FILES"; then
                echo "[ERROR] Failed to copy dot_$DOT_FILES to $1." >&2
                exit 1
            fi
        fi
    done

    for DOT_FILES in pryrc; do
        if test -d "$1" && test -f "$1/.$DOT_FILES"; then
            if ! sudo rm -vf "$1/.$DOT_FILES"; then
                echo "[ERROR] Failed to remove $1/.$DOT_FILES." >&2
                exit 1
            fi
        fi
    done

    return 0
}

# Set up Emacs configuration directories and permissions
setup_dotemacs() {
    echo "[INFO] Setting up Emacs configuration under $1/.emacs.d."
    mkdir_if_not_exist \
      "$1/.emacs.d" \
      "$1/.emacs.d/site-lisp" \
      "$1/.emacs.d/anything" \
      "$1/.emacs.d/backups" \
      "$1/.emacs.d/tmp" \
      "$1/.emacs.d/tramp-auto-save" \
      "$1/.emacs.d/auto-save-list"
    sudo chmod 0750 "$1/.emacs.d" "$1/.emacs.d/site-lisp" "$1/.emacs.d/anything" "$1/.emacs.d/backups" "$1/.emacs.d/tmp" "$1/.emacs.d/tramp-auto-save" "$1/.emacs.d/auto-save-list"
    sudo touch "$1/.emacs.d/anything/anything-c-adaptive-history"
    test -d /usr/local/etc/emacs.d/elisp && \
      sudo ln -fs /usr/local/etc/emacs.d/elisp "$1/.emacs.d/elisp"
    test -L /usr/local/etc/emacs.d/elisp/elisp && \
      sudo rm -f /usr/local/etc/emacs.d/elisp/elisp
}

# Create user skeleton directories and set proper permissions
mkdir_skelton() {
    mkdir_if_not_exist \
      "$1/.tmp" "$1/.local" "$1/.config" "$1/tmp" "$1/mnt" "$1/local" "$1/var" "$1/etc" "$1/bin" "$1/arc"
    sudo chmod 0700 "$1/.tmp" "$1/.local" "$1/.config" "$1/tmp" "$1/mnt" "$1/var"
    sudo chmod 0750 "$1/local" "$1/etc" "$1/bin" "$1/arc"
    command -v emacs >/dev/null 2>&1 && setup_dotemacs "$1"
}

# Copy ~/.ssh/<name> to target user if exists
copy_ssh_file_if_exists() {
    dest_home="$1"
    dest_user="$2"
    name="$3"  # e.g., config or known_hosts

    src="$HOME/.ssh/$name"
    dest_ssh="$dest_home/.ssh"
    dest="$dest_ssh/$name"

    [ -f "$src" ] || return 0

    # Skip if source and destination are the same file
    if [ -e "$dest" ] && [ "$src" -ef "$dest" ]; then
        echo "[INFO] Skipping copy: source and destination are identical for $dest_user ($name)"
        return 0
    fi

    echo "[INFO] Copying .ssh/$name to $dest_user ($dest)"
    sudo mkdir -p "$dest_ssh"
    sudo cp "$OPTIONS" "$src" "$dest"
    sudo chmod 0700 "$dest_ssh"
    sudo chmod 0600 "$dest"
    sudo chown -R "$dest_user:$(id -gn "$dest_user")" "$dest_ssh"
}

# Copy ~/.ssh/config and ~/.ssh/known_hosts to the given account if -s is set
deploy_ssh_client_files() {
    [ "$DEPLOY_SSH" -eq 1 ] || return 0
    copy_ssh_file_if_exists "$1" "$2" config
    copy_ssh_file_if_exists "$1" "$2" known_hosts
}

# Copy one file from ~/.ssh to an admin home and report whether it is new
copy_admin_ssh_file() {
    dest_home="$1"
    name="$2"
    mode="$3"

    src="$HOME/.ssh/$name"
    dest_ssh="$dest_home/.ssh"
    dest="$dest_ssh/$name"

    # Skip if source and destination are the same file
    if [ -e "$dest" ] && [ "$src" -ef "$dest" ]; then
        echo "[INFO] Skipping copy: source and destination are identical for admin ($name)"
        return 0
    fi

    if sudo test -e "$dest"; then
        echo "[INFO] Copying .ssh/$name to admin over the existing file ($dest)"
    else
        echo "[INFO] Copying .ssh/$name to admin as a new file ($dest)"
    fi
    sudo mkdir -p "$dest_ssh"
    sudo cp "$OPTIONS" "$src" "$dest"
    sudo chmod 0700 "$dest_ssh"
    sudo chmod "$mode" "$dest"
    sudo chown -R "admin:$(id -gn admin)" "$dest_ssh"
}

# Copy the requested SSH files to each existing admin home directory
deploy_admin_ssh_files() {
    copy_auth="$DEPLOY_ADMIN_AUTH"
    copy_key="$DEPLOY_ADMIN_KEY"

    if [ "$copy_auth" -eq 1 ] && [ ! -f "$HOME/.ssh/authorized_keys" ]; then
        echo "[WARN] Skipping authorized_keys for admin because $HOME/.ssh/authorized_keys does not exist." >&2
        copy_auth=0
    fi
    if [ "$copy_key" -eq 1 ]; then
        if [ ! -f "$HOME/.ssh/id_rsa" ] || [ ! -f "$HOME/.ssh/id_rsa.pub" ]; then
            echo "[WARN] Skipping id_rsa and id_rsa.pub for admin because one of them is missing from $HOME/.ssh." >&2
            copy_key=0
        fi
    fi

    for admin_home in /home/admin /Users/admin; do
        [ -d "$admin_home" ] || continue
        if [ "$copy_auth" -eq 1 ]; then
            copy_admin_ssh_file "$admin_home" authorized_keys 0600
        fi
        if [ "$copy_key" -eq 1 ]; then
            copy_admin_ssh_file "$admin_home" id_rsa 0600
            copy_admin_ssh_file "$admin_home" id_rsa.pub 0644
        fi
    done
}

# Deploy dotfiles and create necessary directories for a given user
deploy_dotfiles() {
    echo "[INFO] Copying dotfiles to $1."
    if ! deploy_dotfile "$1"; then
        echo "[ERROR] Failed to deploy dotfiles to $1." >&2
        exit 1
    fi

    mkdir_skelton "$1"
}

# Deploy dotfiles to a specific user and adjust ownership
deploy_dotfiles_to_others() {
    if [ -d "$1" ]; then
        deploy_dotfiles "$1"
        deploy_ssh_client_files "$1" "$2"
        # Recursively set ownership of the entire service or system account home.
        # Descendants are included intentionally, unlike ordinary user homes.
        sudo chown -R "$2:$(id -gn "$2")" "$1"
    fi
}

# Deploy dotfiles to macOS users
deploy_dotfiles_to_mac() {
    while [ "$#" -gt 0 ]
    do
        user="$1"
        user_home="/Users/$user"

        if [ -d "$user_home" ] && id "$user" >/dev/null 2>&1; then
            echo "[INFO] Deploying dotfiles to macOS user: $user"
            deploy_dotfiles "$user_home"
            deploy_ssh_client_files "$user_home" "$user"
            sudo chown "$user:$(id -gn "$user")" "$user_home"
            sudo find "$user_home" ! -path "$user_home" -prune -exec chown "$user:$(id -gn "$user")" {} +
        fi
        shift
    done
}

# Deploy dotfiles to Linux users
deploy_dotfiles_to_linux() {
    while [ "$#" -gt 0 ]
    do
        if [ -d "/home/$1" ]; then
            echo "[INFO] Deploying dotfiles to Linux user: $1"
            deploy_dotfiles "/home/$1"
            deploy_ssh_client_files "/home/$1" "$1"
            sudo chown "$1:$(id -gn "$1")" "/home/$1"
            sudo find "/home/$1" ! -path "/home/$1" -prune -exec chown "$1:$(id -gn "$1")" {} +
        fi
        shift
    done
}

# Deploy dotfiles to multiple users across different OS environments
bulk_deploy() {
    test -d "/home" && test -d "/home/$USER" && find /home ! -path /home -prune -type d -exec sudo chmod 0750 {} +
    test -d /home/opt && sudo chmod 0755 /home/opt

    # Harden local SSH source permissions for the requested files
    if [ "$DEPLOY_SSH" -eq 1 ] || [ "$DEPLOY_ADMIN_AUTH" -eq 1 ] || [ "$DEPLOY_ADMIN_KEY" -eq 1 ]; then
        chmod 0700 "$HOME/.ssh"
    fi
    if [ "$DEPLOY_SSH" -eq 1 ]; then
        [ -f "$HOME/.ssh/config" ] && chmod 0600 "$HOME/.ssh/config"
        [ -f "$HOME/.ssh/known_hosts" ] && chmod 0600 "$HOME/.ssh/known_hosts"
    fi
    if [ "$DEPLOY_ADMIN_AUTH" -eq 1 ]; then
        [ -f "$HOME/.ssh/authorized_keys" ] && chmod 0600 "$HOME/.ssh/authorized_keys"
    fi
    if [ "$DEPLOY_ADMIN_KEY" -eq 1 ]; then
        [ -f "$HOME/.ssh/id_rsa" ] && chmod 0600 "$HOME/.ssh/id_rsa"
        [ -f "$HOME/.ssh/id_rsa.pub" ] && chmod 0644 "$HOME/.ssh/id_rsa.pub"
    fi

    deploy_dotfiles_to_linux \
      debian \
      ubuntu \
      redhat \
      centos \
      sl \
      admin \
      sysadmin \
      sysop \
      git \
      ec2-user \
      automatic \
      fluent \
      mongo \
      plagger \
      twitter \
      tiarra \
      testuser

    deploy_dotfiles_to_mac \
      adm \
      emergencyadmin \
      mac \
      apple \
      demo \
      work \
      testuser
    deploy_dotfiles_to_others /var/root root
    deploy_dotfiles_to_others /root root
    deploy_dotfiles_to_others /var/lib/munin munin
    deploy_dotfiles_to_others /var/lib/postgresql postgres
    deploy_dotfiles_to_others /var/lib/pgsql postgres
    deploy_dotfiles_to_others /usr/lib/oracle/xe oracle
    deploy_dotfiles_to_others /export/home/solaris solaris
    deploy_dotfiles_to_others /var/lib/jenkins jenkins

    deploy_admin_ssh_files
}

# Skip all SSH files with a warning when ~/.ssh does not exist
check_ssh_source_dir() {
    if [ "$DEPLOY_SSH" -eq 0 ] && [ "$DEPLOY_ADMIN_AUTH" -eq 0 ] && [ "$DEPLOY_ADMIN_KEY" -eq 0 ]; then
        return 0
    fi
    if [ ! -d "$HOME/.ssh" ]; then
        echo "[WARN] Skipping all SSH files because $HOME/.ssh does not exist." >&2
        DEPLOY_SSH=0
        DEPLOY_ADMIN_AUTH=0
        DEPLOY_ADMIN_KEY=0
    fi
}

# Main entry point of the script
main() {
    DEPLOY_SSH=0
    DEPLOY_ADMIN_AUTH=0
    DEPLOY_ADMIN_KEY=0
    while [ $# -gt 0 ]; do
        case "$1" in
            -h|--help|-v|--version)
                usage
                ;;
            -s|--ssh)
                DEPLOY_SSH=1
                ;;
            -a|--ssh-admin-auth)
                DEPLOY_ADMIN_AUTH=1
                ;;
            -k|--ssh-admin-key)
                DEPLOY_ADMIN_KEY=1
                ;;
            *)
                echo "[ERROR] Unknown option: $1" >&2
                usage
                ;;
        esac
        shift
    done

    # Check if required commands are available and executable
    check_commands cp mkdir chmod chown id rm ln find zsh uname touch
    check_scripts
    setup_environment
    check_sudo
    check_ssh_source_dir

    echo "[INFO] Starting dotfiles deployment process."
    bulk_deploy

    rm -f "$HOME/.zshrc.zwc"
    cd || exit 1
    zsh -c 'zcompile "$HOME/.zshrc"'

    test -f "$HOME/etc/config.local/dot_gitconfig" && \
      cp "$OPTIONS" "$HOME/etc/config.local/dot_gitconfig" "$HOME/.gitconfig"

    test -f "$HOME/.viminfo" && sudo chown "$USER" "$HOME/.viminfo"

    echo "[INFO] dot_files configuration installed successfully."
    return 0
}

# Execute main function
main "$@"
