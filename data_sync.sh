#!/bin/sh

########################################################################
# data_sync.sh: Synchronize configured directories to another location
#
#  Description:
#  This script synchronizes the directories listed in its configuration
#  file from a source root to the same relative paths under a destination
#  root. Files and directories that exist only in a synchronized
#  destination directory are deleted.
#
#  Without options, the script performs a dry run and changes nothing.
#  The actual synchronization requires an option and a confirmation.
#
#  During the actual synchronization, the ownership and permissions of the
#  configured destination directories are normalized both before and after
#  the synchronization.
#
#  Author: id774 (More info: https://id774.net)
#  Source Code: https://github.com/id774/scripts
#  License: The GPL version 3, or LGPL version 3 (Dual License).
#  Contact: idnanashi@gmail.com
#
#  Usage:
#      ./data_sync.sh
#      ./data_sync.sh -x
#
#  Options:
#      (none)          Show what would be transferred and deleted without
#                      changing anything.
#      -x, --execute   Synchronize the directories after confirmation.
#      -h, --help      Display this help message.
#      -v, --version   Display this help message.
#  Any other argument displays this help message without doing anything.
#
#  Configuration:
#  The first of the following files that exists is used.
#  1. etc/data_sync.conf in the directory of this script
#  2. ../etc/data_sync.conf relative to the directory of this script
#
#  All of the following variables are required.
#  - SOURCE_ROOT: Source root directory.
#  - DEST_ROOT: Destination root directory.
#  - SYNC_DIRS: Directories to synchronize, relative to both roots.
#  - NORMALIZE_DIRS: Directories to normalize, relative to DEST_ROOT.
#  - USAGE_DIRS: Directories whose disk usage is shown, relative to both roots.
#  - DEST_OWNER: Owner applied to the normalized directories.
#  - DEST_GROUP: Group applied to the normalized directories.
#  - DEST_DIR_MODE: Permissions applied to directories.
#  - DEST_FILE_MODE: Permissions applied to files.
#
#  Requirements:
#  - Linux system with GNU du and rsync.
#  - The -x option requires sudo privileges, a terminal, and chmodtree v3.4
#    or later installed as chmodtree in PATH.
#  - The destination filesystem must support Unix ownership and permissions.
#
#  Exit Status:
#  0: The run completed successfully, or usage was displayed.
#  1: A directory check, a synchronization, or a permission normalization
#     failed, or the run was not confirmed.
#  3: The configuration file was not found.
#  4: A configuration value is missing or invalid.
#  126: Required command exists but is not executable.
#  127: Required command is not found.
#
#  Notes:
#  - Normalization covers everything in NORMALIZE_DIRS, including directories
#    that are not listed in SYNC_DIRS.
#  - All directories are checked before anything is changed. The run is
#    refused if any source directory is missing or empty. Only the listed
#    directory itself is checked, not the directories inside it.
#  - Paths must be written as actual paths without symbolic links. Symbolic
#    links inside a source directory are copied as links.
#  - SOURCE_ROOT and DEST_ROOT must not contain each other.
#  - The run stops at the first failure. If a synchronization fails, the
#    final normalization is not performed. Run the script again after
#    correcting the problem.
#  - The dry run does not use sudo. It fails if it cannot read a source
#    directory.
#
#  Version History:
#  v1.0 2027-01-02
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

# Load configuration from external file
load_config() {
    SCRIPT_DIR=$(dirname "$0")
    CONFIG_FILE="$SCRIPT_DIR/etc/data_sync.conf"
    if [ ! -f "$CONFIG_FILE" ]; then
        CONFIG_FILE="$SCRIPT_DIR/../etc/data_sync.conf"
        if [ ! -f "$CONFIG_FILE" ]; then
            echo "[ERROR] Configuration file not found: data_sync.conf" >&2
            exit 3
        fi
    fi
    . "$CONFIG_FILE"
    echo "[INFO] Loaded configuration from $CONFIG_FILE."
}

# Check the configuration values
validate_config() {
    if [ -z "$SOURCE_ROOT" ] || [ -z "$DEST_ROOT" ] || [ -z "$SYNC_DIRS" ] ||
        [ -z "$NORMALIZE_DIRS" ] || [ -z "$USAGE_DIRS" ] || [ -z "$DEST_OWNER" ] || [ -z "$DEST_GROUP" ] ||
        [ -z "$DEST_DIR_MODE" ] || [ -z "$DEST_FILE_MODE" ]; then
        echo "[ERROR] One or more configuration variables are not set. Please check your data_sync.conf." >&2
        exit 4
    fi

    # The shell would expand these characters when it splits the lists.
    if echo "$SYNC_DIRS $NORMALIZE_DIRS $USAGE_DIRS" | grep '[*?[]' >/dev/null; then
        echo "[ERROR] SYNC_DIRS, NORMALIZE_DIRS, and USAGE_DIRS must not contain *, ?, or [." >&2
        exit 4
    fi

    # An overlap would let rsync delete the source itself.
    case "$SOURCE_ROOT/" in
        "$DEST_ROOT"/*)
            echo "[ERROR] SOURCE_ROOT must not be inside DEST_ROOT." >&2
            exit 4
            ;;
    esac
    case "$DEST_ROOT/" in
        "$SOURCE_ROOT"/*)
            echo "[ERROR] DEST_ROOT must not be inside SOURCE_ROOT." >&2
            exit 4
            ;;
    esac

    for mode in "$DEST_DIR_MODE" "$DEST_FILE_MODE"; do
        if ! echo "$mode" | grep -E '^[0-7]{3,5}$' >/dev/null; then
            echo "[ERROR] Permissions must be a 3-digit to 5-digit octal number: $mode" >&2
            exit 4
        fi
    done

    # chmodtree would change permissions before it rejects an unknown name.
    if ! find / -prune -user "$DEST_OWNER" -group "$DEST_GROUP" >/dev/null; then
        echo "[ERROR] DEST_OWNER or DEST_GROUP is not valid: $DEST_OWNER:$DEST_GROUP" >&2
        exit 4
    fi
}

# Check that a directory exists and is written as its actual path
check_directory() {
    if ! $SUDO test -d "$1"; then
        echo "[ERROR] Directory not found: $1" >&2
        return 1
    fi
    if [ "$($SUDO readlink -f "$1")" != "$1" ]; then
        echo "[ERROR] Directory must be written as its actual path: $1" >&2
        return 1
    fi
    return 0
}

# Check all directories before anything is changed
check_directories() {
    for dir in $SYNC_DIRS; do
        check_directory "$SOURCE_ROOT/$dir" || return 1
        check_directory "$(dirname "$DEST_ROOT/$dir")" || return 1

        # An empty source would delete everything in the destination directory.
        if [ -z "$($SUDO ls -A "$SOURCE_ROOT/$dir")" ]; then
            echo "[ERROR] Source directory is empty or cannot be read: $SOURCE_ROOT/$dir" >&2
            return 1
        fi
    done

    for dir in $NORMALIZE_DIRS; do
        check_directory "$DEST_ROOT/$dir" || return 1
        if [ "$DEST_ROOT/$dir" = "$HOME" ]; then
            echo "[ERROR] The home directory must not be normalized: $HOME" >&2
            return 1
        fi
    done

    for dir in $USAGE_DIRS; do
        check_directory "$DEST_ROOT/$dir" || return 1
        check_directory "$SOURCE_ROOT/$dir" || return 1
    done
    return 0
}

# Show the directories to synchronize and normalize
show_plan() {
    for dir in $SYNC_DIRS; do
        echo "[INFO] Synchronize: $SOURCE_ROOT/$dir -> $DEST_ROOT/$dir"
    done
    for dir in $NORMALIZE_DIRS; do
        echo "[INFO] Normalize: $DEST_ROOT/$dir ($DEST_OWNER:$DEST_GROUP, directories $DEST_DIR_MODE, files $DEST_FILE_MODE)"
    done
    echo "[INFO] Files that exist only in the synchronized destination directories will be deleted."
}

# Ask the user to confirm the synchronization from the terminal
confirm_execution() {
    printf '[INFO] Do you want to proceed? [y/N]: '
    if ! read -r response < /dev/tty; then
        echo >&2
        echo '[ERROR] Failed to read the confirmation from the terminal.' >&2
        return 1
    fi

    case "$response" in
        y|Y|yes|Yes|YES) return 0 ;;
        *)
            echo '[ERROR] Aborted by user.' >&2
            return 1
            ;;
    esac
}

# Normalize the ownership and permissions of the destination
normalize_permissions() {
    for dir in $NORMALIZE_DIRS; do
        echo "[INFO] Normalizing ownership and permissions: $DEST_ROOT/$dir"
        if ! chmodtree -s -q -u "$DEST_OWNER" -g "$DEST_GROUP" -d "$DEST_DIR_MODE" -f "$DEST_FILE_MODE" "$DEST_ROOT/$dir"; then
            echo "[ERROR] Failed to normalize ownership and permissions: $DEST_ROOT/$dir" >&2
            return 1
        fi
    done
    return 0
}

# Show the disk usage of the destination and the source
show_usage() {
    for dir in $USAGE_DIRS; do
        for root in "$DEST_ROOT" "$SOURCE_ROOT"; do
            echo "[INFO] du --apparent-size --max-depth=1 $root/$dir | sort -k2"
            du --apparent-size --max-depth=1 "$root/$dir" | sort -k2
        done
    done
}

# Synchronize the directories, or show the changes in a dry run
sync_directories() {
    for dir in $SYNC_DIRS; do
        source="$SOURCE_ROOT/$dir"
        destination="$(dirname "$DEST_ROOT/$dir")/"

        if [ "$DRY_RUN" = true ]; then
            echo "[INFO] rsync -avz --no-o --no-g --no-p --delete --dry-run $source $destination"
            rsync -avz --no-o --no-g --no-p --delete --dry-run "$source" "$destination"
        else
            echo "[INFO] sudo rsync -avz --no-o --no-g --no-p --delete $source $destination"
            sudo rsync -avz --no-o --no-g --no-p --delete "$source" "$destination"
        fi
        rc=$?
        if [ "$rc" -ne 0 ]; then
            echo "[ERROR] rsync failed with status $rc: $source" >&2
            return 1
        fi
    done
    return 0
}

# Main entry point of the script
main() {
    [ "$#" -gt 1 ] && usage

    case "$1" in
        "") DRY_RUN=true ;;
        -x|--execute) DRY_RUN=false ;;
        *) usage ;;
    esac

    check_commands dirname du find grep ls readlink rsync sort
    load_config
    validate_config

    SUDO=""
    if [ "$DRY_RUN" = false ]; then
        check_commands chmodtree
        check_sudo
        SUDO="sudo"
    fi

    check_directories || return 1
    show_plan

    if [ "$DRY_RUN" = true ]; then
        show_usage
        sync_directories || return 1
        echo "[INFO] Dry run completed. Nothing was changed. Use -x to synchronize."
        return 0
    fi

    confirm_execution || return 1
    normalize_permissions || return 1
    show_usage
    sync_directories || return 1
    normalize_permissions || return 1
    show_usage
    echo "[INFO] Synchronization completed successfully."
    return 0
}

# Execute main function
main "$@"
