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
#  The first component of each configured path is its data area, such as
#  base in base/user1. During the actual synchronization, the ownership and
#  permissions of each destination data area are normalized both before and
#  after its directories are synchronized.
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
#  - SOURCE_ROOT: Directory that contains the source data areas.
#  - DEST_ROOT: Directory that contains the destination data areas.
#  - SYNC_DIRS: Paths to synchronize, relative to both roots.
#  - DEST_OWNER: Owner of the destination data areas.
#  - DEST_GROUP: Group of the destination data areas.
#  - DEST_DIR_MODE: Permissions of directories in the destination data areas.
#  - DEST_FILE_MODE: Permissions of files in the destination data areas.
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
#  - Normalization covers the whole destination data area, including
#    directories that are not listed in SYNC_DIRS.
#  - All directories are checked before anything is changed. The run is
#    refused if any source directory is missing or empty. Only the listed
#    directory itself is checked, not the directories inside it.
#  - A listed source directory must not be a symbolic link. Symbolic links
#    inside a source directory are copied as links.
#  - The path from the destination root to the parent of a synchronized
#    directory must not contain symbolic links.
#  - A source directory and its destination data area must not contain each
#    other.
#  - The run stops at the first failure. If a synchronization fails, the
#    final normalization of that data area is not performed. Run the script
#    again after correcting the problem.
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

    # Do not accept values inherited from the environment.
    SOURCE_ROOT=""
    DEST_ROOT=""
    SYNC_DIRS=""
    DEST_OWNER=""
    DEST_GROUP=""
    DEST_DIR_MODE=""
    DEST_FILE_MODE=""
    . "$CONFIG_FILE"
    echo "[INFO] Loaded configuration from $CONFIG_FILE."
}

# Report an invalid configuration and terminate
refuse_config() {
    echo "[ERROR] $*" >&2
    exit 4
}

# Check that a required variable is set to more than whitespace
require_value() {
    case "$2" in
        *[![:space:]]*) ;;
        *) refuse_config "$1 is not set." ;;
    esac
}

# Check that a root is an absolute path other than the root directory
validate_root() {
    case "$2" in
        /*) ;;
        *) refuse_config "$1 must be an absolute path: $2" ;;
    esac

    # This also rejects "/" itself and a path that ends with a slash.
    case "$2/" in
        *//*|*/./*|*/../*) refuse_config "$1 is not a valid path: $2" ;;
    esac
}

# Check that permissions are a 3-digit or 4-digit octal number
validate_mode() {
    case "$2" in
        [0-7][0-7][0-7]|[0-7][0-7][0-7][0-7]) ;;
        *) refuse_config "$1 must be a 3-digit or 4-digit octal number: $2" ;;
    esac
}

# Check that every path names a directory below a data area
validate_sync_dirs() {
    for sync_dir in $SYNC_DIRS; do
        case "/$sync_dir/" in
            *//*|*/./*|*/../*) refuse_config "SYNC_DIRS contains an invalid path: $sync_dir" ;;
        esac
        case "$sync_dir" in
            */*) ;;
            *) refuse_config "SYNC_DIRS must name a directory below a data area: $sync_dir" ;;
        esac
    done
}

# Check that the owner and group are known before chmodtree changes anything
validate_accounts() {
    # chmodtree selects entries with find, so find decides what is accepted.
    if ! find / -prune -user "$DEST_OWNER" -group "$DEST_GROUP" >/dev/null; then
        refuse_config "DEST_OWNER or DEST_GROUP is not valid: $DEST_OWNER:$DEST_GROUP"
    fi
}

# Check all configuration values
validate_config() {
    # chmodtree silently skips a normalization whose value is empty, so an
    # empty owner, group, or mode must not reach it.
    require_value SOURCE_ROOT "$SOURCE_ROOT"
    require_value DEST_ROOT "$DEST_ROOT"
    require_value SYNC_DIRS "$SYNC_DIRS"
    require_value DEST_OWNER "$DEST_OWNER"
    require_value DEST_GROUP "$DEST_GROUP"
    require_value DEST_DIR_MODE "$DEST_DIR_MODE"
    require_value DEST_FILE_MODE "$DEST_FILE_MODE"

    validate_root SOURCE_ROOT "$SOURCE_ROOT"
    validate_root DEST_ROOT "$DEST_ROOT"
    validate_sync_dirs
    validate_accounts
    validate_mode DEST_DIR_MODE "$DEST_DIR_MODE"
    validate_mode DEST_FILE_MODE "$DEST_FILE_MODE"
}

# Run a command with sudo only during the actual synchronization
run_command() {
    if [ "$EXECUTE" = true ]; then
        sudo "$@"
    else
        "$@"
    fi
}

# Check where the source and destination of one path are actually located
check_resolved_paths() {
    if ! source_path=$(run_command readlink -f "$SOURCE_ROOT/$1") ||
        ! dest_root_path=$(run_command readlink -f "$DEST_ROOT") ||
        ! dest_parent_path=$(run_command readlink -f "$DEST_ROOT/${1%/*}"); then
        echo "[ERROR] Failed to resolve the source or destination: $1" >&2
        return 1
    fi

    # rsync would follow such a link and delete files in the linked directory,
    # while chmodtree would not follow it.
    if [ "$dest_parent_path" != "$dest_root_path/${1%/*}" ]; then
        echo "[ERROR] Destination path contains a symbolic link: $DEST_ROOT/${1%/*}" >&2
        return 1
    fi

    # An overlap would let the run modify or delete the source itself.
    dest_area_path="$dest_root_path/${1%%/*}"
    case "$source_path/" in
        "$dest_area_path"/*) overlap=true ;;
        *) overlap=false ;;
    esac
    case "$dest_area_path/" in
        "$source_path"/*) overlap=true ;;
    esac
    if [ "$overlap" = true ]; then
        echo "[ERROR] Source directory and destination data area overlap: $source_path, $dest_area_path" >&2
        return 1
    fi

    return 0
}

# Check the source and destination of one path
check_directories() {
    source_dir="$SOURCE_ROOT/$1"
    dest_area="$DEST_ROOT/${1%%/*}"
    dest_parent="$DEST_ROOT/${1%/*}"

    # rsync would replace the destination directory with the link itself.
    if run_command test -L "$source_dir"; then
        echo "[ERROR] Source directory is a symbolic link: $source_dir" >&2
        return 1
    fi

    if ! run_command test -d "$source_dir"; then
        echo "[ERROR] Source directory not found: $source_dir" >&2
        return 1
    fi

    if ! source_entries=$(run_command ls -A "$source_dir"); then
        echo "[ERROR] Source directory cannot be read: $source_dir" >&2
        return 1
    fi

    # An empty source would delete everything in the destination directory.
    if [ -z "$source_entries" ]; then
        echo "[ERROR] Source directory is empty: $source_dir" >&2
        return 1
    fi

    if [ "$dest_area" = "$HOME" ]; then
        echo "[ERROR] Destination data area must not be the home directory: $dest_area" >&2
        return 1
    fi

    if ! run_command test -d "$dest_parent"; then
        echo "[ERROR] Destination directory not found: $dest_parent" >&2
        return 1
    fi

    check_resolved_paths "$1"
}

# Check every path and collect the data areas in the configured order
prepare_areas() {
    AREAS=""
    for sync_dir in $SYNC_DIRS; do
        check_directories "$sync_dir" || return 1

        area=${sync_dir%%/*}
        case " $AREAS " in
            *" $area "*) ;;
            *) AREAS="$AREAS $area" ;;
        esac
    done
    return 0
}

# Show what the actual synchronization is about to change
show_plan() {
    echo "[INFO] Source root: $SOURCE_ROOT"
    echo "[INFO] Destination root: $DEST_ROOT"
    for sync_dir in $SYNC_DIRS; do
        echo "[INFO] Directory to synchronize: $sync_dir"
    done
    for area in $AREAS; do
        echo "[INFO] Data area to normalize: $DEST_ROOT/$area ($DEST_OWNER:$DEST_GROUP, directories $DEST_DIR_MODE, files $DEST_FILE_MODE)"
    done
    echo "[WARN] Files that exist only in the synchronized destination directories will be deleted."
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

# Normalize the ownership and permissions of a destination data area
normalize_area() {
    # GNU chmod clears the setuid and setgid bits of a directory only when the
    # octal mode has at least five digits.
    dir_mode=$(printf '%05o' "0$DEST_DIR_MODE")

    set -- chmodtree -s -q -u "$DEST_OWNER" -g "$DEST_GROUP" \
        -d "$dir_mode" -f "$DEST_FILE_MODE" "$DEST_ROOT/$1"

    if [ "$EXECUTE" = false ]; then
        echo "[INFO] DRY RUN: $*"
        return 0
    fi

    echo "[INFO] Executing: $*"
    if ! "$@"; then
        echo "[ERROR] Failed to normalize ownership and permissions." >&2
        return 1
    fi
    return 0
}

# Set USAGE_DEPTH to the depth of the deepest path listed in a data area
set_usage_depth() {
    USAGE_DEPTH=1
    for sync_dir in $SYNC_DIRS; do
        case "$sync_dir" in
            "$1"/*) ;;
            *) continue ;;
        esac

        depth=1
        rest=${sync_dir#*/}
        while [ "$rest" != "${rest#*/}" ]; do
            rest=${rest#*/}
            depth=$((depth + 1))
        done

        if [ "$depth" -gt "$USAGE_DEPTH" ]; then
            USAGE_DEPTH=$depth
        fi
    done
}

# Show the disk usage of a data area in the destination and the source
show_usage() {
    set_usage_depth "$1"
    for usage_path in "$DEST_ROOT/$1" "$SOURCE_ROOT/$1"; do
        echo "[INFO] Executing: du --apparent-size --max-depth=$USAGE_DEPTH $usage_path | sort -k2"
        du --apparent-size --max-depth="$USAGE_DEPTH" "$usage_path" | sort -k2
    done
}

# Synchronize one directory, or report the changes in a dry run
sync_directory() {
    source_dir="$SOURCE_ROOT/$1"
    dest_parent="$DEST_ROOT/${1%/*}/"

    set -- rsync -avz --no-o --no-g --no-p --delete
    if [ "$EXECUTE" = true ]; then
        set -- sudo "$@"
    else
        set -- "$@" --dry-run
    fi
    set -- "$@" "$source_dir" "$dest_parent"

    echo "[INFO] Executing: $*"
    "$@"
    rc=$?
    if [ "$rc" -ne 0 ]; then
        echo "[ERROR] rsync failed with status $rc: $source_dir" >&2
        return 1
    fi
    return 0
}

# Process one data area
process_area() {
    normalize_area "$1" || return 1
    show_usage "$1"

    for sync_dir in $SYNC_DIRS; do
        case "$sync_dir" in
            "$1"/*) sync_directory "$sync_dir" || return 1 ;;
        esac
    done

    normalize_area "$1" || return 1

    # A dry run changes nothing, so the usage shown above is still current.
    if [ "$EXECUTE" = true ]; then
        show_usage "$1"
    fi
    return 0
}

# Main entry point of the script
main() {
    if [ "$#" -gt 1 ]; then
        usage
    fi

    EXECUTE=false
    case "$1" in
        "") ;;
        -x|--execute) EXECUTE=true ;;
        *) usage ;;
    esac

    check_commands dirname du find ls readlink rsync sort
    if [ "$EXECUTE" = true ]; then
        check_commands chmodtree
    fi

    load_config

    # SYNC_DIRS is split on whitespace deliberately. Disable pathname
    # expansion so that a pattern in it cannot select other directories.
    set -f
    validate_config

    if [ "$EXECUTE" = true ]; then
        check_sudo
    fi

    prepare_areas || return 1

    if [ "$EXECUTE" = true ]; then
        show_plan
        confirm_execution || return 1
    fi

    for area in $AREAS; do
        process_area "$area" || return 1
    done

    if [ "$EXECUTE" = true ]; then
        echo "[INFO] Synchronization completed successfully."
    else
        echo "[INFO] Dry run completed. Nothing was changed. Use -x to synchronize."
    fi
    return 0
}

# Execute main function
main "$@"
