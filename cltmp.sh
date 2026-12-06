#!/bin/sh

########################################################################
# cltmp.sh: Cleanup Temporary and Cached Files
#
#  Description:
#  This script is designed to clean up temporary and cached files on Unix-like systems.
#  It includes specific operations for both macOS (Darwin) and Linux platforms, such as
#  removing old files from designated directories and clearing system caches.
#
#  Policy:
#  This script intentionally removes all entries under $HOME/.cache.
#  Per common Unix conventions (e.g., XDG Base Directory), $HOME/.cache is treated as
#  disposable and must not contain persistent user data. Applications that place
#  "practically persistent" data in $HOME/.cache are considered nonconforming. This
#  script does not preserve such data. Running this script may increase startup time
#  or trigger re-downloads/rebuilds as caches are regenerated.
#
#  Cleanup Retention Policy:
#  Retention periods are normalized to four human-readable tiers: 0, 1, 7, and 30 days.
#  The tiers are based on how disposable each target is, not on the operating system.
#
#  - 0 days: disposable cache and trash data.
#    Targets: $HOME/.cache, $HOME/.gem, $HOME/.pip, $HOME/.npm,
#    /root/.cache when executed as root, and $HOME/.local/share/Trash.
#
#  - 1 day: short-lived temporary files.
#    Targets: $HOME/tmp.
#
#  - 7 days: ordinary temporary work files, downloads, desktop clutter, and short-term logs.
#    Targets: $HOME/.tmp, $HOME/Downloads, $HOME/Desktop,
#    $HOME/twitter_viewer/log, and $HOME/fastladder/log.
#
#  - 30 days: user-visible files and editor recovery files.
#    Targets: $HOME/Pictures, $HOME/Documents, $HOME/.emacs.d/tmp,
#    $HOME/.emacs.d/backups, $HOME/.emacs.d/auto-save-list,
#    and $HOME/.emacs.d/tramp-auto-save.
#
#  Platform-specific behavior:
#  - macOS uses trash(1) for user-visible directories when available for a non-root user.
#  - Linux purges $HOME/.local/share/Trash when the directory exists.
#
#  Author: id774 (More info: https://id774.net)
#  Source Code: https://github.com/id774/scripts
#  License: The GPL version 3, or LGPL version 3 (Dual License).
#  Contact: idnanashi@gmail.com
#
#  Usage:
#  Run the script without any arguments:
#      ./cltmp.sh
#
#  The script automatically detects the operating system and performs the appropriate
#  cleanup actions. Make sure you have the necessary permissions before running.
#
#  Requirements:
#  - awk(1) for usage() header extraction
#  - find(1), rm(1), uname(1)
#  - macOS optional: trash(1) if available (non-root path)
#  - Linux/macOS POSIX sh
#
#  Version History:
#  20260822 - Use POSIX find for direct Trash entries.
#  20260711 - Replace the awk {n,} interval expression in usage() with a portable
#             equivalent, since mawk on some systems matches it incorrectly.
#  20260508 - Normalize cleanup retention periods to 0, 1, 7, and 30 days.
#  20260505 - Document per-directory cleanup retention periods.
#  20251220 - Purge $HOME/.cache without find traversal races and document cache policy.
#  20251214 - Fix quoted wildcard cleanup and document script requirements.
#  20250823 - Remove dead.letter and .ssh/known_hosts.old.
#  20250806 - Remove $HOME/mbox if exists.
#  20250731 - Add kill-ring-saved.el to Emacs cleanup targets.
#  20250715 - Add abbrev_defs to Emacs cleanup targets.
#  20250623 - Unified usage output to display full script header and support common help/version options.
#  20250413 - Unify log level formatting using [INFO], [WARN], and [ERROR] tags.
#  20250322 - Unify usage information by extracting help text from header comments.
#  20250317 - Encapsulated all logic in functions and introduced main function.
#  20250313 - Redirected error messages to stderr for better logging and debugging.
#  20250304 - Moved .netrwhist cleanup to cltmp.sh.
#  20250303 - Added removal of unnecessary files in the home directory.
#  20250119 - Fix wildcard handling in rm commands to ensure proper file deletion.
#  20241212 - Refined hardcopy cleanup to target numbered files explicitly.
#  20241210 - Enhanced wget-log cleanup to include related files.
#  20241204 - Refactored cleanup logic using clean_dir() function for better maintainability.
#  20230827 - Latest update with specific cleanup operations for macOS and Linux.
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

# Clean a directory with specified conditions
clean_dir() {
    dir=$1
    days=$2
    cmd=${3:-"rm -vf"}
    if [ -d "$dir" ]; then
        find "$dir" -type f -mtime "+$days" -exec $cmd {} \;
    fi
}

# Remove all entries under a cache directory without directory traversal races
purge_dir() {
    dir=$1
    if [ -d "$dir" ]; then
        for p in "$dir"/* "$dir"/.[!.]* "$dir"/..?*; do
            [ -e "$p" ] || continue
            rm -rf "$p"
        done
    fi
}

# Perform cleanup based on OS
perform_cleanup() {
    os=$(uname)

    if [ "$os" = "Darwin" ]; then
        test -L "$HOME/Desktop/場所が変更された項目" && rm -f "$HOME/Desktop/場所が変更された項目"
        for dir in "$HOME/Pictures" "$HOME/Documents" "$HOME/Downloads" "$HOME/Desktop"; do
            test -d "$dir" && touch "$dir/.localized"
        done
        clean_dir "$HOME/tmp" 1 "rm -vf"
    elif [ "$os" = "Linux" ]; then
        if [ "$(id -u)" -eq 0 ]; then
            clean_dir /root/.cache 0 "rm -vrf"
        fi
        rm -vf "$HOME/hardcopy."[0-9]*
        clean_dir "$HOME/tmp" 1 "rm -vf"
    fi

    rm -vf "$HOME/wget-log" "$HOME"/wget-log.[0-9]*

    for dir in "$HOME/.gem" "$HOME/.pip" "$HOME/.npm"; do
        clean_dir "$dir" 0 "rm -vrf"
    done

    for dir in "$HOME/.tmp" "$HOME/twitter_viewer/log" "$HOME/fastladder/log"; do
        clean_dir "$dir" 7 "rm -vf"
    done

    for dir in "$HOME/.emacs.d/tmp" "$HOME/.emacs.d/backups" "$HOME/.emacs.d/auto-save-list" "$HOME/.emacs.d/tramp-auto-save"; do
        clean_dir "$dir" 30 "rm -vf"
    done

    if [ "$os" = "Darwin" ]; then
        if [ "$(id -u)" -eq 0 ] || ! type trash >/dev/null 2>&1; then
            # Use rm for root or if trash is unavailable
            for dir in "$HOME/Pictures" "$HOME/Documents"; do
                clean_dir "$dir" 30 "rm -vf"
            done
            for dir in "$HOME/Downloads" "$HOME/Desktop"; do
                clean_dir "$dir" 7 "rm -vf"
            done
        else
            # Use trash for non-root users
            trash -ev
            for dir in "$HOME/Pictures" "$HOME/Documents"; do
                clean_dir "$dir" 30 trash
            done
            for dir in "$HOME/Downloads" "$HOME/Desktop"; do
                clean_dir "$dir" 7 trash
            done
            echo "Show trash contents..."
            trash -lv
        fi
    else
        for dir in "$HOME/Pictures" "$HOME/Documents"; do
            clean_dir "$dir" 30 "rm -vf"
        done
        for dir in "$HOME/Downloads" "$HOME/Desktop"; do
            clean_dir "$dir" 7 "rm -vf"
        done
    fi

    # Clean up cache directory
    purge_dir "$HOME/.cache"

    # Additional cleanup
    rm -vf "$HOME/mbox"
    rm -vf "$HOME/dead.letter"
    rm -vf "$HOME/.bash_history"
    rm -vf "$HOME/.recentf~"
    rm -vf "$HOME/.xsession-errors"

    if [ -d "$HOME/.local/share/Trash" ]; then
        find "$HOME/.local/share/Trash" \
            ! -path "$HOME/.local/share/Trash" \
            -prune -exec rm -rf {} +
    fi

    rm -vf "$HOME"/.ssh/known_hosts.old
    rm -vf "$HOME"/.vim/.netrwhist
    rm -vf "$HOME"/.emacs.d/*~
    rm -vf "$HOME"/.emacs.d/abbrev_defs
    rm -vf "$HOME"/.emacs.d/kill-ring-saved.el
    rm -vf "$HOME"/*.swp "$HOME"/*.swo "$HOME"/*.bak "$HOME"/*.~ "$HOME"/*.old
    rm -vf "$HOME"/.*.swp "$HOME"/.*.swo "$HOME"/.*.bak "$HOME"/.*.~ "$HOME"/.*.old

    echo "[INFO] Cleanup of temporary and cached files completed."
}

# Main entry point of the script
main() {
    case "$1" in
        -h|--help|-v|--version) usage ;;
    esac

    check_commands find rm uname
    perform_cleanup
    return 0
}

# Execute main function
main "$@"
