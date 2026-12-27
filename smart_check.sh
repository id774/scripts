#!/bin/sh

########################################################################
# smart_check.sh: Run SMART self-tests on configured disks
#
#  Description:
#  This script starts a short or long SMART self-test on the disks behind
#  the mount points listed in its configuration file. Before starting a
#  test, it displays the current SMART information of each disk, including
#  the results of earlier self-tests, and reports any problems found.
#
#  Self-tests run inside the disks. This script does not wait for them to
#  finish. Run it again later to examine their results.
#
#  Author: id774 (More info: https://id774.net)
#  Source Code: https://github.com/id774/scripts
#  License: The GPL version 3, or LGPL version 3 (Dual License).
#  Contact: idnanashi@gmail.com
#
#  Usage:
#      ./smart_check.sh --dry-run
#      sudo ./smart_check.sh short
#      sudo ./smart_check.sh long
#
#  Options:
#      short           Start a short self-test on each disk.
#      long            Start a long self-test on each disk.
#      --dry-run       Show the disk behind each configured mount point
#                      without accessing SMART data.
#      -h, --help      Display this help message.
#      -v, --version   Display this help message.
#
#  Configuration:
#  The first of the following files that exists is used.
#  1. etc/smart_check.conf in the directory of this script
#  2. ../etc/smart_check.conf relative to the directory of this script
#  3. /etc/cron.config/smart_check.conf
#
#  MOUNTPOINTS lists the mount points of the disks to check (required).
#
#  Requirements:
#  - Linux system.
#  - The get-device command must be installed and available in PATH.
#  - The short and long tests require smartmontools and root privileges.
#    Tests on NVMe disks require smartmontools 7.4 or later.
#
#  Exit Status:
#  0: All configured disks were processed without problems, or usage was
#     displayed. Skipped disks do not count as problems.
#  1: A problem was found on at least one disk, or the run could not start.
#  3: The configuration file was not found.
#  4: MOUNTPOINTS is not set in the configuration file.
#  126: Required command exists but is not executable.
#  127: Required command is not found.
#
#  Notes:
#  - A mount point where nothing is mounted is skipped. Because a mistyped
#    mount point is skipped as well, use --dry-run after editing the
#    configuration file.
#  - A disk that is already running a self-test is skipped, and the running
#    test is not interrupted.
#  - A disk that reports its own imminent failure is not tested, to avoid
#    placing further load on it.
#  - Only one disk is examined for a file system that spans several disks.
#    RAID, LVM, and Btrfs volumes on several disks are not supported.
#  - Btrfs subvolumes are not supported and are reported as a problem.
#  - The device type is detected by smartctl. A disk in a USB enclosure that
#    smartctl does not recognize is reported as a problem.
#  - A test interrupted by a power loss or a device reset might be displayed
#    without being reported as a problem.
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

# Check if the script is running as root
check_root() {
    check_commands id
    if [ "$(id -u)" -ne 0 ]; then
        echo "[ERROR] The short and long tests require root privileges. Please run this script with sudo." >&2
        exit 1
    fi
}

# Load configuration from external file
load_config() {
    CONFIG_FILE=""
    for candidate in \
        "$SCRIPT_DIR/etc/smart_check.conf" \
        "$SCRIPT_DIR/../etc/smart_check.conf" \
        "/etc/cron.config/smart_check.conf"
    do
        if [ -f "$candidate" ]; then
            CONFIG_FILE="$candidate"
            break
        fi
    done

    if [ -z "$CONFIG_FILE" ]; then
        echo "[ERROR] Configuration file not found: smart_check.conf" >&2
        exit 3
    fi

    MOUNTPOINTS=""
    . "$CONFIG_FILE"

    # Reject a value that holds only whitespace as well as an empty one.
    case "$MOUNTPOINTS" in
        *[![:space:]]*) ;;
        *)
            echo "[ERROR] MOUNTPOINTS is not set in $CONFIG_FILE." >&2
            exit 4
            ;;
    esac

    echo "[INFO] Loaded configuration from $CONFIG_FILE."
}

# Report a problem and record it in the overall status
report_problem() {
    echo "[ERROR] $*" >&2
    OVERALL_STATUS=1
}

# Display SMART information and decide whether a test may be started
examine_disk() {
    echo "[INFO] Executing: smartctl -a $DEVICE"
    SMART_OUTPUT=$(smartctl -a "$DEVICE" 2>&1)
    RC=$?
    printf '%s\n' "$SMART_OUTPUT"

    # smartctl does not report failed NVMe self-tests in its exit status.
    case "$SMART_OUTPUT" in
        *"Fatal or unknown test error"*|*"Completed: failed segments"*|*"Completed: unknown failed segment"*)
            RC=$((RC | 128))
            ;;
    esac

    # The exit status of smartctl is a bit mask described in smartctl(8).
    if [ $((RC & 3)) -ne 0 ]; then
        report_problem "SMART information could not be read from $DEVICE."
        return 1
    fi

    if [ $((RC & 4)) -ne 0 ]; then
        report_problem "Some SMART information could not be read from $DEVICE."
    fi

    if [ $((RC & 16)) -ne 0 ]; then
        report_problem "A pre-failure attribute of $DEVICE has reached its threshold."
    fi

    if [ $((RC & 128)) -ne 0 ]; then
        report_problem "The self-test log of $DEVICE contains errors."
    fi

    if [ $((RC & 8)) -ne 0 ]; then
        report_problem "$DEVICE reports that it is failing. No self-test will be started."
        return 1
    fi

    return 0
}

# Start a self-test without waiting for it to finish
start_test() {
    echo "[INFO] Executing: smartctl -t $TEST_TYPE $DEVICE"
    TEST_OUTPUT=$(smartctl -t "$TEST_TYPE" "$DEVICE" 2>&1)
    printf '%s\n' "$TEST_OUTPUT"

    # Examine the message because smartctl can return 0 without starting a test.
    case "$TEST_OUTPUT" in
        *"Can't start self-test without aborting current test"*)
            echo "[INFO] Another self-test is running on $DEVICE. Skipping."
            ;;
        *"has begun"*) ;;
        *)
            report_problem "The $TEST_TYPE self-test could not be started on $DEVICE."
            ;;
    esac
}

# Process the disk behind one mount point
process_mountpoint() {
    MOUNTPOINT=$1

    if ! findmnt -n -M "$MOUNTPOINT" >/dev/null 2>&1; then
        echo "[INFO] Nothing is mounted at $MOUNTPOINT. Skipping."
        return 0
    fi

    if ! DEVICE=$(get-device "$MOUNTPOINT"); then
        report_problem "The disk behind $MOUNTPOINT could not be determined."
        return 0
    fi

    case " $CHECKED_DEVICES " in
        *" $DEVICE "*)
            echo "[INFO] $MOUNTPOINT is on $DEVICE, which has already been processed. Skipping."
            return 0
            ;;
    esac
    CHECKED_DEVICES="$CHECKED_DEVICES $DEVICE"

    echo "[INFO] $MOUNTPOINT is on $DEVICE."

    if [ "$DRY_RUN" = true ]; then
        return 0
    fi

    if examine_disk; then
        start_test
    fi
}

# Process every configured mount point
process_mountpoints() {
    # MOUNTPOINTS is split on whitespace deliberately.
    for mountpoint in $MOUNTPOINTS; do
        process_mountpoint "$mountpoint"
    done
}

# Main entry point of the script
main() {
    DRY_RUN=false

    case "$1" in
        short|long) TEST_TYPE=$1 ;;
        --dry-run) DRY_RUN=true ;;
        *) usage ;;
    esac

    SCRIPT_DIR=$(dirname "$0")
    CHECKED_DEVICES=""
    OVERALL_STATUS=0

    check_system
    check_commands findmnt get-device
    if [ "$DRY_RUN" = false ]; then
        check_root
        check_commands smartctl
    fi
    load_config
    process_mountpoints

    return "$OVERALL_STATUS"
}

# Execute main function
main "$@"
