#!/bin/sh

########################################################################
# vmware-rebuild-and-sign.sh: Rebuild & sign VMware kernel modules
#
#  Description:
#  This script rebuilds VMware Workstation modules (vmmon/vmnet) for the
#  currently running kernel and signs them with a locally enrolled MOK key
#  when they are unsigned. It is idempotent: already-signed modules are
#  skipped. After signing, it runs depmod and attempts to modprobe both
#  modules. It is designed for Secure Boot environments on Debian-family systems.
#
#  Author: id774 (More info: https://id774.net)
#  Source Code: https://github.com/id774/scripts
#  License: The GPL version 3, or LGPL version 3 (Dual License).
#  Contact: idnanashi@gmail.com
#
#  Usage:
#      ./vmware-rebuild-and-sign.sh
#  Run as a regular user with sudo privileges. The script will invoke sudo
#  where necessary.
#
#  Notes:
#  - No backups are created. Operations are safe and idempotent.
#  - If vmware-modconfig fails, the script continues to signing checks so
#    you can re-run after fixing toolchain issues.
#  - Requires an enrolled MOK (Machine Owner Key) in UEFI for Secure Boot.
#
#  Requirements:
#  - Linux operating system (Debian/Ubuntu family recommended)
#  - sudo privileges for building/signing kernel modules
#  - Commands: vmware-modconfig, modinfo, modprobe, depmod, lsmod, grep
#
#  Operational Procedure (after kernel update):
#  1. Update kernel with apt and reboot into the new kernel.
#  2. Run this script:
#         sudo vmware-rebuild-and-sign.sh
#     - vmware-modconfig rebuilds vmmon/vmnet for the running kernel.
#     - Unsigned modules are signed with the enrolled MOK key.
#     - depmod is updated and modprobe is attempted.
#     - Signature and load state are automatically verified.
#  3. Start VMware (vmplayer or vmware). If it launches without errors,
#     the process is complete.
#
#  Required files:
#  - /etc/vmware/module-signing/MOK.key
#  - /etc/vmware/module-signing/MOK.crt
#
#  If missing, generate them as follows:
#      sudo mkdir -p /etc/vmware/module-signing
#      cd /etc/vmware/module-signing
#      openssl req -new -x509 -newkey rsa:2048 -keyout MOK.key -out MOK.crt -nodes -days 3650 -subj "/CN=VMware Module Signing/"
#      sudo mokutil --import MOK.crt
#      sudo chmod 0600 /etc/vmware/module-signing/MOK.key
#      sudo chmod 0644 /etc/vmware/module-signing/MOK.crt
#      sudo chown -R root:root /etc/vmware/module-signing/
#
#  Then reboot and complete enrollment in MOK Manager at boot.
#
#  Location of signed modules:
#      /lib/modules/$(uname -r)/misc/vmmon.ko
#      /lib/modules/$(uname -r)/misc/vmnet.ko
#
#  Verification commands (executed by script as well):
#      modinfo -F signer /lib/modules/$(uname -r)/misc/vmmon.ko
#      modinfo -F signer /lib/modules/$(uname -r)/misc/vmnet.ko
#      lsmod | grep -E '^(vmmon|vmnet)'
#
#  Exit Status:
#  0: Required signing and depmod operations completed successfully.
#  1: Validation, confirmation, signing, privilege, or depmod operation failed.
#  126: A required command exists but is not executable.
#  127: A required command is not installed.
#
#  Version History:
#  v1.2 2026-09-20
#       Validate uname before kernel-path setup and return failure when depmod
#       fails while preserving documented best-effort rebuild and load checks.
#  v1.1 2026-07-11
#       Replace the awk {n,} interval expression in usage() with a portable
#       equivalent, since mawk on some systems matches it incorrectly.
#  v1.0 2025-09-07
#       Initial release.
#
########################################################################

KEY="/etc/vmware/module-signing/MOK.key"
CRT="/etc/vmware/module-signing/MOK.crt"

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

# Set up kernel-dependent paths after the system check has passed
setup_environment() {
    KVER="$(uname -r)"
    MODDIR="/lib/modules/$KVER/misc"
    SIGN_FILE_PRIMARY="/usr/src/linux-headers-$KVER/scripts/sign-file"
}

# Check if the user has sudo privileges (password may be required)
check_sudo() {
    check_commands sudo
    if ! sudo -v 2>/dev/null; then
        echo "[ERROR] This script requires sudo privileges. Please run as a user with sudo access." >&2
        exit 1
    fi
}

# Resolve sign-file path for this kernel
find_sign_file() {
    if sudo test -x "$SIGN_FILE_PRIMARY"; then
        echo "$SIGN_FILE_PRIMARY"
        return 0
    fi
    # Fallback to linux-kbuild-* provided path
    for d in /usr/lib/linux-kbuild-*; do
        if sudo test -x "$d/scripts/sign-file"; then
            echo "$d/scripts/sign-file"
            return 0
        fi
    done
    echo ""
    return 1
}

# Predicate: module file exists
has_module() {
    sudo test -f "$1"
}

# Predicate: module is already signed (modinfo signer is non-empty)
is_signed() {
    signer="$(modinfo -F signer "$1" 2>/dev/null || true)"
    [ -n "$signer" ]
}

# Rebuild VMware modules for the running kernel (non-fatal on failure)
rebuild_modules() {
    echo "[INFO] Rebuilding VMware modules for kernel $KVER (vmware-modconfig)"
    if ! sudo vmware-modconfig --console --install-all; then
        echo "[WARN] The vmware-modconfig command failed. The script will continue with the signing checks." >&2
    fi
}

# Sign a single module if it is currently unsigned
sign_module_if_needed() {
    modpath="$1"
    if ! has_module "$modpath"; then
        echo "[WARN] The module $modpath was not found and will be skipped."
        return 0
    fi
    if is_signed "$modpath"; then
        signer="$(modinfo -F signer "$modpath" 2>/dev/null || true)"
        echo "[INFO] Already signed: $modpath (signer: ${signer:-unknown})"
        return 0
    fi
    SF="$(find_sign_file)"
    if [ -z "$SF" ]; then
        echo "[ERROR] sign-file script not found for kernel $KVER." >&2
        return 1
    fi
    if ! sudo test -r "$KEY"; then
        echo "[ERROR] Missing private key: $KEY" >&2
        return 1
    fi
    if ! sudo test -r "$CRT"; then
        echo "[ERROR] Missing certificate: $CRT" >&2
        return 1
    fi
    echo "[INFO] Signing $modpath"
    if ! sudo "$SF" sha256 "$KEY" "$CRT" "$modpath"; then
        echo "[ERROR] Signing failed for $modpath" >&2
        return 1
    fi
    return 0
}

# Try loading modules without treating failure as fatal, including during
# Secure Boot verification.
try_load_modules() {
    if ! lsmod | grep -q '^vmmon'; then
        sudo modprobe vmmon 2>/dev/null || echo "[WARN] modprobe vmmon failed."
    fi
    if ! lsmod | grep -q '^vmnet'; then
        sudo modprobe vmnet 2>/dev/null || echo "[WARN] modprobe vmnet failed."
    fi
}

# Ask for confirmation before execution
confirm_execution() {
    echo "[INFO] This script will rebuild and sign VMware kernel modules."
    echo "[INFO] It modifies kernel modules (vmmon/vmnet) and affects Secure Boot configuration."
    echo "[INFO] Confirmation is required to prevent accidental or unintended execution."
    printf "[INFO] Do you want to proceed? [y/N]: "
    read -r response < /dev/tty

    case "$response" in
        y|Y|yes|YES) return 0 ;;
        *) echo "[ERROR] Aborted by user."; exit 1 ;;
    esac
}

# Main entry point of the script
main() {
    case "$1" in
        -h|--help|-v|--version) usage ;;
    esac

    check_system
    setup_environment
    check_commands vmware-modconfig modinfo modprobe depmod lsmod grep
    check_sudo

    # Ask for confirmation before proceeding
    confirm_execution

    # Ensure module directory exists (created by vmware-modconfig when it succeeds)
    rebuild_modules
    if ! sudo test -d "$MODDIR"; then
        echo "[WARN] The directory $MODDIR has not been found yet. The script will continue. Run the script again after fixing the build if necessary." >&2
    fi

    # Sign modules if needed
    sign_module_if_needed "$MODDIR/vmmon.ko" || exit 1
    sign_module_if_needed "$MODDIR/vmnet.ko" || exit 1

    # Refresh module dependency map for this kernel
    echo "[INFO] Running depmod for $KVER"
    DEPMOD_FAILED=0
    if ! sudo depmod -a "$KVER"; then
        echo "[ERROR] depmod failed for $KVER" >&2
        DEPMOD_FAILED=1
    fi

    # Try to load modules so the host becomes ready immediately
    try_load_modules

    if [ "$DEPMOD_FAILED" -eq 0 ]; then
        echo "[INFO] Completed: vmmon/vmnet modules processed for kernel $KVER. All signing and depmod steps finished successfully."
    fi

    echo "[INFO] Verifying signatures and load state..."
    modinfo -F signer "$MODDIR/vmmon.ko" 2>/dev/null || echo "vmmon.ko not found"
    modinfo -F signer "$MODDIR/vmnet.ko" 2>/dev/null || echo "vmnet.ko not found"
    lsmod | grep -E '^(vmmon|vmnet)' || echo "Modules not loaded: vmmon/vmnet"

    if [ "$DEPMOD_FAILED" -eq 1 ]; then
        return 1
    fi

    return 0
}

# Execute main function
main "$@"
