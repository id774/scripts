#!/bin/sh

########################################################################
# debian_desktop_apt.sh: Bulk Apt Install Script for Debian Desktop
#
#  Description:
#  Install and update desktop software on Debian-based systems, grouped by purpose.
#  Package categories (representative examples):
#    - Desktop environment:
#        * Xfce components and themes: xfwm4, xfwm4-themes, xfce4-goodies, xfce4-terminal
#        * GNOME themes: gnome-themes, gnome-themes-extras
#    - Japanese input method:
#        * im-config, ibus, ibus-mozc
#    - Fonts:
#        * ttf-bitstream-vera, fonts-vlgothic, fonts-dejavu, fonts-ipafont, fonts-ipaexfont
#    - GUI package managers:
#        * synaptic, gdebi
#    - Multimedia codecs:
#        * gstreamer1.0-libav
#        * (optional) proprietary codecs or extras as needed
#    - Icon and artwork themes:
#        * papirus-icon-theme, bibata-cursor-theme, gnome-backgrounds, libjxl-gdk-pixbuf
#    - Desktop configuration tools:
#        * dconf-cli, gnome-tweaks
#    - Utilities:
#        * ranger, atool, highlight, caca-utils, w3m, poppler-utils, mediainfo
#    - Optional desktop applications:
#        * Browsers: firefox, firefox-locale-ja, chromium, chromium-l10n
#        * Mail: thunderbird, thunderbird-locale-ja
#        * Office: libreoffice
#        * Editors and IME helpers: emacs-mozc, mozc-server, mozc-utils-gui
#        * File and image tools: thunar, gthumb
#        * Media and comms: vlc, pidgin
#        * Documents and readers: xpdf, evince, comix, fbreader
#        * Networking and remote: wireshark, xtightvncviewer
#        * Torrents: bittorrent-gui, ktorrent, qbittorrent
#
#  Author: id774 (More info: https://id774.net)
#  Source Code: https://github.com/id774/scripts
#  License: The GPL version 3, or LGPL version 3 (Dual License).
#  Contact: idnanashi@gmail.com
#
#  Usage:
#  Run the script directly without explicit 'sudo', as it uses 'sudo' internally for privilege elevation:
#      ./debian_desktop_apt.sh
#
#  You may be prompted to enter your password due to 'sudo' commands within the
#  script. Ensure that you trust the script before executing it, as it performs
#  system updates, upgrades, and installs a pre-defined set of packages,
#  including basic tools, system utilities, development tools, editors, and more.
#
#  Notes:
#  - The script is designed for Debian-based desktop systems.
#  - Internet connectivity is required for package downloads.
#  - Review and modify the package lists as needed for your setup.
#
#  Exit Status:
#  The script requires an existing desktop environment and does not install
#  one on its own. It checks if each package is already installed to prevent
#  unnecessary reinstallation. A package install failure is visible in the
#  apt-get output and does not stop later package attempts. After all package
#  attempts, the script reports whether the Japanese input method packages are
#  installed. A missing package produces a warning and does not change the exit
#  status. Reaching the end of a normal batch traversal returns 0.
#
#  Version History:
#  v2.5 2026-12-23
#       Replace Fcitx 5 with IBus, report whether its packages are installed, and
#       add GNOME backgrounds with the JPEG XL loader required to display them.
#  v2.4 2026-09-20
#       Own desktop prerequisites locally, detect optional tasksel by executable
#       path with session fallback, and describe package work as best-effort.
#  v2.3 2026-09-06
#       Check uname before using it for system detection.
#  v2.2 2026-07-11
#       Replace the awk {n,} interval expression in usage() with a portable
#       equivalent, since mawk on some systems matches it incorrectly.
#  v2.1 2025-08-20
#       Expanded header documentation to list package categories and representative
#       software installed via apt for improved clarity.
#  v2.0 2025-08-12
#       Improved desktop environment detection logic and reviewed several package selections.
#  v1.5 2025-06-23
#       Unified usage output to display full script header and support common help/version options.
#  v1.4 2025-04-13
#       Unify log level formatting using [INFO], [WARN], and [ERROR] tags.
#  v1.3 2025-03-22
#       Unify usage information by extracting help text from header comments.
#  v1.2 2025-03-13
#       Added system checks and improved error handling.
#       Redirected error messages to stderr for better logging and debugging.
#  v1.1 2025-03-05
#       Added sudo privilege check when --sudo option is specified.
#  v1.0 2024-03-23
#       Refactored for improved structure and POSIX compliance.
#  v0.1 2011-09-28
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
    os="$(uname -s 2>/dev/null)"
    if [ "$os" != "Linux" ]; then
        echo "[ERROR] This script is intended for Linux systems only." >&2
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

# Check whether an optional command resolves to an executable path
command_is_usable() {
    optional_cmd_path=$(command -v "$1" 2>/dev/null)
    [ -n "$optional_cmd_path" ] && [ -x "$optional_cmd_path" ]
}

# Check if a desktop environment is installed (Debian/Ubuntu)
check_desktop_installed() {
    check_commands grep ls

    # Prefer tasksel if available
    if command_is_usable tasksel; then
        if LC_ALL=C tasksel --list-tasks | grep -q '^i.*desktop'; then
            echo "[INFO] Desktop environment detected via tasksel."
            return 0
        fi
    fi

    # Fallback: check for session files
    if [ -d /usr/share/xsessions ] && ls /usr/share/xsessions/*.desktop >/dev/null 2>&1; then
        echo "[INFO] Desktop environment detected via /usr/share/xsessions."
        return 0
    fi
    if [ -d /usr/share/wayland-sessions ] && ls /usr/share/wayland-sessions/*.desktop >/dev/null 2>&1; then
        echo "[INFO] Desktop environment detected via /usr/share/wayland-sessions."
        return 0
    fi

    echo "[ERROR] No desktop environment detected." >&2
    exit 1
}

# System update and upgrade
apt_upgrade() {
    sudo apt-get update &&
    sudo apt-get -y upgrade &&
    sudo apt-get autoclean &&
    sudo apt-get -y autoremove
}

# Install package if not already installed
smart_apt() {
    for pkg do
        if [ "$(dpkg-query -W -f='${Status}' "$pkg" 2>/dev/null | grep -c "ok installed")" -eq 0 ]; then
            sudo apt-get -y install "$pkg"
        fi
    done
}

# Roughly order general-purpose tools before larger frameworks and server tools.
# Put external-service clients last when practical. The order is only a guide.

# Desktop environment packages
desktop_environment() {
    smart_apt xfwm4 xfwm4-themes xfce4-goodies xfce4-terminal gnome-themes gnome-themes-extras
}

# Japanese input method packages
inputs_packages() {
    smart_apt im-config ibus ibus-mozc
}

# Font packages
fonts_packages() {
    smart_apt ttf-bitstream-vera fonts-vlgothic fonts-dejavu fonts-ipafont fonts-ipaexfont
}

# Package manager tools
package_manager() {
    smart_apt synaptic gdebi
}

# Multimedia codec packages
codec_packages() {
    smart_apt gstreamer1.0-libav
    # Optional: proprietary codecs, fonts, etc.
    # smart_apt ubuntu-restricted-extras
}

# Icon and artwork packages
icon_packages() {
    smart_apt papirus-icon-theme bibata-cursor-theme gnome-backgrounds libjxl-gdk-pixbuf
}

# Configuration tools
gconf_packages() {
    smart_apt dconf-cli gnome-tweaks
}

# Utility packages
utils_packages() {
    smart_apt ranger caca-utils highlight atool w3m poppler-utils mediainfo
}

# Remove Desktop client
remote_desktop_packages() {
    smart_apt remmina remmina-plugin-rdp remmina-plugin-vnc
}

# Optional packages
optional_packages() {
    smart_apt thunderbird thunderbird-locale-ja firefox firefox-locale-ja \
              emacs-mozc mozc-server mozc-utils-gui libreoffice gthumb thunar bittorrent-gui ktorrent qbittorrent \
              vlc pidgin xpdf evince comix fbreader wireshark xtightvncviewer chromium chromium-l10n
}

# Report whether the Japanese input method packages are installed
verify_inputs_packages() {
    missing_packages=""
    for pkg in im-config ibus ibus-mozc; do
        if [ "$(dpkg-query -W -f='${Status}' "$pkg" 2>/dev/null | grep -c "ok installed")" -eq 0 ]; then
            missing_packages="$missing_packages $pkg"
        fi
    done

    if [ -z "$missing_packages" ]; then
        echo "[INFO] All Japanese input method packages are installed."
    else
        echo "[WARN] Some Japanese input method packages are not installed:$missing_packages" >&2
    fi
    return 0
}

# Main entry point of the script
main() {
    case "$1" in
        -h|--help|-v|--version) usage ;;
    esac

    check_system
    check_desktop_installed
    check_commands apt-get dpkg-query
    check_sudo
    apt_upgrade
    desktop_environment
    inputs_packages
    fonts_packages
    package_manager
    codec_packages
    icon_packages
    gconf_packages
    utils_packages
    remote_desktop_packages
    optional_packages
    verify_inputs_packages

    echo "[INFO] Debian desktop package installation processing completed."
    return 0
}

# Execute main function
main "$@"
