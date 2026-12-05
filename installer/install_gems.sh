#!/bin/sh

########################################################################
# install_gems.sh: Bulk Ruby Gem Install Script
#
#  Description:
#  This script automates the installation of a compact, focused set of
#  commonly used modern Ruby development gems. It updates the gem system
#  to the latest version and installs these gems. Proxy settings are
#  supported via the HTTP_PROXY environment variable, ensuring
#  compatibility with various network configurations.
#
#  Author: id774 (More info: https://id774.net)
#  Source Code: https://github.com/id774/scripts
#  License: The GPL version 3, or LGPL version 3 (Dual License).
#  Contact: idnanashi@gmail.com
#
#  Usage:
#  Run this script in a terminal to set up your Ruby environment.
#
#  Examples:
#      ./install_gems.sh /path/to/ruby
#      ./install_gems.sh
#
#  Requirements:
#  - Ruby and gem must be installed prior to executing this script.
#
#  Exit Status:
#  0: Success - Gem installation processing completed.
#  126: Error - A required command exists but is not executable.
#  127: Error - A required command was not found.
#
#  Notes:
#  - If no path is provided, the script assumes default tools in PATH.
#  - Proxy support can be configured using the HTTP_PROXY environment variable.
#  - Executed package operations are printed before they run.
#  - The selected gem executable path is also logged after prerequisite checks.
#  - Proxy values are redacted from execution logs.
#  - This is a batch installer. A failure to update RubyGems or install
#    one gem is reported, but does not prevent later gems from being
#    attempted.
#  - Normal installation is non-interactive and does not ask for
#    confirmation.
#
#  Version History:
#  v4.1 2026-10-20
#       Show executed RubyGems commands and the selected gem executable
#       path while redacting proxy values in logs.
#  v4.0 2026-08-22
#       Slim the gem set and improve portability.
#  v3.4 2026-07-11
#       Replace the awk {n,} interval expression in usage() with a portable
#       equivalent, since mawk on some systems matches it incorrectly.
#  v3.3 2025-06-23
#       Unified usage output to display full script header and support common help/version options.
#  v3.2 2025-04-13
#       Unify log level formatting using [INFO], [WARN], and [ERROR] tags.
#  v3.1 2025-03-22
#       Unify usage information by extracting help text from header comments.
#  v3.0 2025-01-16
#       Official release. Removed sudo dependency, improved documentation,
#       and refined error handling.
#  v2.4 2019-01-14
#       Options removed.
#  v2.3 2014-07-08
#       Auto proxy detection.
#  v2.2 2014-01-30
#       No sudo option.
#  v2.1 2013-04-21
#       Options as default.
#  v2.0 2012-10-31
#       Added some gems.
#  v1.0 2008-08-15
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

# Set up the environment variables for gem
setup_environment() {
    if [ -n "$1" ]; then
        export GEM=$1/bin/gem
    else
        export GEM=gem
    fi

    # Verify that gem is available
    check_commands "$GEM"
    echo "[INFO] Using gem: $(command -v "$GEM")"

    # Set proxy if HTTP_PROXY is defined
    if [ -n "$HTTP_PROXY" ]; then
        PROXY="--http-proxy $HTTP_PROXY"
    else
        PROXY=""
    fi
}

# Install a single Ruby gem
install_gem() {
    gem_name=$1
    echo "[INFO] Installing $gem_name..."
    set -- "$GEM" install $PROXY "$gem_name"
    if [ -n "$PROXY" ]; then
        echo "[INFO] Executing: $GEM install --http-proxy [REDACTED] $gem_name"
    else
        echo "[INFO] Executing: $*"
    fi
    if ! "$@"; then
        echo "[WARN] The installation of $gem_name failed. The script will continue." >&2
    fi
    return 0
}

# Install the necessary Ruby gems
install_gems() {
    echo "[INFO] Updating gem system to the latest version..."
    set -- "$GEM" update --system $PROXY
    if [ -n "$PROXY" ]; then
        echo "[INFO] Executing: $GEM update --system --http-proxy [REDACTED]"
    else
        echo "[INFO] Executing: $*"
    fi
    if ! "$@"; then
        echo "[WARN] The RubyGems update failed. The script will continue." >&2
    fi

    echo "[INFO] Installing essential Ruby gems..."
    # Roughly order general-purpose tools before larger frameworks and server tools.
    # Put external-service clients last when practical. The order is only a guide.
    # Define the list of gems as a multi-line string
    gems="
    automatic
    bundler
    rake
    rails
    debug
    pry
    rubocop
    ruby-lsp
    rspec
    brakeman
    nokogiri
    sqlite3
    "

    # Loop through each gem and install it
    for gem in $gems; do
        install_gem "$gem"
    done

    echo "[INFO] Listing installed gems..."
    if ! $GEM list --local; then
        echo "[WARN] The attempt to list installed gems failed. The script will continue." >&2
    fi
    return 0
}

# Main entry point of the script
main() {
    case "$1" in
        -h|--help|-v|--version) usage ;;
    esac

    echo "[INFO] Starting Ruby gem installation..."
    setup_environment "$1"

    install_gems

    echo "[INFO] All specified Ruby gem packages have been installed."
    return 0
}

# Execute main function
main "$@"
