#!/bin/sh

########################################################################
# install_pip.sh: Bulk Python Library Install Script
#
#  Description:
#  This script automates the installation of a compact set of Python
#  libraries for scientific computing, data analysis, machine learning,
#  and Hugging Face work, plus the Python code-quality tools that pyck.py
#  requires. It ensures that these libraries are updated to their latest
#  versions for optimal performance and compatibility. Additionally, the
#  script supports environments with or without proxy settings, making it
#  suitable for various network configurations.
#
#  Author: id774 (More info: https://id774.net)
#  Source Code: https://github.com/id774/scripts
#  License: The GPL version 3, or LGPL version 3 (Dual License).
#  Contact: idnanashi@gmail.com
#
#  Usage:
#  Run this script in a terminal to set up your Python environment.
#
#  Examples:
#      ./install_pip.sh /path/to/python
#      ./install_pip.sh
#
#  Requirements:
#  - pip must be installed prior to executing this script.
#
#  Exit Status:
#  0: Success - Package installation processing completed.
#  126: Error - A required command exists but is not executable.
#  127: Error - A required command was not found.
#
#  Notes:
#  - If no path is provided, the script assumes default tools in PATH.
#  - Proxy support can be configured using the HTTP_PROXY environment variable.
#  - Executed package operations are printed before they run.
#  - The selected pip executable path is also logged after prerequisite checks.
#  - Proxy values are redacted from execution logs.
#  - This is a batch installer. A failure to update pip or install one
#    library is reported, but does not prevent later libraries from being
#    attempted.
#  - Normal installation is non-interactive and does not ask for
#    confirmation.
#
#  Version History:
#  v2.1 2026-10-20
#       Show executed pip commands and the selected pip executable path
#       while redacting proxy values in logs.
#  v2.0 2026-08-22
#       Slim the package set, retain the Python code-quality tools
#       required by pyck.py, and remove Easy Install.
#  v1.4 2026-07-11
#       Replace the awk {n,} interval expression in usage() with a portable
#       equivalent, since mawk on some systems matches it incorrectly.
#  v1.3 2025-06-23
#       Unified usage output to display full script header and support common help/version options.
#  v1.2 2025-04-13
#       Unify log level formatting using [INFO], [WARN], and [ERROR] tags.
#  v1.1 2025-03-22
#       Unify usage information by extracting help text from header comments.
#  v1.0 2025-01-16
#       Official release. Removed sudo dependency, improved documentation,
#       and refined error handling.
#  v0.4 2014-08-12
#       Added pip and pyflakes. Set upgrade as default.
#  v0.3 2014-06-27
#       Auto proxy detection.
#  v0.2 2014-02-10
#       Enabled proxy support.
#  v0.1 2014-02-09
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

# Set up the environment variables for pip
setup_environment() {
    if [ -n "$1" ]; then
        export PIP=$1/bin/pip
    else
        export PIP=pip
    fi

    # Verify that pip is available
    check_commands "$PIP"
    echo "[INFO] Using pip: $(command -v "$PIP")"

    # Set proxy if HTTP_PROXY is defined
    if [ -n "$HTTP_PROXY" ]; then
        PROXY="--proxy $HTTP_PROXY"
    else
        PROXY=""
    fi
}

# Install a single Python library
install_lib() {
    package=$1
    echo "[INFO] Installing $package..."
    set -- "$PIP" install $PROXY -U "$package"
    if [ -n "$PROXY" ]; then
        echo "[INFO] Executing: $PIP install --proxy [REDACTED] -U $package"
    else
        echo "[INFO] Executing: $*"
    fi
    if ! "$@"; then
        echo "[WARN] The installation of $package failed. The script will continue." >&2
    fi
    return 0
}

# Install the necessary Python libraries using pip
install_libs() {
    echo "[INFO] Updating pip to the latest version..."
    set -- "$PIP" install $PROXY -U pip
    if [ -n "$PROXY" ]; then
        echo "[INFO] Executing: $PIP install --proxy [REDACTED] -U pip"
    else
        echo "[INFO] Executing: $*"
    fi
    if ! "$@"; then
        echo "[WARN] The pip update failed. The script will continue." >&2
    fi

    echo "[INFO] Installing essential Python libraries..."
    # Roughly order general-purpose tools before larger frameworks and server tools.
    # Put external-service clients last when practical. The order is only a guide.
    # Define the list of libraries as a multi-line string
    libs="
    numpy
    scipy
    pandas
    scikit-learn
    matplotlib
    IPython
    jupyterlab
    torch
    transformers
    datasets
    huggingface_hub
    xgboost
    autopep8
    flake8
    autoflake
    isort
    "

    # Loop through each library and install it
    for lib in $libs; do
        install_lib "$lib"
    done
    return 0
}

# Main entry point of the script
main() {
    case "$1" in
        -h|--help|-v|--version) usage ;;
    esac

    echo "[INFO] Starting Python library installation..."
    setup_environment "$1"
    install_libs

    echo "[INFO] All specified python packages have been installed."
    return 0
}

# Execute main function
main "$@"
