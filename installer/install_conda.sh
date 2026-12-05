#!/bin/sh

########################################################################
# install_conda.sh: Bulk Python Library Install Script
#
#  Description:
#  This script sets up a Python development environment by installing
#  a compact set of libraries using Conda. It ensures that the common
#  dependencies for scientific computing, data analysis, machine
#  learning, and Hugging Face work are installed and ready for use.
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
#     ./install_conda.sh /path/to/conda
#     ./install_conda.sh
#
#  Requirements:
#  - Conda must be installed prior to executing this script.
#
#  Exit Status:
#  0: Success - Package installation processing completed.
#  126: Error - A required command exists but is not executable.
#  127: Error - A required command was not found.
#
#  Notes:
#  - If no prefix is provided, the script uses `conda` from PATH.
#  - If a prefix is provided, the script uses `<PREFIX>/bin/conda`.
#  - Includes a focused set of tools for scientific computing, data
#    analysis, machine learning, and Hugging Face work.
#  - This is a batch installer. A failure to update Conda or install one
#    library is reported, but does not prevent later libraries from being
#    attempted.
#  - Normal installation is non-interactive and does not ask for
#    confirmation.
#  - Executed package operations are printed before they run.
#  - The selected conda executable path is also logged after prerequisite checks.
#  - Bulk packages are installed into the selected Conda base environment,
#    regardless of the caller's active environment.
#
#  Version History:
#  v2.2 2026-10-20
#       Log Conda commands and the selected executable, and target the
#       selected base environment for installs (incompatible change).
#  v2.1 2026-09-27
#       Use Conda from PATH by default while retaining explicit prefix selection.
#  v2.0 2026-08-22
#       Slim the package set, remove Easy Install, and improve portability.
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
#       Official release. Improved documentation, added command existence
#       checks, refined error handling.
#  v0.3 2018-05-10
#       Removed conda-forge channel.
#  v0.2 2018-05-02
#       Added conda-forge channel.
#  v0.1 2018-02-28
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

# Set up the environment variables for Conda
setup_environment() {
    if [ -n "$1" ]; then
        export CONDA=$1/bin/conda
    else
        export CONDA=conda
    fi

    # Verify that Conda is available
    check_commands "$CONDA"
    echo "[INFO] Using conda: $(command -v "$CONDA")"

    if ! CONDA_BASE=$("$CONDA" info --base); then
        echo "[ERROR] Failed to determine the selected Conda base environment." >&2
        exit 1
    fi
    case "$CONDA_BASE" in
        /*) ;;
        *)
            echo "[ERROR] Invalid Conda base environment path: $CONDA_BASE" >&2
            exit 1
            ;;
    esac
    if [ ! -d "$CONDA_BASE" ]; then
        echo "[ERROR] Conda base environment directory was not found: $CONDA_BASE" >&2
        exit 1
    fi
    echo "[INFO] Target environment: $CONDA_BASE"
}

# Install a single Python library using Conda
install_lib() {
    package=$1
    echo "[INFO] Installing $package..."
    set -- "$CONDA" install -p "$CONDA_BASE" -y "$package"
    echo "[INFO] Executing: $*"
    if ! "$@"; then
        echo "[WARN] The installation of $package failed. The script will continue." >&2
    fi
    return 0
}

# Install the necessary libraries using Conda
install_libs() {
    echo "[INFO] Updating Conda base environment..."
    set -- "$CONDA" update -n base -y conda
    echo "[INFO] Executing: $*"
    if ! "$@"; then
        echo "[WARN] The Conda update failed. The script will continue." >&2
    fi

    echo "[INFO] Installing essential libraries using Conda..."
    # Roughly order general-purpose tools before larger frameworks and server tools.
    # Put external-service clients last when practical. The order is only a guide.
    # Define the list of libraries as a multi-line string
    libs="
    numpy
    scipy
    pandas
    scikit-learn
    matplotlib
    ipython
    jupyterlab
    pytorch
    transformers
    datasets
    huggingface_hub
    xgboost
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

    echo "[INFO] Starting Conda environment setup and library installation..."
    setup_environment "$1"
    install_libs

    echo "[INFO] All specified conda packages have been installed."
    return 0
}

# Execute main function
main "$@"
