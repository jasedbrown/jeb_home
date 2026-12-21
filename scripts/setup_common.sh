#!/bin/bash
# setup_common.sh

# Lower the paranoia level for better flamegraphs
sudo sh -c 'echo -1 > /proc/sys/kernel/perf_event_paranoid'
sudo sh -c 'echo 0 > /proc/sys/kernel/kptr_restrict'

# install rust and libraries
if [ ! -d "$HOME/.rustup" ] || ! command -v rustc &> /dev/null; then
    echo "Installing rust..."

    curl --proto '=https' --tlsv1.2 -sSf https://sh.rustup.rs | sh
    # export to run the `cargo install` commands below
    export PATH=$PATH:$HOME/.cargo/bin

    rustup component add rust-src
    rustup component add rust-analyzer
    cargo install --locked sccache
    cargo install --locked inferno
    cargo install --locked cargo-nextest
fi


#################################
# java

# The JDK and maven come from each OS's package list. Machines without java
# (e.g. the Pi) skip the JDTLS install.
if command -v java &> /dev/null; then
    "$(dirname "$0")/setup_jdtls.sh"
fi


#################################
# python

# uv manages python tools (and python versions, if ever needed).
# Arch packages it; elsewhere use the standalone installer, which drops it in ~/.local/bin.
if ! command -v uv >/dev/null 2>&1; then
    echo "Installing uv..."
    curl -LsSf https://astral.sh/uv/install.sh | env UV_NO_MODIFY_PATH=1 sh
    export PATH="$HOME/.local/bin:$PATH"
elif [ "$(command -v uv)" = "$HOME/.local/bin/uv" ]; then
    # standalone installs aren't covered by a package manager, so update them here
    uv self update
fi

# Install global Python LSP + helpers if not already installed
if ! uv tool list 2>/dev/null | grep -q "python-lsp-server"; then
    # --force replaces a pylsp entrypoint left behind by an old pipx install
    uv tool install --force python-lsp-server \
        --with pylsp-mypy --with python-lsp-black --with python-lsp-ruff --with pylsp-rope
fi


#################################
# Install golang
# the official docs on supporting multiple installed SDKs version is a fucking joke:
# https://go.dev/doc/manage-install
# GO_DIR="/usr/local/go"
# if [ ! -d "$GO_DIR" ]; then
#     echo "Installing golang..."
#     sudo mkdir -p $GO_DIR
#     sudo chown $(whoami):$(whoami) $GO_DIR

#     # Download from https://go.dev/doc/install
#     # install to $GO_DIR, unzip in version-name directory

#     # create a symlink
    
# fi
