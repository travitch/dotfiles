# Make freshly-installed rustup/cargo/elan/Homebrew visible to later recipes in the same run
#
# Default Homebrew bin directory for this OS (the official installer picks these prefixes)
brew_bin := if os() == "macos" {
    if arch() == "aarch64" { "/opt/homebrew/bin" } else { "/usr/local/bin" }
} else {
    "/home/linuxbrew/.linuxbrew/bin"
}
cargo_bin := env("CARGO_HOME", home_directory() / ".cargo") / "bin"
elan_bin := env("ELAN_HOME", home_directory() / ".elan") / "bin"
export PATH := cargo_bin + ":" + elan_bin + ":" + brew_bin + ":" + env("PATH")

# Install and update everything; independent groups run concurrently (cap with `just --jobs N`)
[default]
[parallel]
all: elan install-rust-analyzer update-crates update-brew repos update-claude-acp install-fedora-dependencies

# Pull repositories before building from them, so a pull can't race a build
[private]
repos: update-repos install-pipemacs install-strata-lsp

# Binary crates to install from crates.io (override with `just crates="a b" install-crates`)
crates := '''
    asciinema bat bottom cargo-update-installed du-dust
    fd-find flamegraph hexyl hyperfine just
    kalker lsd procs ripgrep dedoc
    skim spacer starship swordfish-rs tagref tailspin tokei uv
'''

# Install rustup for the current user if it is not already on PATH
rustup:
    #!/usr/bin/env bash
    set -euo pipefail
    if command -v rustup >/dev/null 2>&1; then
        echo "rustup already installed: $(command -v rustup)"
        exit 0
    fi
    curl --proto '=https' --tlsv1.2 -sSf https://sh.rustup.rs \
        | sh -s -- -y --no-modify-path --default-toolchain stable

# Add the rust-src rustup component (rust-analyzer needs it to analyze the standard library), and
# the rust-analyzer component unless a working rust-analyzer is already on PATH
install-rust-analyzer: rustup
    #!/usr/bin/env bash
    set -euo pipefail
    rustup component add rust-src
    rustup component add rust-analyzer
    # rustup always creates a rust-analyzer proxy in its bin directory, even without the
    # component, so check that it actually runs rather than just that it exists
    if rust-analyzer --version >/dev/null 2>&1; then
        echo "rust-analyzer already installed: $(rust-analyzer --version)"
        exit 0
    fi


# Install elan (the Lean toolchain manager) for the current user if it is not already on PATH
elan:
    #!/usr/bin/env bash
    set -euo pipefail
    if command -v elan >/dev/null 2>&1; then
        echo "elan already installed: $(command -v elan)"
        exit 0
    fi
    curl --proto '=https' --tlsv1.2 -sSf https://elan.lean-lang.org/elan-init.sh \
        | sh -s -- -y --no-modify-path --default-toolchain stable

# Install any crates from `crates` that are not already installed
install-crates: rustup
    #!/usr/bin/env bash
    set -euo pipefail
    installed="$(cargo install --list | awk '/^[^ ]/ { print $1 }')"
    crates=( {{ crates }} )
    for crate in "${crates[@]}"; do
        if grep -qxF "$crate" <<<"$installed"; then
            echo "$crate already installed"
        else
            cargo install --locked "$crate"
        fi
    done

# Re-run `cargo install --locked` for each installed crate that has a binary more than a day old
# (cargo only rebuilds when a newer version or git commit is available)
update-crates: install-crates
    #!/usr/bin/env bash
    set -euo pipefail
    stale=()  # entries are "crate<TAB>source", source empty for crates.io
    # Only crates listed in `crates` are updated; anything else installed by hand is left alone
    # (array first: `crates` spans several lines, which would split a plain command)
    managed_crates=( {{ crates }} )
    managed="$(printf '%s\n' "${managed_crates[@]}")"

    # `cargo install --list` prints "name vX.Y.Z[ (source)]:" followed by indented binary names
    crate="" source="" is_stale=0
    flush() {
        if [[ -n "$crate" ]] && (( is_stale )) && grep -qxF "$crate" <<<"$managed"; then
            stale+=("$crate"$'\t'"$source")
        fi
    }
    while IFS= read -r line; do
        if [[ "$line" =~ ^([^[:space:]]+)\ v[^[:space:]]+(\ \((.*)\))?:$ ]]; then
            flush
            crate="${BASH_REMATCH[1]}" source="${BASH_REMATCH[3]}" is_stale=0
        else
            bin="${line#"${line%%[![:space:]]*}"}"
            # -mtime +0: last modified more than 24 hours ago
            if [[ -n "$(find '{{ cargo_bin }}'/"$bin" -maxdepth 0 -mtime +0 2>/dev/null)" ]]; then
                is_stale=1
            fi
        fi
    done < <(cargo install --list)
    flush

    if (( ${#stale[@]} == 0 )); then
        echo "All installed crates were updated less than a day ago; skipping"
        exit 0
    fi

    failed=()
    for entry in "${stale[@]}"; do
        crate="${entry%%$'\t'*}" source="${entry#*$'\t'}"
        args=(--locked)
        case "$source" in
            "")
                ;;
            /*)
                # Installed from a local path; there's no upstream to check
                echo "Skipping $crate (installed from $source)"
                continue
                ;;
            *)
                # Git source: "URL[?branch=X|?tag=X|?rev=X]#commit"; reinstall from the same ref
                url="${source%%[?#]*}"
                args+=(--git "$url")
                if [[ "$source" =~ \?(branch|tag|rev)=([^#]+) ]]; then
                    args+=("--${BASH_REMATCH[1]}" "${BASH_REMATCH[2]}")
                fi
                ;;
        esac
        echo "Updating $crate"
        cargo install "${args[@]}" "$crate" || failed+=("$crate")
    done

    if (( ${#failed[@]} > 0 )); then
        echo "Failed to update: ${failed[*]}" >&2
        exit 1
    fi

# Install Homebrew with the official installer if there is no `brew` in `brew_bin`
install-homebrew:
    #!/usr/bin/env bash
    set -euo pipefail
    if [[ -x '{{ brew_bin }}/brew' ]]; then
        echo "Homebrew already installed: {{ brew_bin }}/brew"
        exit 0
    fi
    # NONINTERACTIVE skips the "press RETURN" prompt; sudo may still ask for a password
    curl -fsSL https://raw.githubusercontent.com/Homebrew/install/HEAD/install.sh \
        | NONINTERACTIVE=1 bash

# Homebrew formulae to install (override with `just brew_packages="a b" install-brew`)
brew_packages := '''
    tmux htop zuban ty yices2 z3 typescript jdtls llvm gopls bitwuzla eask-cli
    maven gradle pnpm vim cmake zig nodejs git jq zola
'''

# Install any formulae from `brew_packages` that are not already installed
install-brew:
    #!/usr/bin/env bash
    set -euo pipefail
    if [[ ! -x '{{ brew_bin }}/brew' ]]; then
        echo "No Homebrew found in {{ brew_bin }}; skipping"
        exit 0
    fi
    brew='{{ brew_bin }}/brew'
    installed="$("$brew" list --formula -1)"
    packages=( {{ brew_packages }} )
    missing=()
    for pkg in "${packages[@]}"; do
        if grep -qxF "$pkg" <<<"$installed"; then
            echo "$pkg already installed"
        else
            missing+=("$pkg")
        fi
    done
    if (( ${#missing[@]} > 0 )); then
        "$brew" install "${missing[@]}"
    fi

# Install cvc5 from its upstream Homebrew tap if it is not already installed
install-cvc5:
    #!/usr/bin/env bash
    set -euo pipefail
    if [[ ! -x '{{ brew_bin }}/brew' ]]; then
        echo "No Homebrew found in {{ brew_bin }}; skipping"
        exit 0
    fi
    brew='{{ brew_bin }}/brew'
    if "$brew" list --cask -1 | grep -qxF cvc5; then
        echo "cvc5 already installed"
    else
        "$brew" install --cask cvc5/cvc5/cvc5
    fi

# Run `brew upgrade` if the Homebrew bin directory is more than a day old
update-brew: install-brew install-cvc5
    #!/usr/bin/env bash
    set -euo pipefail
    if [[ ! -x '{{ brew_bin }}/brew' ]]; then
        echo "No Homebrew found in {{ brew_bin }}; skipping"
        exit 0
    fi
    # -mtime +0: last modified more than 24 hours ago
    if [[ -n "$(find '{{ brew_bin }}' -maxdepth 0 -mtime +0)" ]]; then
        '{{ brew_bin }}/brew' upgrade
    else
        echo "{{ brew_bin }} is less than a day old; skipping brew upgrade"
    fi

# Git repositories to clone into `source_dir` (override with `just repos="url1 url2" clone-repos`)
source_dir := home_directory() / "Source"
repos := '''
    https://github.com/strata-org/Strata
    https://github.com/travitch/pipemacs
    https://github.com/travitch/StrataLSP
'''

# Clone any repositories from `repos` that do not already exist in `source_dir`
clone-repos:
    #!/usr/bin/env bash
    set -euo pipefail
    mkdir -p '{{ source_dir }}'
    repos=( {{ repos }} )
    for url in "${repos[@]}"; do
        name="$(basename "$url" .git)"
        dest='{{ source_dir }}'/"$name"
        if [[ -e "$dest" ]]; then
            echo "$name already exists at $dest"
        else
            git clone "$url" "$dest"
        fi
    done

# Run `git pull` in each repository from `repos` that was last fetched more than a day ago
update-repos: clone-repos
    #!/usr/bin/env bash
    set -euo pipefail
    repos=( {{ repos }} )
    for url in "${repos[@]}"; do
        name="$(basename "$url" .git)"
        (
            cd '{{ source_dir }}'/"$name"
            # FETCH_HEAD is rewritten by every fetch/pull; a fresh clone has only HEAD
            stamp="$(git rev-parse --git-path FETCH_HEAD)"
            [[ -e "$stamp" ]] || stamp="$(git rev-parse --git-path HEAD)"
            # -mtime +0: last modified more than 24 hours ago
            if [[ -n "$(find "$stamp" -maxdepth 0 -mtime +0)" ]]; then
                echo "Updating $name"
                git pull
            else
                echo "$name was fetched less than a day ago; skipping"
            fi
        )
    done

# Build pipemacs and install its `pm` binary into ~/.local/bin
install-pipemacs: rustup clone-repos
    #!/usr/bin/env bash
    set -euo pipefail
    if [[ -e '{{ home_directory() }}/.local/bin/pm' ]]; then
        echo "pm already installed at {{ home_directory() }}/.local/bin/pm"
        exit 0
    fi
    cd '{{ source_dir }}/pipemacs'
    cargo build --release
    mkdir -p '{{ home_directory() }}/.local/bin'
    cp target/release/pm '{{ home_directory() }}/.local/bin/pm'

# Build StrataLSP and install its `stratalsp` binary into ~/.local/bin
install-strata-lsp: elan clone-repos
    #!/usr/bin/env bash
    set -euo pipefail
    if [[ -e '{{ home_directory() }}/.local/bin/stratalsp' ]]; then
        echo "stratalsp already installed at {{ home_directory() }}/.local/bin/stratalsp"
        exit 0
    fi
    cd '{{ source_dir }}/StrataLSP'
    lake build
    mkdir -p '{{ home_directory() }}/.local/bin'
    cp .lake/build/bin/stratalsp '{{ home_directory() }}/.local/bin/stratalsp'

# npm package providing the Claude Agent Client Protocol adapter (`claude-agent-acp`)
claude_acp := "@agentclientprotocol/claude-agent-acp"

# Install the Claude ACP adapter into npm's global prefix if it is not already installed
install-claude-acp: install-brew
    #!/usr/bin/env bash
    set -euo pipefail
    if ! command -v npm >/dev/null 2>&1; then
        echo "npm not found on PATH; install Node.js first" >&2
        exit 1
    fi
    if npm ls -g --depth=0 '{{ claude_acp }}' >/dev/null 2>&1; then
        echo "{{ claude_acp }} already installed"
    else
        npm install -g '{{ claude_acp }}'
    fi

# Update the Claude ACP adapter to the latest release if its install is more than a day old
update-claude-acp: install-claude-acp
    #!/usr/bin/env bash
    set -euo pipefail
    pkg_dir="$(npm root -g)/{{ claude_acp }}"
    # -mtime +0: last modified more than 24 hours ago
    if [[ -n "$(find "$pkg_dir" -maxdepth 0 -mtime +0)" ]]; then
        # @latest rather than `npm update`: a caret range on a 0.x version never crosses minor releases
        npm install -g '{{ claude_acp }}@latest'
    else
        echo "{{ claude_acp }} was updated less than a day ago; skipping"
    fi

# Fedora packages to install with dnf (override with `just fedora_packages="a b" install-fedora-dependencies`)
fedora_packages := '''
    gcc g++ libgccjit-devel sqlite-devel gnutls-devel ncurses-devel zlib-devel texinfo
    hunspell-en-US bubblewrap socat
'''

# Install any packages from `fedora_packages` that are not already installed (Fedora/dnf only)
install-fedora-dependencies:
    #!/usr/bin/env bash
    set -euo pipefail
    if [[ '{{ os() }}' != linux ]]; then
        echo "Not running on Linux ({{ os() }}); skipping"
        exit 0
    fi
    if ! command -v dnf >/dev/null 2>&1; then
        echo "dnf not found; skipping"
        exit 0
    fi
    packages=( {{ fedora_packages }} )
    missing=()
    for pkg in "${packages[@]}"; do
        if rpm -q --quiet "$pkg"; then
            echo "$pkg already installed"
        else
            missing+=("$pkg")
        fi
    done
    if (( ${#missing[@]} > 0 )); then
        sudo dnf install -y "${missing[@]}"
    fi

# Fonts to install with `install-fonts`, one zip archive per line: directory name, SHA-256, URL
fonts_dir := home_directory() / if os() == "macos" { "Library/Fonts" } else { ".fonts" }
fonts := '''
    MonaspaceNF 9b7f9505d977601d8819dfdb57fa4b49bdab61132b6d1131c2e8d092066edc5a https://github.com/githubnext/monaspace/releases/download/v1.400/monaspace-nerdfonts-v1.400.zip
'''

# Changing an entry's hash replaces the installed copy
#
# Install any fonts from `fonts` that are not already installed for the current user
install-fonts:
    #!/usr/bin/env bash
    set -euo pipefail
    mkdir -p '{{ fonts_dir }}'
    # Staged inside fonts_dir so that the final `mv` stays on one filesystem
    tmp="$(mktemp -d '{{ fonts_dir }}/.install-fonts.XXXXXX')"
    trap 'rm -rf "$tmp"' EXIT

    # macOS doesn't always have sha256sum, and Fedora doesn't always have shasum
    if command -v sha256sum >/dev/null 2>&1; then
        sha256=(sha256sum)
    else
        sha256=(shasum -a 256)
    fi

    fonts=( {{ fonts }} )
    for (( i = 0; i < ${#fonts[@]}; i += 3 )); do
        name="${fonts[i]}" expected="${fonts[i+1]}" url="${fonts[i+2]}"
        dest='{{ fonts_dir }}'/"$name"
        # Each installed directory records the hash of the archive it came from
        stamp="$dest/.archive-sha256"
        if [[ -e "$stamp" && "$(<"$stamp")" == "$expected" ]]; then
            echo "$name already installed"
            continue
        fi
        if [[ -e "$dest" && ! -e "$stamp" ]]; then
            echo "$dest exists but was not created by install-fonts; not replacing it" >&2
            exit 1
        fi

        echo "Installing $name"
        archive="$tmp/$name.zip"
        curl -fL --proto '=https' -o "$archive" "$url"
        actual="$("${sha256[@]}" "$archive" | awk '{ print $1 }')"
        if [[ "$actual" != "$expected" ]]; then
            echo "SHA-256 mismatch for $url: expected $expected, got $actual" >&2
            exit 1
        fi
        mkdir "$tmp/$name"
        unzip -q "$archive" -d "$tmp/$name"
        echo "$expected" >"$tmp/$name/.archive-sha256"
        rm -rf "$dest"
        mv "$tmp/$name" "$dest"
    done

    # macOS picks up new fonts by itself
    if [[ '{{ os() }}' == linux ]]; then
        fc-cache '{{ fonts_dir }}'
    fi

# Emacs release to build with `build-emacs` (override with `just emacs_version=X build-emacs`)
emacs_version := "31.1"
emacs_url := "https://ftp.gnu.org/gnu/emacs/emacs-" + emacs_version + ".tar.xz"

# Download, build, and install Emacs `emacs_version` into /usr/local/emacs/<version>,
# linked against the tree-sitter from `build-tree-sitter` rather than Fedora's
build-emacs: install-fedora-dependencies build-tree-sitter
    #!/usr/bin/env bash
    set -euo pipefail
    tarball='/tmp/emacs-{{ emacs_version }}.tar.xz'
    [[ -e "$tarball" ]] || curl -fL --proto '=https' -o "$tarball" '{{ emacs_url }}'
    tar -C /tmp -xf "$tarball"
    cd '/tmp/emacs-{{ emacs_version }}'
    # pkg-config searches PKG_CONFIG_PATH before the system dirs, so configure
    # picks up our tree-sitter.pc (headers in /usr/local/include, lib in tree_sitter_libdir)
    export PKG_CONFIG_PATH='{{ tree_sitter_libdir }}/pkgconfig'
    # tree_sitter_libdir is not in the system linker search path, so embed it in the
    # binary as a RUNPATH; passing LDFLAGS to configure makes every link step use it
    ./configure \
        --prefix='/usr/local/emacs/{{ emacs_version }}' \
        --with-sound=no \
        --with-native-compilation=yes \
        --with-tree-sitter \
        LDFLAGS='-Wl,-rpath,{{ tree_sitter_libdir }}'
    make -j4
    # Refuse to install unless the binary really resolves our tree-sitter
    if ! ldd src/emacs | grep -qF '{{ tree_sitter_libdir }}/libtree-sitter.so.'; then
        echo "src/emacs is not linked against {{ tree_sitter_libdir }}/libtree-sitter" >&2
        ldd src/emacs | grep tree-sitter >&2 || true
        exit 1
    fi

# tree-sitter release to build with `build-tree-sitter` (override with `just tree_sitter_version=X build-tree-sitter`)
tree_sitter_version := "0.27.3"
tree_sitter_url := "https://github.com/tree-sitter/tree-sitter/archive/refs/tags/v" + tree_sitter_version + ".tar.gz"
# Kept out of /usr so it never collides with Fedora's libtree-sitter packages
tree_sitter_libdir := "/usr/local/lib64"

# Download, build, and install the tree-sitter library into /usr/local (libraries in `tree_sitter_libdir`)
build-tree-sitter:
    #!/usr/bin/env bash
    set -euo pipefail
    tarball='/tmp/tree-sitter-{{ tree_sitter_version }}.tar.gz'
    [[ -e "$tarball" ]] || curl -fL --proto '=https' -o "$tarball" '{{ tree_sitter_url }}'
    tar -C /tmp -xzf "$tarball"
    cd '/tmp/tree-sitter-{{ tree_sitter_version }}'
    # There is no configure step; the Makefile takes its install paths as variables.
    # LIBDIR must be passed to both steps: `make` writes it into tree-sitter.pc
    # (as libdir=${prefix}/lib64) and `make install` uses it as the destination.
    # No ldconfig: tree_sitter_libdir isn't in the linker search path; build-emacs
    # finds it through an embedded RUNPATH instead.
    dirs=(PREFIX=/usr/local LIBDIR='{{ tree_sitter_libdir }}')
    make "${dirs[@]}"
    sudo make install "${dirs[@]}"

# GitHub repositories to keep as bare mirrors in `mirror_dir`
# (override with `just github_mirrors="url1 url2" mirror-github`)
mirror_dir := home_directory() / "Projects" / "Github"
github_mirrors := '''
    https://github.com/travitch/lgtm.el
    https://github.com/travitch/elph.el
    https://github.com/travitch/eglot-trx.el
    https://github.com/travitch/pipemacs
    https://github.com/travitch/eglot-viz.el
    https://github.com/travitch/travitch
    https://github.com/travitch/diff-gutter.el
    https://github.com/travitch/StrataLSP
    https://github.com/travitch/arithmetic-circuit-compiler
    https://github.com/travitch/tree-sitter-lean-lazy
    https://github.com/travitch/blog
    https://github.com/travitch/whole-program-llvm
    https://github.com/travitch/haggle
    https://github.com/travitch/qmk_firmware
    https://github.com/travitch/build-bom
    https://github.com/travitch/itanium-abi
    https://github.com/travitch/ql-grep
    https://github.com/travitch/persistent-vector
    https://github.com/travitch/datalog
    https://github.com/travitch/robbed
'''

# Create a bare `git clone --mirror` of each repository in `github_mirrors` that isn't mirrored yet
mirror-github:
    #!/usr/bin/env bash
    set -euo pipefail
    mkdir -p '{{ mirror_dir }}'
    urls=( {{ github_mirrors }} )
    for url in "${urls[@]}"; do
        # Bare repositories conventionally end in .git (lgtm.el -> lgtm.el.git)
        dest='{{ mirror_dir }}'/"$(basename "$url" .git).git"
        if [[ -e "$dest" ]]; then
            echo "$(basename "$dest") already mirrored"
        else
            git clone --mirror "$url" "$dest"
        fi
    done

# Refresh every mirror in `github_mirrors` from GitHub (bare repos can't `pull`, so fetch all refs)
update-mirrors: mirror-github
    #!/usr/bin/env bash
    set -euo pipefail
    urls=( {{ github_mirrors }} )
    for url in "${urls[@]}"; do
        name="$(basename "$url" .git).git"
        echo "Updating $name"
        # --prune drops branches and tags that were deleted upstream, keeping it an exact mirror
        git -C '{{ mirror_dir }}'/"$name" remote update --prune
    done
