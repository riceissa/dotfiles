#!/bin/bash

if [ -z "$1" ]; then
    show_help=yes
fi

while [ -n "$1" ]; do
    case "$1" in
    bash) install_bash=yes
        ;;
    editorconfig) install_editorconfig=yes
        ;;
    emacs) install_emacs=yes
        ;;
    gf) install_gf=yes
        ;;
    ghostty) install_ghostty=yes
        ;;
    git) install_git=yes
        ;;
    git_diff_highlight) install_git_diff_highlight=yes
        ;;
    kitty) install_kitty=yes
        ;;
    lazygit) install_lazygit=yes
        ;;
    local_bin) install_local_bin=yes
        ;;
    mocp) install_mocp=yes
        ;;
    neovim) install_neovim=yes
        ;;
    newsboat) install_newsboat=yes
        ;;
    proselint) install_proselint=yes
        ;;
    tmux) install_tmux=yes
        ;;
    vim) install_vim=yes
        ;;
    vim_characterize) install_vim_characterize=yes
        ;;
    vim_commentary) install_vim_commentary=yes
        ;;
    vim_sleuth) install_vim_sleuth=yes
        ;;
    -h|--help) show_help=yes
        ;;
    *)
        echo "Unknown program '$1'"
    esac
    shift
done

if [ -n "$show_help" ]; then
cat <<'EOF'
Usage:
  ./install-linux.sh [options] [programs...]

Options:
  -h, --help        Show this help

Arguments:
  programs          Can be one or more of the following, separated by spaces:
                    bash, editorconfig, emacs, gf, ghostty, git,
                    git_diff_highlight, kitty, lazygit, local_bin, mocp, neovim,
                    newsboat, proselint, tmux, vim, vim_characterize,
                    vim_commentary, vim_sleuth

For instance to install dotfiles for Vim and tmux, run:
    ./install-linux.sh vim tmux
EOF
    exit
fi

if [ -n "$install_bash" ]; then
    if grep -q -e "^HISTSIZE" ~/.bashrc; then
        echo "HISTSIZE found; editing value to 1000000"
        sed -i 's/^HISTSIZE=.*/HISTSIZE=1000000/' ~/.bashrc
    else
        echo "HISTSIZE not found; adding HISTSIZE=1000000"
        echo "HISTSIZE=1000000" >> ~/.bashrc
    fi
    if grep -q -e "^HISTFILESIZE" ~/.bashrc; then
        echo "HISTFILESIZE found; editing value to 1000000"
        sed -i 's/^HISTFILESIZE=.*/HISTFILESIZE=1000000/' ~/.bashrc
    else
        echo "HISTFILESIZE not found; adding HISTFILESIZE=1000000"
        echo "HISTFILESIZE=1000000" >> ~/.bashrc
    fi
    if grep -q -e "^HISTCONTROL" ~/.bashrc; then
        echo "HISTCONTROL found; editing value to ignoreboth:erasedups"
        sed -i 's/^HISTCONTROL=.*/HISTCONTROL=ignoreboth:erasedups/' ~/.bashrc
    else
        echo "HISTCONTROL not found; adding HISTCONTROL=ignoreboth:erasedups"
        echo "HISTCONTROL=ignoreboth:erasedups" >> ~/.bashrc
    fi
    common_bash_line="[ -f $(pwd)/bash/common.bash ] && source $(pwd)/bash/common.bash"
    if grep -q -F "$common_bash_line" ~/.bashrc; then
        echo "common.bash found in bashrc; not doing anything"
    else
        echo "common.bash not found in bashrc; adding line to source it"
        echo "$common_bash_line" >> ~/.bashrc
        touch ~/.full_history
        chmod 600 ~/.full_history
    fi
fi

if [ -n "$install_editorconfig" ]; then
    ln -sv "$(pwd)/.editorconfig" ~/.editorconfig
fi

if [ -n "$install_emacs" ]; then
    mkdir -p ~/.emacs.d
    ln -sv "$(pwd)/.emacs.d/init.el" ~/.emacs.d/init.el
    ln -sv "$(pwd)/.emacs.d/common.el" ~/.emacs.d/common.el
    ln -sv "$(pwd)/.emacs.d/spaced-inbox.el" ~/.emacs.d/spaced-inbox.el

    # Vim and Hunspell both have pretty much the same spell file format (one
    # word per line), so just use the same file.
    mkdir -p "$HOME/.vim/spell"
    touch "$HOME/.vim/spell/en.utf-8.add"
    ln -sv "$HOME/.vim/spell/en.utf-8.add" "$HOME/.hunspell_en_US"
fi

if [ -n "$install_gf" ]; then
    mkdir -p ~/.config
    ln -sv "$(pwd)/.config/gf2_config.ini" ~/.config/gf2_config.ini
fi

if [ -n "$install_ghostty" ]; then
    mkdir -p ~/.config/ghostty
    ln -sv "$(pwd)/.config/ghostty/config" ~/.config/ghostty/config
fi

if [ -n "$install_git" ]; then
    ln -sv "$(pwd)/.gitconfig" ~/.gitconfig
    ln -sv "$(pwd)/.cvsignore" ~/.cvsignore
fi

# Most of this block was written by Claude Opus 5.5.
if [[ -n $install_git_diff_highlight ]]; then
    if ! command -v git >/dev/null; then
        echo "git isn't installed; skipping installation of diff-highlight"
    else
        dest=/usr/local/bin/diff-highlight
        prebuilt=/usr/share/git-core/contrib/diff-highlight   # Fedora and similar: ready to run
        src_dir=/usr/share/doc/git/contrib/diff-highlight     # Debian/Ubuntu: source + Makefile

        if [[ -x $prebuilt ]]; then
            # Fedora-style: just link to the packaged executable.
            if [[ -L $dest && $(readlink -- "$dest") == "$prebuilt" ]]; then
                echo "diff-highlight is already linked at $dest."
            else
                echo "Linking $prebuilt to $dest (needs root)."
                sudo ln -sfnv -- "$prebuilt" "$dest"
            fi

        elif [[ -f $src_dir/Makefile ]]; then
            # Debian-style: build a private copy so apt upgrades can't break it.
            if [[ -f $dest && ! -L $dest && -x $dest ]]; then
                echo "diff-highlight is already installed at $dest."
            elif ! command -v make >/dev/null; then
                echo "make isn't installed, so diff-highlight can't be built (try: sudo apt install make)."
            else
                build_dir=$(mktemp -d)
                cp -r -- "$src_dir/." "$build_dir"

                if make -B -C "$build_dir"; then
                    echo "Installing diff-highlight to $dest (needs root)."
                    # Remove an old symlink so we replace the link, not the file it points to.
                    [[ -L $dest ]] && sudo rm -f -- "$dest"
                    sudo install -m 755 -- "$build_dir/diff-highlight" "$dest"
                else
                    echo "Building diff-highlight failed; not installing it."
                fi

                rm -rf -- "$build_dir"
            fi

        else
            echo "Couldn't find diff-highlight in $prebuilt or its source in $src_dir; skipping."
        fi
    fi
fi

if [ -n "$install_kitty" ]; then
    mkdir -p ~/.config/kitty/themes
    ln -sv "$(pwd)/.config/kitty/kitty.conf" ~/.config/kitty/kitty.conf
    ln -sv "$(pwd)/.config/kitty/themes/issa-solarized-light.conf" ~/.config/kitty/themes/issa-solarized-light.conf
    kitty_bash_line="[ -f $(pwd)/bash/kitty.bash ] && source $(pwd)/bash/kitty.bash"
    if grep -q -F "$kitty_bash_line" ~/.bashrc; then
        echo "kitty.bash found in bashrc; not doing anything"
    else
        echo "kitty.bash not found in bashrc; adding line to source it"
        echo "$kitty_bash_line" >> ~/.bashrc
    fi
fi

if [ -n "$install_lazygit" ]; then
    mkdir -p ~/.config/lazygit
    ln -sv "$(pwd)/.config/lazygit/config.yml" ~/.config/lazygit/config.yml
fi

if [ -n "$install_local_bin" ]; then
    binline="path_prepend $(pwd)/.local/bin"
    if ! (grep -q -F "$binline" ~/.bashrc); then
        echo "$binline" >> ~/.bashrc
    fi
fi

if [ -n "$install_mocp" ]; then
    mkdir -p ~/.moc/themes
    ln -sv "$(pwd)/.moc/config" ~/.moc/config
    ln -sv "$(pwd)/.moc/themes/my_theme" ~/.moc/themes/my_theme
fi

if [ -n "$install_neovim" ]; then
    config_home=${XDG_CONFIG_HOME:=$HOME/.config}
    mkdir -p "$config_home"/nvim
    ln -sv "$(pwd)/.config/nvim/init.vim" "$config_home"/nvim/init.vim
fi

if [ -n "$install_newsboat" ]; then
    mkdir -p ~/.newsboat
    ln -sv "$(pwd)/.newsboat/config" ~/.newsboat/config
fi

if [ -n "$install_proselint" ]; then
    config_home=${XDG_CONFIG_HOME:=$HOME/.config}
    mkdir -p "$config_home/proselint"
    ln -sv "$(pwd)/.config/proselint/config.json" "$config_home/proselint/config.json"
fi

if [ -n "$install_tmux" ]; then
    ln -sv "$(pwd)/.tmux.conf" ~/.tmux.conf
fi

if [ -n "$install_vim" ]; then
    mkdir -p ~/.vim/spell
    ln -sv "$(pwd)/.vimrc" ~/.vimrc
fi

if [ -n "$install_vim_characterize" ]; then
    mkdir -p ~/.vim/pack/tpope/start/characterize/doc
    mkdir -p ~/.vim/pack/tpope/start/characterize/plugin
    mkdir -p ~/.vim/pack/tpope/start/characterize/autoload
    ln -sv "$(pwd)/.vim/pack/tpope/start/characterize/doc/characterize.txt" ~/.vim/pack/tpope/start/characterize/doc/characterize.txt
    ln -sv "$(pwd)/.vim/pack/tpope/start/characterize/plugin/characterize.vim" ~/.vim/pack/tpope/start/characterize/plugin/characterize.vim
    ln -sv "$(pwd)/.vim/pack/tpope/start/characterize/autoload/characterize.vim" ~/.vim/pack/tpope/start/characterize/autoload/characterize.vim
    vim -u NONE -c "helptags ~/.vim/pack/tpope/start/characterize/doc" -c q
fi

if [ -n "$install_vim_commentary" ]; then
    mkdir -p ~/.vim/pack/tpope/start/commentary/doc
    mkdir -p ~/.vim/pack/tpope/start/commentary/plugin
    ln -sv "$(pwd)/.vim/pack/tpope/start/commentary/doc/commentary.txt" ~/.vim/pack/tpope/start/commentary/doc/commentary.txt
    ln -sv "$(pwd)/.vim/pack/tpope/start/commentary/plugin/commentary.vim" ~/.vim/pack/tpope/start/commentary/plugin/commentary.vim
    vim -u NONE -c "helptags ~/.vim/pack/tpope/start/commentary/doc" -c q
fi

if [ -n "$install_vim_sleuth" ]; then
    mkdir -p ~/.vim/pack/tpope/start/sleuth/doc
    mkdir -p ~/.vim/pack/tpope/start/sleuth/plugin
    ln -sv "$(pwd)/.vim/pack/tpope/start/sleuth/doc/sleuth.txt" ~/.vim/pack/tpope/start/sleuth/doc/sleuth.txt
    ln -sv "$(pwd)/.vim/pack/tpope/start/sleuth/plugin/sleuth.vim" ~/.vim/pack/tpope/start/sleuth/plugin/sleuth.vim
    vim -u NONE -c "helptags ~/.vim/pack/tpope/start/sleuth/doc" -c q
fi
