#!/usr/bin/env bash
# create symlinks for public dotfiles from ~/dotfiles
# Do NOT run as root, as this will cause the $HOME variable to default
# to '/root' instead of ~/username and cause $USER to become 'root'
# instead of local user.
#
# Encrypted dotfiles (SSH keys, gitconfig, authinfo, etc.) are managed
# separately by create_symlinks_enc.sh in the dotfiles-enc repo.
#
# Last updated: Fri 25 Dec 2026

set -euo pipefail

DOTFILES="$HOME/dotfiles"

# =========================================================================
# Utility functions
# =========================================================================

create_sym()
{
  # Create a symlink from $1 (link path) -> $2 (target file)
  # - If $1 already points to $2, skip
  # - If $1 exists but points elsewhere or is a non-symlink path,
  #   back it up as $1.old
  #   (or $1.old.<timestamp> if a previous backup exists)
  # - If parent dir of $1 doesn't exist, create it
  # - If parent dir of $1 exists but is not writable (e.g. root-owned
  #   /etc), skip instead of aborting the script
  #
  # USAGE: create_sym <link_path> <target_path>

  local LINK="$1"
  local TARGET="$2"
  local LINKDIR
  LINKDIR=$(dirname "$LINK")

  if [[ -d "$LINKDIR" && ! -w "$LINKDIR" ]]; then
    printf "[skip] %s: %s is not writable\n" \
           "$LINK" "$LINKDIR"
    return 0
  fi

  if [[ -L "$LINK" ]]; then
    local CURRENT_TARGET
    CURRENT_TARGET=$(readlink "$LINK")
    if [[ "$CURRENT_TARGET" = "$TARGET" ]]; then
      printf "[skip] %s already points to %s\n" "$LINK" "$TARGET"
      return 0
    fi
  fi

  if [[ -e "$LINK" || -L "$LINK" ]]; then
    local BACKUP="${LINK}.old"
    if [[ -e "$BACKUP" || -L "$BACKUP" ]]; then
      local STAMP
      STAMP=$(date +%Y%m%d%H%M%S)
      BACKUP="${LINK}.old.${STAMP}"
      local N=1
      while [[ -e "$BACKUP" || -L "$BACKUP" ]]; do
        BACKUP="${LINK}.old.${STAMP}.${N}"
        N=$((N + 1))
      done
    fi
    mv -f "$LINK" "$BACKUP"
    printf "[backup] %s -> %s\n" "$LINK" "$BACKUP"
  fi

  if [[ ! -d "$LINKDIR" ]]; then
    mkdir -p "$LINKDIR"
  fi

  ln -s "$TARGET" "$LINK"
  printf "[link]  %s -> %s\n" "$LINK" "$TARGET"
}


remove_broken_sym()
{
  # Remove broken symlinks at the given path
  local LINK="$1"
  if [[ -L "$LINK" && ! -e "$LINK" ]]; then
    rm -f "$LINK"
    printf "[rm]    %s (broken symlink)\n" "$LINK"
  fi
}


# =========================================================================
# Pre-flight checks
# =========================================================================

if [[ "$USER" = "root" ]]; then
  printf "This script must not be executed as root.\n" >&2
  exit 1
fi

if [[ ! -d "$DOTFILES" ]]; then
  printf "$HOME/dotfiles directory not found at %s\n" "$DOTFILES" >&2
  exit 1
fi

HOSTNAME=$(hostname -s 2>/dev/null || hostname)
printf "=== Creating symlinks for public dotfiles ===\n"
printf "Hostname: %s\n" "$HOSTNAME"
printf "Dotfiles:  %s\n\n" "$DOTFILES"


# =========================================================================
# Shared base symlinks (all platforms)
# =========================================================================

printf "\n--- Shared base symlinks ---\n"

# Home directory dotfiles
create_sym "$HOME/.vimrc"           "$DOTFILES/vimrc"
create_sym "$HOME/.screenrc"        "$DOTFILES/screenrc"
create_sym "$HOME/.shellcheckrc"    "$DOTFILES/shellcheckrc"
create_sym "$HOME/.npmrc"           "$DOTFILES/npmrc"

# Ghostty (platform-specific configuration)
case "$(uname -s)" in
  Linux)
    create_sym "$HOME/.config/ghostty/config" "$DOTFILES/ghostty.config.linux"
    ;;
  Darwin)
    create_sym "$HOME/.config/ghostty/config" "$DOTFILES/ghostty.config"
    ;;
esac

# Vim syntax ftplugins
mkdir -p "$HOME/.vim/after/ftplugin"
create_sym "$HOME/.vim/after/ftplugin/yaml.vim" "$DOTFILES/vim/yaml.vim"
create_sym "$HOME/.vim/after/ftplugin/sh.vim"   "$DOTFILES/vim/sh.vim"

# XDG mime/applications
create_sym "$HOME/.config/mimeapps.list" \
           "$DOTFILES/xdg-mime/mimeapps.list"
mkdir -p "$HOME/.local/share/applications"
create_sym "$HOME/.local/share/applications/org-protocol.desktop" \
           "$DOTFILES/xdg-mime/org-protocol.desktop"
create_sym "$HOME/.local/share/applications/emacsclient.desktop" \
           "$DOTFILES/xdg-mime/emacsclient.desktop"

# Vim tmp dir
if [[ ! -d "$HOME/tmp" ]]; then
  mkdir "$HOME/tmp"
fi


# =========================================================================
# Per-hostname symlinks
# =========================================================================

printf "\n--- Per-hostname symlinks (%s) ---\n" "$HOSTNAME"

case "$HOSTNAME" in

  # -----------------------------------------------------------------------
  # Asahi Linux on MacBook Air M2
  # -----------------------------------------------------------------------
  jundora-macbookair)
    # Bash
    create_sym "$HOME/.bashrc"         "$DOTFILES/bash/bashrc_asahi"
    create_sym "$HOME/.bash_profile"   "$DOTFILES/bash/bash_profile_asahi_macbook_air_m2"
    create_sym "$HOME/.bash_aliases"   "$DOTFILES/bash/bash_aliases_asahi"
    create_sym "$HOME/.bash_aliases_macbookair" "$DOTFILES/bash/bash_aliases_macbookair"

    # Emacs
    create_sym "$HOME/.emacs"          "$DOTFILES/emacs/emacs_asahi"
    mkdir -p "$HOME/.emacs.d"
    create_sym "$HOME/.emacs.d/early-init.el" "$DOTFILES/emacs/emacs.d/asahi_early-init.el"
    create_sym "$HOME/.emacs.d/init-notmuch.el" "$DOTFILES/emacs/emacs.d/init-notmuch.el"
    create_sym "$HOME/.emacs.d/init-org.el"   "$DOTFILES/emacs/emacs.d/init-org.el"
    create_sym "$HOME/.emacs.d/init-projectile.el" "$DOTFILES/emacs/emacs.d/init-projectile.el"
    create_sym "$HOME/.emacs.d/init-ui.el"    "$DOTFILES/emacs/emacs.d/init-ui.el"
    create_sym "$HOME/.emacs.d/init-yasnippet.el" "$DOTFILES/emacs/emacs.d/init-yasnippet.el"
    create_sym "$HOME/.emacs.d/snippets"          "$DOTFILES/emacs/emacs.d/snippets"

    # Mail
    create_sym "$HOME/.local/bin/notmuch-remote" "$DOTFILES/bin/notmuch-remote"

    # Tmux
    create_sym "$HOME/.tmux.conf"      "$DOTFILES/tmux/tmux-argo.conf"

    # Sway (Wayland)
    mkdir -p "$HOME/.config/sway"
    create_sym "$HOME/.config/sway/config" \
               "$DOTFILES/sway/sway_config_asahi_mba-m2"

    # Waybar
    mkdir -p "$HOME/.config/waybar"
    create_sym "$HOME/.config/waybar/config"    "$DOTFILES/waybar/waybar_config_asahi"
    create_sym "$HOME/.config/waybar/style.css"  "$DOTFILES/waybar/style_asahi.css"

    # Terminals
    mkdir -p "$HOME/.config/alacritty"
    create_sym "$HOME/.config/alacritty/alacritty.toml" "$DOTFILES/alacritty.toml"

    # Starship prompt
    create_sym "$HOME/.config/starship.toml"     "$DOTFILES/starship_macbookair.toml"

    # Fastfetch
    mkdir -p "$HOME/.config/fastfetch"
    create_sym "$HOME/.config/fastfetch/config.jsonc" "$DOTFILES/fastfetch-config.jsonc"

    # Swappy (screenshot editor)
    mkdir -p "$HOME/.config/swappy"
    create_sym "$HOME/.config/swappy/config"    "$DOTFILES/swappy_config"

    # bin-pkg config
    mkdir -p "$HOME/.config/bin"
    create_sym "$HOME/.config/bin/config.json"  "$DOTFILES/bin-pkg/mbair-asahi-config.json"

    # Rex multiplexer (server keybindings; GUI client is Rex Rune for now)
    mkdir -p "$HOME/.config/rex"
    create_sym "$HOME/.config/rex/init.lua" "$DOTFILES/rex/init.lua"

    # GemRB (Baldur's Gate Trilogy). GemRB rewrites gem-baldur.ini through
    # the symlink when it saves options, so quit the game before editing it.
    create_sym "$HOME/.config/gemrb/gemrb.cfg" "$DOTFILES/gemrb/gemrb_asahi.cfg"
    if [[ -d "$HOME/games/bgt/package/game" ]]; then
      create_sym "$HOME/games/bgt/package/game/gem-baldur.ini" \
                 "$DOTFILES/gemrb/gem-baldur.ini"
    fi
    ;;

  # -----------------------------------------------------------------------
  # Argo / Argonaut (same Fedora x86_64 headless server)
  # -----------------------------------------------------------------------
  argo|argonaut)
    # Bash
    create_sym "$HOME/.bashrc"         "$DOTFILES/bash/bashrc_argo"
    create_sym "$HOME/.bash_profile"   "$DOTFILES/bash/bash_profile_argonaut"
    create_sym "$HOME/.bash_aliases"   "$DOTFILES/bash/bash_aliases_argo"

    # Emacs
    create_sym "$HOME/.emacs"          "$DOTFILES/emacs/emacs_argo"
    mkdir -p "$HOME/.emacs.d"
    create_sym "$HOME/.emacs.d/early-init.el" "$DOTFILES/emacs/emacs.d/asahi_early-init.el"
    create_sym "$HOME/.emacs.d/init-notmuch.el" "$DOTFILES/emacs/emacs.d/init-notmuch.el"
    create_sym "$HOME/.emacs.d/init-org.el"   "$DOTFILES/emacs/emacs.d/init-org.el"
    create_sym "$HOME/.emacs.d/init-projectile.el" "$DOTFILES/emacs/emacs.d/init-projectile.el"
    create_sym "$HOME/.emacs.d/init-ui.el"    "$DOTFILES/emacs/emacs.d/init-ui.el"
    create_sym "$HOME/.emacs.d/init-yasnippet.el" "$DOTFILES/emacs/emacs.d/init-yasnippet.el"
    create_sym "$HOME/.emacs.d/snippets"          "$DOTFILES/emacs/emacs.d/snippets"

    # Mail
    create_sym "$HOME/.local/bin/notmuch-remote" "$DOTFILES/bin/notmuch-remote"

    # Tmux
    create_sym "$HOME/.tmux.conf"      "$DOTFILES/tmux/tmux-argo.conf"
    ;;

  # -----------------------------------------------------------------------
  # Ubuntu OCI (Oracle Cloud Infrastructure)
  # -----------------------------------------------------------------------
  pj-arm64-ampere|ubuntu-oci|ubuntu_oci)
    # Bash
    create_sym "$HOME/.bashrc"         "$DOTFILES/bash/bashrc_ubuntu_oci"
    create_sym "$HOME/.bash_profile"   "$DOTFILES/bash/bash_profile_ubuntu_oci"
    create_sym "$HOME/.bash_aliases"   "$DOTFILES/bash/bash_aliases_ubuntu_oci"

    # Emacs
    create_sym "$HOME/.emacs"          "$DOTFILES/emacs/emacs_ubuntu_oci"

    # Gmail archive
    create_sym "$HOME/.local/bin/gmail-archive" "$DOTFILES/bin/gmail-archive"
    create_sym "$HOME/.config/systemd/user/gmail-archive-sync.service" \
               "$DOTFILES/systemd/user/gmail-archive-sync.service"
    create_sym "$HOME/.config/systemd/user/gmail-archive-sync.timer" \
               "$DOTFILES/systemd/user/gmail-archive-sync.timer"
    create_sym "$HOME/.config/systemd/user/gmail-notmuch-backup.service" \
               "$DOTFILES/systemd/user/gmail-notmuch-backup.service"
    create_sym "$HOME/.config/systemd/user/gmail-notmuch-backup.timer" \
               "$DOTFILES/systemd/user/gmail-notmuch-backup.timer"
    create_sym "$HOME/.config/systemd/user/gmail-archive-purge.service" \
               "$DOTFILES/systemd/user/gmail-archive-purge.service"
    create_sym "$HOME/.config/systemd/user/gmail-archive-purge.timer" \
               "$DOTFILES/systemd/user/gmail-archive-purge.timer"
    ;;

  # -----------------------------------------------------------------------
  # Raspberry Pi (Fedora aarch64)
  # -----------------------------------------------------------------------
  fedora-pi|rpi3b)
    # Bash
    create_sym "$HOME/.bashrc"         "$DOTFILES/bash/bashrc_fedora_pi"
    create_sym "$HOME/.bash_profile"   "$DOTFILES/bash/bash_profile_fedora_pi"
    create_sym "$HOME/.bash_aliases"   "$DOTFILES/bash/bash_aliases_fedora_pi"

    # Emacs
    create_sym "$HOME/.emacs"          "$DOTFILES/emacs/emacs_fedora"

    # Tmux
    create_sym "$HOME/.tmux.conf"      "$DOTFILES/tmux/tmux-rpi.conf"
    ;;

  # -----------------------------------------------------------------------
  # k3s node
  # -----------------------------------------------------------------------
  k3s)
    # Bash
    create_sym "$HOME/.bashrc"         "$DOTFILES/bash/bashrc_k3s"
    create_sym "$HOME/.bash_aliases"   "$DOTFILES/bash/bash_aliases_k3s"
    ;;

  # -----------------------------------------------------------------------
  # WSL (Windows Subsystem for Linux)
  # -----------------------------------------------------------------------
  wsl*)
    # Bash
    create_sym "$HOME/.bashrc"         "$DOTFILES/bash/bashrc_ubuntu_wsl"
    create_sym "$HOME/.bash_aliases"   "$DOTFILES/bash/bash_aliases_wsl"

    # Emacs
    create_sym "$HOME/.emacs"          "$DOTFILES/emacs/emacs_wsl"
    ;;

  # -----------------------------------------------------------------------
  # Termux (Android)
  # -----------------------------------------------------------------------
  localhost|termux)
    create_sym "$HOME/.bashrc"         "$DOTFILES/bash/bashrc_termux_poco_x3"

    # Tmux
    create_sym "$HOME/.tmux.conf"      "$DOTFILES/tmux/tmux-termux.conf"
    ;;

  # -----------------------------------------------------------------------
  # macOS (detected by uname, not hostname)
  # -----------------------------------------------------------------------
  *)
    if [[ "$(uname -s)" = "Darwin" ]]; then
      # Bash
      create_sym "$HOME/.bashrc"       "$DOTFILES/macOS/bashrc_mac"
      create_sym "$HOME/.bash_profile" "$DOTFILES/macOS/bash_profile_mac"
      create_sym "$HOME/.bash_aliases" "$DOTFILES/macOS/bash_aliases_mac"

      # Emacs
      create_sym "$HOME/.emacs"        "$DOTFILES/emacs/emacs_mac"
      mkdir -p "$HOME/.emacs.d"
      create_sym "$HOME/.emacs.d/early-init.el"     "$DOTFILES/emacs/emacs.d/asahi_early-init.el"
      create_sym "$HOME/.emacs.d/init-notmuch.el"   "$DOTFILES/emacs/emacs.d/init-notmuch.el"
      create_sym "$HOME/.emacs.d/init-org.el"       "$DOTFILES/emacs/emacs.d/init-org-macos.el"
      create_sym "$HOME/.emacs.d/init-projectile.el" "$DOTFILES/emacs/emacs.d/init-projectile.el"
      create_sym "$HOME/.emacs.d/init-ui-macos.el"  "$DOTFILES/emacs/emacs.d/init-ui-macos.el"
      create_sym "$HOME/.emacs.d/init-yasnippet.el" "$DOTFILES/emacs/emacs.d/init-yasnippet.el"
      create_sym "$HOME/.emacs.d/snippets"          "$DOTFILES/emacs/emacs.d/snippets"

      # Mail
      create_sym "$HOME/.local/bin/notmuch-remote" "$DOTFILES/bin/notmuch-remote"

      # Tmux
      create_sym "$HOME/.tmux.conf"    "$DOTFILES/tmux/tmux-macos.conf"

      # Rex multiplexer
      mkdir -p "$HOME/.config/rex"
      create_sym "$HOME/.config/rex/init.lua" "$DOTFILES/rex/init.lua"
      defaults write com.superlogical.rex "Workspace.terminalFontName" -string "Monofur Nerd Font Mono"
      defaults write com.superlogical.rex "Workspace.terminalFontPointSize" -float 16
      defaults write com.superlogical.rex "Workspace.terminalCursorStyle" -string "block"
      defaults write com.superlogical.rex "Workspace.terminalCursorBlinkIntervalMilliseconds" -int 0
      defaults write com.superlogical.rex "Workspace.terminalOptionKeyBehavior" -string "leftActsAsAlt"
      defaults write com.superlogical.rex "Workspace.appearance" -string "dark"
      defaults write com.superlogical.rex "Workspace.darkThemeID" -string "custom-ghostty-dark"
      defaults write com.superlogical.rex "Workspace.darkUsesExtendedThemePalette" -bool false

      # WezTerm
      create_sym "$HOME/.wezterm.lua"   "$DOTFILES/macOS/wezterm-mac.lua"

      # AeroSpace
      create_sym "$HOME/.aerospace.toml" "$DOTFILES/macOS/aerospace.toml"

      # vim
      create_sym "$HOME/.vimrc" "$DOTFILES/macOS/vimrc_mac"

      # Starship prompt
      create_sym "$HOME/.config/starship.toml" "$DOTFILES/starship_macbookpro.toml"
    else
      printf "[warn] Unknown hostname '%s':  no per-host symlinks configured.\n" "$HOSTNAME"
      printf "       Add a case block for this host in create_symlinks.sh\n"
    fi
    ;;
esac


# =========================================================================
# Conditional app symlinks (only if the app is installed)
# =========================================================================

printf "\n--- Conditional app symlinks ---\n"

# Irssi
if command -v irssi &>/dev/null; then
  mkdir -p "$HOME/.irssi"
  if [[ -f "$DOTFILES/irssi-config" ]]; then
    create_sym "$HOME/.irssi/config" "$DOTFILES/irssi-config"
  elif [[ -f /etc/redhat-release && -f "$DOTFILES/irssi-config.fedora" ]]; then
    create_sym "$HOME/.irssi/config" "$DOTFILES/irssi-config.fedora"
  elif [[ -f "$DOTFILES/irssi-config-ubuntu" ]]; then
    create_sym "$HOME/.irssi/config" "$DOTFILES/irssi-config-ubuntu"
  fi
fi

# CMUS
if command -v cmus &>/dev/null && [[ -f "$DOTFILES/cmus_libpl" ]]; then
  mkdir -p "$HOME/.config/cmus"
  create_sym "$HOME/.config/cmus/lib.pl" "$DOTFILES/cmus_libpl"
fi

# Quod Libet
if command -v quodlibet &>/dev/null && [[ -f "$DOTFILES/quod_stations" ]]; then
  create_sym "$HOME/.quodlibet/stations" "$DOTFILES/quod_stations"
fi

# Terminator
if command -v terminator &>/dev/null && [[ -f "$DOTFILES/terminator" ]]; then
  mkdir -p "$HOME/.config/terminator"
  create_sym "$HOME/.config/terminator/config" "$DOTFILES/terminator"
fi

# lxterminal
if command -v lxterminal &>/dev/null && [[ -f "$DOTFILES/lxterminal" ]]; then
  mkdir -p "$HOME/.config/lxterminal"
  create_sym "$HOME/.config/lxterminal/lxterminal.conf" "$DOTFILES/lxterminal"
fi

# MAME
if command -v sdlmame &>/dev/null && [[ -f "$DOTFILES/mame.ini" ]]; then
  mkdir -p "$HOME/.mame/ini"
  create_sym "$HOME/.mame/ini/mame.ini" "$DOTFILES/mame.ini"
fi

# Midnight Commander
if command -v mc &>/dev/null && [[ -f "$DOTFILES/mc.ini" ]]; then
  mkdir -p "$HOME/.config/mc"
  create_sym "$HOME/.config/mc/ini" "$DOTFILES/mc.ini"
  mkdir -p "$HOME/.local/share/mc/skins"
  MC_SKIN="$HOME/Documents/local_build/midnight-commander/skins/dracula256.ini"
  if [[ -f "$MC_SKIN" ]]; then
    create_sym "$HOME/.local/share/mc/skins/dracula256.ini" "$MC_SKIN"
  fi
fi

# Lynx
if command -v lynx &>/dev/null && [[ -f "$DOTFILES/.lynxrc" ]]; then
  create_sym "$HOME/.lynxrc" "$DOTFILES/.lynxrc"
fi

# Rex server systemd user drop-in (Linux hosts with rex installed)
if [[ "$(uname -s)" = "Linux" ]] && command -v rex &>/dev/null; then
  create_sym "$HOME/.config/systemd/user/rex.service.d/override.conf" \
             "$DOTFILES/rex/rex.service.d/override.conf"
fi

# Amp system plugins (macOS and Linux hosts with amp installed). Amp loads
# ~/.config/amp/plugins/*.ts with Bun, which resolves the symlink, so
# rex-doorbell still finds listen.lua beside its real index.ts. Do not also
# install it as a project plugin (<workspace>/.amp/plugins/): loaded twice,
# it registers rex_doorbell_arm twice.
case "$(uname -s)" in
  Darwin|Linux)
    # The Amp installer puts amp in ~/.local/bin, which a non-login shell
    # may not have on PATH yet.
    if { command -v amp &>/dev/null || [[ -x "$HOME/.local/bin/amp" ]]; } &&
       [[ -f "$DOTFILES/amp/plugins/rex-doorbell/index.ts" ]]; then
      create_sym "$HOME/.config/amp/plugins/rex-doorbell.ts" \
                 "$DOTFILES/amp/plugins/rex-doorbell/index.ts"
    fi
    ;;
esac

# Pi global extensions (macOS and Linux hosts with Pi installed). Pi loads
# ~/.pi/agent/extensions/*.ts with jiti, which resolves the symlink, so the
# rex-doorbell Pi adapter still finds core.ts and listen.lua beside pi.ts.
# Link pi.ts, never index.ts: the Amp adapter does not load in Pi. Do not
# also install it as a project extension (<workspace>/.pi/extensions/).
case "$(uname -s)" in
  Darwin|Linux)
    # pi is often installed under fnm, which a non-login shell may not have
    # on PATH, so an existing ~/.pi/agent also counts.
    if { command -v pi &>/dev/null || [[ -d "$HOME/.pi/agent" ]]; } &&
       [[ -f "$DOTFILES/amp/plugins/rex-doorbell/pi.ts" ]]; then
      create_sym "$HOME/.pi/agent/extensions/rex-doorbell.ts" \
                 "$DOTFILES/amp/plugins/rex-doorbell/pi.ts"
    fi
    ;;
esac

# Cursor agent doorbell CLI and Cursor-only skill (macOS and Linux hosts with
# Cursor agent installed). Cursor has no in-process TS extension wake API, so
# it uses native background shell completion (backgroundWorkRegistry) via
# rex-doorbell-watch, sharing core.ts and listen.lua. Link the skill into
# ~/.cursor/skills/ (not ~/.agents/skills/) so Amp and Pi do not load it.
case "$(uname -s)" in
  Darwin|Linux)
    if { command -v agent &>/dev/null || command -v cursor-agent &>/dev/null ||
         [[ -x "$HOME/.local/bin/agent" ]]; } &&
       [[ -x "$DOTFILES/amp/plugins/rex-doorbell/rex-doorbell-watch" ]]; then
      create_sym "$HOME/.local/bin/rex-doorbell-watch" \
                 "$DOTFILES/amp/plugins/rex-doorbell/rex-doorbell-watch"
      create_sym "$HOME/.cursor/skills/rex-doorbell" \
                 "$DOTFILES/amp/plugins/rex-doorbell/cursor-skill"
    fi
    ;;
esac

# Amp runner systemd user unit (Linux hosts with amp-runner from dotfiles-enc)
if [[ "$(uname -s)" = "Linux" ]] && \
   [[ -x "$HOME/Documents/repos/encrypted/dotfiles-enc/bin/amp-runner" ]]; then
  create_sym "$HOME/.config/systemd/user/amp-runner.service" \
             "$DOTFILES/systemd/user/amp-runner.service"
fi

# macOS applications
if [[ "$(uname -s)" = "Darwin" ]]; then
  # Tailscale.app command-line entry point
  TAILSCALE_APP_BIN="/Applications/Tailscale.app/Contents/MacOS/Tailscale"
  if [[ -x "$TAILSCALE_APP_BIN" ]]; then
    create_sym "$HOME/.local/bin/tailscale" "$TAILSCALE_APP_BIN"
  fi

  # Topgrade
  if command -v topgrade &>/dev/null && [[ -f "$DOTFILES/macOS/topgrade_work_macos.toml" ]]; then
    create_sym "$HOME/.config/topgrade.toml" "$DOTFILES/macOS/topgrade_work_macos.toml"
  fi
fi


# =========================================================================
# System-level symlinks (require elevated permissions)
# =========================================================================

printf "\n--- System-level symlinks (may require sudo) ---\n"
printf "NOTE: Symlinks into directories you cannot write to are skipped.\n"

# Btrfs scrub (Asahi): root-owned copies, not root-run symlinks into this repo.
if [[ "$HOSTNAME" = "jundora-macbookair" ]] && command -v btrfs &>/dev/null; then
  printf "[install] Monthly Btrfs scrub units (requires sudo)\n"
  sudo install -o root -g root -m 0644 \
    "$DOTFILES/systemd/btrfs-scrub.service" \
    "$DOTFILES/systemd/btrfs-scrub.timer" /etc/systemd/system/
  if command -v restorecon &>/dev/null; then
    sudo restorecon /etc/systemd/system/btrfs-scrub.service \
                    /etc/systemd/system/btrfs-scrub.timer
  fi
  sudo systemctl daemon-reload
  sudo systemctl enable --now btrfs-scrub.timer
fi

# Ansible
if command -v ansible &>/dev/null; then
  if [[ -d /etc/ansible ]]; then
    if [[ -f "$DOTFILES/ansible/ansible.cfg" ]]; then
      create_sym "/etc/ansible/ansible.cfg" "$DOTFILES/ansible/ansible.cfg"
    fi
    if [[ -f "$DOTFILES/ansible/hosts" ]]; then
      create_sym "/etc/ansible/hosts" "$DOTFILES/ansible/hosts"
    fi
    if [[ -f "$DOTFILES/ansible/group_vars/ubuntu_base" ]]; then
      mkdir -p /etc/ansible/group_vars/ 2>/dev/null || true
      create_sym "/etc/ansible/group_vars/ubuntu_base" \
                 "$DOTFILES/ansible/group_vars/ubuntu_base"
    fi
  fi
fi

# dnsmasq
if command -v dnsmasq &>/dev/null && [[ -f "$DOTFILES/dnsmasq" ]]; then
  create_sym "/etc/dnsmasq.conf" "$DOTFILES/dnsmasq"
fi

# pacman (Arch Linux)
if command -v pacman &>/dev/null; then
  if [[ -f "$DOTFILES/pacman.conf" ]]; then
    create_sym "/etc/pacman.conf" "$DOTFILES/pacman.conf"
  fi
  if [[ -f "$DOTFILES/pacman_mirrorlist" ]]; then
    create_sym "/etc/pacman.d/mirrorlist" "$DOTFILES/pacman_mirrorlist"
  fi
fi

# bitlbee
if command -v bitlbee &>/dev/null; then
  if [[ -f /etc/redhat-release && -f "$DOTFILES/bitlbee_fedora" ]]; then
    create_sym "/etc/bitlbee/bitlbee.conf" "$DOTFILES/bitlbee_fedora"
  elif [[ -f "$DOTFILES/bitlbee" ]]; then
    create_sym "/etc/bitlbee/bitlbee.conf" "$DOTFILES/bitlbee"
  fi
fi

# vsftpd
if command -v vsftpd &>/dev/null && [[ -f "$DOTFILES/vsftpd.conf" ]]; then
  create_sym "/etc/vsftpd.conf" "$DOTFILES/vsftpd.conf"
fi


# =========================================================================
# Summary
# =========================================================================

printf "\n=== Done ===\n"
printf "Public dotfiles symlinked from %s\n" "$DOTFILES"
printf "Encrypted dotfiles are managed separately by create_symlinks_enc.sh\n"
printf "  in ~/Documents/repos/encrypted/dotfiles-enc/\n"
