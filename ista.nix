{ config, inputs, lib, pkgs, ... }:
{
  home.username = "gunnar.bastkowski";
  home.homeDirectory = "/Users/gunnar.bastkowski";

  home.file.".aliases".source = ./home/.aliases;

  home.file.".ista_profile".source = "${inputs.ista-dotfiles}/.ista_profile";
  home.file.".ista_rc".source = "${inputs.ista-dotfiles}/.ista_rc";

  home.sessionVariables = {
    LIBRARY_PATH = "/opt/homebrew/lib/gcc/current:/opt/homebrew/opt/libgccjit/lib/gcc/current:/opt/homebrew/opt/gcc/lib/gcc/current/gcc/aarch64-apple-darwin25/16";

    # This machine is renamed by Jamf, so bin/apply.sh and bin/system-upgrade.sh
    # cannot match on hostname. Declare the identity they should use instead.
    DOTFILES_HOSTNAME = "deess1mac";
  };

  programs.zsh.initContent = ''
    # Homebrew
    if [[ -x /opt/homebrew/bin/brew ]]; then
      brew_env_cache="''${XDG_CACHE_HOME:-$HOME/.cache}/brew-shellenv.zsh"
      mkdir -p "''${brew_env_cache%/*}" 2>/dev/null
      if [[ ! -s $brew_env_cache || /opt/homebrew/bin/brew -nt $brew_env_cache ]]; then
        /opt/homebrew/bin/brew shellenv >| "$brew_env_cache" 2>/dev/null || eval "$(/opt/homebrew/bin/brew shellenv)"
      fi
      [[ -r $brew_env_cache ]] && source "$brew_env_cache"
      path_prepend "/opt/homebrew/bin"
    fi

    # sqlite
    [[ -d /usr/local/opt/sqlite/bin ]] && path_prepend "/usr/local/opt/sqlite/bin"

    # Docker Desktop completions
    if [[ -d /Users/gunnar.bastkowski/.docker/completions ]]; then
      fpath=(/Users/gunnar.bastkowski/.docker/completions $fpath)
    fi

    # ista profile
    [[ -f $HOME/.ista_profile ]] && source "$HOME/.ista_profile"

    # conda
    __conda_setup="$('/Users/gunnar.bastkowski/opt/anaconda3/bin/conda' 'shell.zsh' 'hook' 2>/dev/null)"
    if [ $? -eq 0 ]; then
      eval "$__conda_setup"
    elif [ -f "/Users/gunnar.bastkowski/opt/anaconda3/etc/profile.d/conda.sh" ]; then
      source "/Users/gunnar.bastkowski/opt/anaconda3/etc/profile.d/conda.sh"
    elif [ -d "/Users/gunnar.bastkowski/opt/anaconda3/bin" ]; then
      path_prepend "/Users/gunnar.bastkowski/opt/anaconda3/bin"
    fi
    unset __conda_setup

    # Coursier
    [[ -d "$HOME/Library/Application Support/Coursier/bin" ]] && path_append "$HOME/Library/Application Support/Coursier/bin"
  '';


  # Ista-specific Copilot-only OpenCode config (override common).
  programs.opencode.settings = lib.mkForce (builtins.fromJSON (builtins.readFile ./opencode/opencode-ista.json));
  xdg.configFile."opencode/gcloud-mcp.json".source = ./opencode/gcloud-mcp.json;
  # Applies only to OpenCode sessions under ~/git/ista-express.
  home.file."git/ista-express/opencode.jsonc".source = ./opencode/ista-express.jsonc;

  # Keep the Firebase MCP project independent of the current checkout.
  home.file.".config/opencode/firebase-development/firebase.json".text = "{}";
  home.file.".config/opencode/firebase-development/.firebaserc".text = builtins.toJSON {
    projects.default = "ista-express-development";
  };
  home.file.".omo/omo.jsonc".source = lib.mkForce ./opencode/omo-ista.jsonc;

  # Native's interactive TUI uses settings.json, not model_profile.
  # Merge managed values into writable files, preserving other runtime settings.
  home.activation.omoNativeSettings =
    lib.hm.dag.entryAfter [ "writeBoundary" ] ''
      run ${pkgs.python3}/bin/python3 ${./opencode/configure-native.py} \
        "''${OMO_CODING_AGENT_DIR:-$HOME/.omo/agent}"
      run ${pkgs.python3}/bin/python3 ${./opencode/configure-native.py} mcp \
        "''${OMO_CODING_AGENT_DIR:-$HOME/.omo/agent}" \
        ${lib.escapeShellArg (builtins.toJSON { inherit (config.programs.mcp.servers) miro; })}
    '';

  # Miro's hosted MCP server (OAuth sign-in), for OpenCode and OmO on this host only.
  programs.mcp.servers.miro.url = "https://mcp.miro.com/";
}
