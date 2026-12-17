{ config, lib, pkgs, ... }:
let
  opencode = "/opt/homebrew/bin/opencode";
  host = "127.0.0.1";
  port = "4096";
  # Read the basic-auth password from pass at start time, then exec the
  # server. A login shell gives pass/gpg-agent the environment they need.
  serveScript = pkgs.writeShellScript "opencode-serve" ''
    if [ -r "$HOME/.private" ]; then
      set -a
      . "$HOME/.private"
      set +a
    fi
    export OPENCODE_SERVER_PASSWORD="$(${pkgs.pass}/bin/pass show private/opencode/server-password)"
    exec ${opencode} serve --hostname ${host} --port ${port}
  '';
in
{
  programs.opencode = {
    enable = true;
    # Keep the existing Homebrew/system installation.
    package = null;
    settings = builtins.fromJSON (builtins.readFile ./opencode.json);
    enableMcpIntegration = true;
  };

  # Home Manager 25.11 still generates config.json; OpenCode uses opencode.json.
  xdg.configFile."opencode/config.json".target = "opencode/opencode.json";

  programs.mcp = {
    enable = true;
    servers = {
      emacs.url = "http://localhost:8765/mcp";
      dotfiles = {
        command = "node";
        args = [ "${config.home.homeDirectory}/git/gbastkowski/dotfiles/mcp/dist/index.js" ];
      };
      latex = {
        command = "npx";
        args = [ "-y" "github:gbastkowski/mcp-latex" ];
      };
      context7 = {
        command = "sh";
        args = [
          "-c"
          "CONTEXT7_API_KEY=\"$(pass show private/context7/api-key)\" exec npx -y @upstash/context7-mcp"
        ];
      };
    };
  };
  home.file.".omo/omo.jsonc".source = ./omo.jsonc;

  # OmO reads its own writable MCP config. Merge only these shared entries.
  home.activation.omoSharedMcp =
    lib.hm.dag.entryAfter [ "writeBoundary" ] ''
      run ${pkgs.python3}/bin/python3 ${./configure-native.py} mcp \
        "''${OMO_CODING_AGENT_DIR:-$HOME/.omo/agent}" \
        ${lib.escapeShellArg (builtins.toJSON { inherit (config.programs.mcp.servers) dotfiles latex; })}
    '';

  # Custom slash commands and agents. These dirs already existed here but were
  # never linked, so opencode only ever saw its built-in commands.
  home.file.".config/opencode/command".source = ./command;
  home.file.".config/opencode/agent".source = ./agent;

  # On-demand opencode server: loaded at login but not started (no RunAtLoad,
  # no KeepAlive). Emacs starts it with `launchctl kickstart`
  # (opencode-client-launchd-label = "org.nix-community.home.opencode-serve"),
  # so the server is owned by launchd and survives Emacs restarts.
  launchd.agents.opencode-serve = {
    enable = true;
    config = {
      ProgramArguments = [ "/bin/sh" "-lc" "${serveScript}" ];
      RunAtLoad = false;
      KeepAlive = false;
      EnvironmentVariables = {
        OPENCODE_EXPERIMENTAL_LSP_TOOL = "true";
        OPENCODE_EXPERIMENTAL_OXFMT = "true";
        OPENCODE_EXPERIMENTAL_PLAN_MODE = "true";
        OPENCODE_EXPERIMENTAL_FILEWATCHER = "true";
        OPENCODE_EXPERIMENTAL_ICON_DISCOVERY = "true";
      };
      StandardOutPath = "/tmp/opencode-serve.log";
      StandardErrorPath = "/tmp/opencode-serve.err";
    };
  };
}
