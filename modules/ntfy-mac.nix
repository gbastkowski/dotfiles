{ config, lib, pkgs, ... }:
let
  label = "name.bastkowski.ntfy-subscribe";
  topic = "https://smarty.tail24361f.ts.net:8447/hermes-alerts";
  tokenEntry = "ista/ntfy/token";
  passExe = lib.getExe pkgs.pass;
  logs = "${config.home.homeDirectory}/Library/Logs";
  helperPath = "${config.home.homeDirectory}/bin/ntfy-mac-notify";

  notify = pkgs.writeShellScript "ntfy-mac-notify" ''
    log="$HOME/Library/Logs/ntfy-mac-notify.log"
    printf '%s title=%s priority=%s\n' "$(/bin/date +%H:%M:%S)" "''${title:-}" "''${priority:-}" >> "$log"

    url="''${click:-https://smarty.tail24361f.ts.net/}"
    case "''${priority:-3}" in
      4|high)   extra=(-sound Glass) ;;
      5|urgent) extra=(-sound Sosumi) ;;
      *)        extra=() ;;
    esac
    exec ${lib.getExe' pkgs.terminal-notifier "terminal-notifier"} \
      -title "''${title:-ntfy}" -message "''${message:-}" -open "$url" "''${extra[@]}" >> "$log" 2>&1
  '';

  subscribe = pkgs.writeShellScript "ntfy-subscribe" ''
    set -euo pipefail

    log() { printf '%s %s\n' "$(/bin/date '+%Y-%m-%d %H:%M:%S')" "$*"; }

    for ((attempt = 1; attempt <= 10; attempt++)); do
      log "Reading ${tokenEntry} from pass (attempt $attempt/10)"
      if token="$(${passExe} show ${tokenEntry})"; then
        if [[ -n "$token" && "$token" != *[[:space:]]* ]]; then
          log "Token read successfully; starting ntfy subscription"
          exec ${lib.getExe pkgs.ntfy-sh} subscribe --token "$token" ${lib.escapeShellArg topic} \
            ${lib.escapeShellArg (lib.escapeShellArg helperPath)}
        fi
        log "pass entry must contain a single nonempty token without whitespace"
      else
        log "pass could not decrypt the entry (exit $?)"
      fi
      if ((attempt < 10)); then
        /bin/sleep 10
      fi
    done
    log "Giving up reading the token; launchd will retry"
    exit 1
  '';
in
{
  home.packages = with pkgs; [ ntfy-sh terminal-notifier pass gnupg pinentry_mac ];

  home.file."bin/ntfy-mac-notify" = {
    source = notify;
    executable = true;
  };
  home.file."bin/ntfy-subscribe" = {
    source = subscribe;
    executable = true;
  };

  # Check without opening a second pinentry prompt during activation.
  home.activation.checkNtfyToken = lib.hm.dag.entryBetween [ "setupLaunchAgents" ] [ "writeBoundary" ] ''
    if ! PASSWORD_STORE_GPG_OPTS="--batch --pinentry-mode error" \
      run ${passExe} show ${tokenEntry} >/dev/null 2>&1; then
      warnEcho "ntfy: cannot read ${tokenEntry} non-interactively; launchd will retry with GUI pinentry."
    fi
  '';

  launchd.agents.ntfy-subscribe = {
    enable = true;
    config = {
      Label = label;
      ProgramArguments = [ "${subscribe}" ];
      RunAtLoad = true;
      KeepAlive = true;
      StandardOutPath = "${logs}/ntfy-subscribe.log";
      StandardErrorPath = "${logs}/ntfy-subscribe.log";
    };
  };
}
