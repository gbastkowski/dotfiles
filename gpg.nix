{ pkgs, lib, ... }:
let
  # Pick the pinentry backend at runtime:
  #  - GUI (Qt) when a display is available,
  #  - terminal (curses) otherwise (SSH / headless / raw TTY).
  #
  # gpg-agent's environment is fixed at startup, so this just inspects the display variables it inherited.
  # `grab` + the hyprland `stayfocused-pinentry` windowrule assume the graphical path.
  pinentryProgram = pkgs.writeShellScript "pinentry" ''
    if [ -n "''${WAYLAND_DISPLAY:-}" ] || [ -n "''${DISPLAY:-}" ]; then
      exec ${pkgs.pinentry-qt}/bin/pinentry "$@"
    else
      exec ${pkgs.pinentry-curses}/bin/pinentry "$@"
    fi
  '';

  # Seed gpg-agent's passphrase cache at login with the GitLab SSH key passphrase,
  # read from the GNOME login keyring.
  # 
  # Store it once with:
  #   secret-tool store --label='SSH passphrase: gitlab' \
  #     service ssh-passphrase account gitlab
  # 
  # The keyring auto-unlocks at login via PAM, so this runs non-interactively.
  presetSshKey = pkgs.writeShellScript "gpg-preset-ssh-key" ''
    keygrip="24037899069D1AF3B7E8C55AF71D82C08A71069F"
    for _ in $(seq 1 30); do
      passphrase="$(timeout 5 /usr/bin/secret-tool lookup service ssh-passphrase account gitlab 2>/dev/null || true)"
      if [ -n "$passphrase" ]; then
        printf '%s' "$passphrase" | ${pkgs.gnupg}/bin/gpg-preset-passphrase --preset "$keygrip"
        exit 0
      fi
      sleep 1
    done
    exit 1
  '';
in
{
  services.gpg-agent = {
    enable = true;
    enableSshSupport = true;
    defaultCacheTtl = 86400;
    maxCacheTtl = 86400;
    defaultCacheTtlSsh = 86400;
    maxCacheTtlSsh = 86400;

    # macOS keeps its native prompt; Linux routes through the wrapper above.
    pinentry.package = if pkgs.stdenv.isDarwin then pkgs.pinentry_mac else null;
    extraConfig = if pkgs.stdenv.isDarwin then "" else ''
      pinentry-program ${pinentryProgram}
      allow-preset-passphrase
    '';
  };

  # Login hook: seed gpg-agent's passphrase cache from the login keyring.
  systemd.user.services.gpg-preset-ssh-key = lib.mkIf pkgs.stdenv.isLinux {
    Unit = {
      Description = "Preset GitLab SSH key passphrase into gpg-agent from the login keyring";
      After = [ "gnome-keyring-daemon.service" ];
      Wants = [ "gnome-keyring-daemon.service" ];
    };
    Service = {
      Type = "oneshot";
      ExecStart = "${presetSshKey}";
    };
    Install = {
      WantedBy = [ "default.target" ];
    };
  };
}
