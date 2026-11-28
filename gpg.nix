{ pkgs, ... }:
let
  # Pick the pinentry backend at runtime: GUI (Qt) when a display is available,
  # terminal (curses) otherwise (SSH / headless / raw TTY). gpg-agent's
  # environment is fixed at startup, so this just inspects the display variables
  # it inherited. `grab` + the hyprland `stayfocused-pinentry` windowrule assume
  # the graphical path.
  pinentryProgram = pkgs.writeShellScript "pinentry" ''
    if [ -n "''${WAYLAND_DISPLAY:-}" ] || [ -n "''${DISPLAY:-}" ]; then
      exec ${pkgs.pinentry-qt}/bin/pinentry "$@"
    else
      exec ${pkgs.pinentry-curses}/bin/pinentry "$@"
    fi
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
    extraConfig = if pkgs.stdenv.isDarwin then "" else "pinentry-program ${pinentryProgram}";
  };
}
