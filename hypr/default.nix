{ config, ... }:
let
  home = config.home.homeDirectory;
in
{
  home.file.".config/hypr/hyprland.lua".source = ./hyprland.lua;
  home.file.".config/hypr/hypridle.conf".source = ./hypridle.conf;
  home.file.".config/hypr/hyprlock.conf".source = ./hyprlock.conf;
  home.file.".config/hypr/hyprpaper.conf".text = ''
    preload = ${home}/Pictures/wallpapers/digital-abstract-fractals-zw.jpg

    wallpaper {
        monitor = DP-1
        path = ${home}/Pictures/wallpapers/digital-abstract-fractals-zw.jpg
    }

    wallpaper {
        monitor = HDMI-A-1
        path = ${home}/Pictures/wallpapers/digital-abstract-fractals-zw.jpg
    }
  '';
  home.file.".config/hypr/screenshot.sh" = { source = ./screenshot.sh; executable = true; };

  # Hermes QuickShell: chromeless Chromium window loading the Hermes WebUI
  # (Open WebUI on smarty, LAN). Launch via wofi/launcher, float via windowrule.
  xdg.desktopEntries.hermes = {
    name = "Hermes";
    comment = "Hermes WebUI (Open WebUI)";
    exec = "chromium --app=http://smarty:3000 --window-size=780,900";
    terminal = false;
    categories = [ "Utility" ];
  };
}
