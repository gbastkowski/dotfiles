{ config, ... }:
let
  home = config.home.homeDirectory;
in
{
  # Qt theming follows the gb-brand design system (assets/tokens.json).
  # qt6ct/qt5ct load the shared gb-brand palette below.
  home.file.".config/qt6ct/colors/gb-brand.conf".source = ./qt/colors/gb-brand.conf;
  home.file.".config/qt5ct/colors/gb-brand.conf".source = ./qt/colors/gb-brand.conf;

  home.file.".config/qt6ct/qt6ct.conf".text = ''
    [Appearance]
    color_scheme_path=${home}/.config/qt6ct/colors/gb-brand.conf
    custom_palette=true
    icon_theme=Papirus
    standard_dialogs=gtk3
    style=Adwaita-Dark

    [Fonts]
    fixed="Iosevka Nerd Font Mono,11,-1,5,400,0,0,0,0,0,0,0,0,0,0,1"
    general="Ubuntu Nerd Font,14,-1,5,400,0,0,0,0,0,0,0,0,0,0,1"

    [Interface]
    activate_item_on_single_click=1
    buttonbox_layout=3
    cursor_flash_time=1200
    dialog_buttons_have_icons=1
    double_click_interval=400
    gui_effects=@Invalid()
    keyboard_scheme=2
    menus_have_icons=true
    show_shortcuts_in_context_menus=true
    stylesheets=@Invalid()
    toolbutton_style=4
    underline_shortcut=1
    wheel_scroll_lines=3
  '';

  home.file.".config/qt5ct/qt5ct.conf".text = ''
    [Appearance]
    color_scheme_path=${home}/.config/qt5ct/colors/gb-brand.conf
    custom_palette=true
    icon_theme=Papirus
    standard_dialogs=gtk3
    style=Fusion

    [Fonts]
    fixed="DejaVu LGC Sans,12,-1,5,50,0,0,0,0,0,Regular"
    general="Ubuntu Nerd Font,12,-1,5,50,0,0,0,0,0,Regular"

    [Interface]
    activate_item_on_single_click=1
    buttonbox_layout=0
    cursor_flash_time=1000
    dialog_buttons_have_icons=1
    double_click_interval=400
    gui_effects=@Invalid()
    keyboard_scheme=2
    menus_have_icons=true
    show_shortcuts_in_context_menus=true
    stylesheets=@Invalid()
    toolbutton_style=4
    underline_shortcut=1
    wheel_scroll_lines=3
  '';
}
