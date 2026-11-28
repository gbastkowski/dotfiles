{ ... }:
{
  # GTK theming follows the gb-brand design system (assets/tokens.json).
  # Dark Adwaita with brand surfaces, green selection, amber attention.
  gtk = {
    enable = true;
    font = {
      name = "Ubuntu Nerd Font";
      size = 11;
    };
    colorScheme = "dark";

    gtk3.extraCss = ''
      /* GB brand — GTK3 (Adwaita) */
      @define-color theme_bg_color #2c2e2b;
      @define-color theme_fg_color #f3efe5;
      @define-color theme_base_color #161411;
      @define-color theme_text_color #f3efe5;
      @define-color theme_selected_bg_color #60d468;
      @define-color theme_selected_fg_color #161411;
      @define-color theme_unfocused_selected_bg_color #62b86a;
      @define-color theme_unfocused_selected_fg_color #161411;
      @define-color borders #514b44;
      @define-color error_color #ed9885;
      @define-color warning_color #f0c674;
      @define-color success_color #62b86a;

      /* Remove dotted lines from GTK 3 applications */
      .undershoot.top, .undershoot.right, .undershoot.bottom, .undershoot.left { background-image: none; }
    '';

    gtk4.extraCss = ''
      /* GB brand — GTK4 (libadwaita + Adwaita) */
      @define-color accent_color #60d468;
      @define-color accent_bg_color #60d468;
      @define-color accent_fg_color #161411;
      @define-color destructive_color #ed9885;
      @define-color destructive_bg_color #c65d4a;
      @define-color destructive_fg_color #fff5f0;
      @define-color success_color #62b86a;
      @define-color warning_color #f0c674;
      @define-color window_bg_color #2c2e2b;
      @define-color window_fg_color #f3efe5;
      @define-color view_bg_color #161411;
      @define-color view_fg_color #f3efe5;
      @define-color headerbar_bg_color #2c2e2b;
      @define-color headerbar_fg_color #f3efe5;
      @define-color card_bg_color #30352e;
      @define-color card_fg_color #f3efe5;
      @define-color popover_bg_color #2c2e2b;
      @define-color popover_fg_color #f3efe5;
      @define-color theme_selected_bg_color #60d468;
      @define-color theme_selected_fg_color #161411;
    '';
  };
}
