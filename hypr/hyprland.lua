-- =============================================================================
-- Hyprland config — migrated from hyprland.conf to the Lua API (Hyprland 0.55+)
-- =============================================================================

-- ---------------------------
-- Monitors
-- ---------------------------
hl.monitor({ output = "DP-1", mode = "preferred", position = "auto", scale = "1" })
hl.monitor({ output = "HDMI-A-1", mode = "preferred", position = "-2560x560", scale = "1", disabled = true })  -- off by default; monitor-control enables it

-- ---------------------------
-- hyprexpo plugin (overview)
-- ---------------------------
-- Applied only when the hyprexpo plugin is loaded (via hyprpm or hl.plugin.load),
-- otherwise these keys would be reported as unknown config keys.
if hl.plugin.hyprexpo then
    hl.config({
        plugin = {
            hyprexpo = {
                columns = 2,
                gap_size = 20,
                bg_col = "rgb(161411)",
                workspace_method = "center current",
            },
        },
    })
end

-- ---------------------------
-- hyprbars plugin (title bars for floating windows)
-- ---------------------------
-- One-time install:  hyprpm update && hyprpm add https://github.com/hyprwm/hyprland-plugins && hyprpm enable hyprbars
if hl.plugin.hyprbars then
    hl.config({
        plugin = {
            hyprbars = {
                bar_height = 30,
                bar_color = "rgba(161411ff)",
                col = { text = "rgba(f3efe5ff)" },
                bar_text_size = 16,
                bar_text_font = "Ubuntu Nerd Font",
                bar_text_align = "left",
                bar_buttons_alignment = "right",
                bar_padding = 8,
                bar_button_padding = 5,
                bar_precedence_over_border = true,
            },
        },
    })

    -- Buttons (added right-to-left)
    hl.plugin.hyprbars.add_button({  -- close
        bg_color = "rgba(ff3d00ff)",
        fg_color = "rgba(ffffffff)",
        size = 16,
        icon = "󰅖",
        action = [[hyprctl dispatch 'hl.dsp.window.close()']],
    })
    hl.plugin.hyprbars.add_button({  -- toggle floating
        bg_color = "rgba(00000000)",
        fg_color = "rgba(f3efe5ff)",
        size = 16,
        icon = "",
        action = [[hyprctl dispatch 'hl.dsp.window.float({ action = "toggle" })']],
    })

    -- Hide the bar on tiled windows so only floating windows get a title bar.
    -- The float matcher is dynamic: toggling float updates the bar live.
    hl.window_rule({
        name = "hyprbars-floating-only",
        match = { float = false },
        ["hyprbars:no_bar"] = true,
    })
end

-- ---------------------------
-- Programs
-- ---------------------------
local browser      = "firefox"
local emacsclient  = "emacsclient -nc"
local emacs        = "emacs --with-profile doomemacs"
local gmacs        = "emacs --with-profile gmacs"
local fileManager  = "dolphin"
local menu         = "hyprlauncher"
local terminal     = "kitty"
local volumeLower  = "wpctl set-volume @DEFAULT_AUDIO_SINK@ 5%-"
local volumeRaise  = "wpctl set-volume -l 1.5 @DEFAULT_AUDIO_SINK@ 5%+"
local volumeToggle = "wpctl set-mute @DEFAULT_AUDIO_SINK@ toggle"
local lockScreen   = "hyprlock"

-- ---------------------------
-- Environment variables
-- ---------------------------
hl.env("XCURSOR_SIZE", "24")
hl.env("QT_QPA_PLATFORMTHEME", "qt6ct")

-- ---------------------------
-- Autostart
-- ---------------------------
hl.on("hyprland.start", function()
    hl.exec_cmd("quickshell")
    hl.exec_cmd([[sh -lc 'hyprpaper >/tmp/hyprpaper.log 2>&1 & sleep 1; hyprctl hyprpaper wallpaper "DP-1,$HOME/Pictures/wallpapers/digital-abstract-fractals-zw.jpg"; hyprctl hyprpaper wallpaper "HDMI-A-1,$HOME/Pictures/wallpapers/digital-abstract-fractals-zw.jpg"']])
    hl.exec_cmd("hypridle")
    hl.exec_cmd("hyprpm reload -n")
    hl.exec_cmd("systemctl --user start hyprpolkitagent")
    hl.exec_cmd("systemctl --user start dunst")
    hl.exec_cmd("wayvnc")
    hl.exec_cmd("wl-paste --type text  --watch cliphist store")  -- Stores only text data
    hl.exec_cmd("wl-paste --type image --watch cliphist store")  -- Stores only image data
    hl.exec_cmd("dbus-update-activation-environment --systemd WAYLAND_DISPLAY XDG_CURRENT_DESKTOP")
    hl.exec_cmd("hyprlauncher -d")
    hl.exec_cmd("~/.local/bin/monitor-control sync")  -- reconcile portable-monitor state with DDC power
end)

-- Re-sync the portable monitor after a config reload (a reload would otherwise
-- re-enable the HDMI-A-1 output even while the panel is powered off).
hl.on("config.reloaded", function()
    hl.exec_cmd("~/.local/bin/monitor-control sync")
end)

-- ---------------------------
-- Workspaces
-- ---------------------------
hl.workspace_rule({ workspace = "1", monitor = "DP-1", persistent = true })
hl.workspace_rule({ workspace = "2", monitor = "DP-1", persistent = true })
hl.workspace_rule({ workspace = "3", monitor = "DP-1", persistent = true })
hl.workspace_rule({ workspace = "4", monitor = "DP-1", persistent = true })
hl.workspace_rule({ workspace = "name:Status", monitor = "HDMI-A-1", default = true })
hl.workspace_rule({ workspace = "s[true]", gaps_out = 200 })

-- ---------------------------
-- Input
-- ---------------------------
hl.config({
    input = {
        kb_layout = "eu",
        follow_mouse = 1,
        touchpad = { natural_scroll = false },
        sensitivity = 0,
    },
})

-- ---------------------------
-- General
-- ---------------------------
hl.config({
    general = {
        gaps_in = 2,
        gaps_out = { top = 4 },  -- top gap: space between the quickshell bar and tiled windows
        border_size = 3,
        resize_on_border = true,
        col = {
            active_border = { colors = { "rgba(ff3d00ff)", "rgba(ff3d0033)", "rgba(ff3d0033)", "rgba(ff3d0033)", "rgba(ff3d0033)", "rgba(ff3d00ff)" }, angle = 35 },
            inactive_border = "rgba(514b4400)",
        },
        layout = "dwindle",
        allow_tearing = false,
    },
})

-- ---------------------------
-- Cursor
-- ---------------------------
hl.config({ cursor = { inactive_timeout = 3, persistent_warps = true } })

-- ---------------------------
-- Decoration
-- ---------------------------
hl.config({
    decoration = {
        rounding = 1,
        shadow = { enabled = true, range = 12, render_power = 3, color = "rgba(1a1a1aee)" },
        blur = { enabled = true, size = 3, passes = 1 },
        active_opacity = 1,
        inactive_opacity = 1,
        dim_inactive = false,
        dim_strength = 0.2,
        dim_special = 0.5,
    },
})

-- ---------------------------
-- Animations
-- ---------------------------
hl.curve("myBezier", { type = "bezier", points = { {0.05, 0.9}, {0.1, 1.05} } })
hl.animation({ leaf = "windows", enabled = true, speed = 3, bezier = "myBezier" })
hl.animation({ leaf = "windowsOut", enabled = true, speed = 3, bezier = "default", style = "popin 80%" })
hl.animation({ leaf = "border", enabled = true, speed = 3, bezier = "default" })
hl.animation({ leaf = "borderangle", enabled = true, speed = 1, bezier = "default" })
hl.animation({ leaf = "fade", enabled = true, speed = 3, bezier = "default" })
hl.animation({ leaf = "workspaces", enabled = true, speed = 3, bezier = "default" })
hl.animation({ leaf = "specialWorkspace", enabled = true, speed = 5, bezier = "default", style = "fade" })

-- ---------------------------
-- Layouts
-- ---------------------------
hl.config({
    dwindle = {
        preserve_split = true,
        smart_split = true,
    },
    master = {
        allow_small_split = false,
        special_scale_factor = 1,
        new_status = "slave",
        new_on_top = false,
    },
})

-- ---------------------------
-- Misc
-- ---------------------------
hl.config({ misc = { force_default_wallpaper = 0 } })  -- 0 disables the anime default so hyprpaper wallpaper shows everywhere (incl. special workspaces)

-- ---------------------------
-- Per-device config
-- ---------------------------
hl.device({ name = "epic-mouse-v1", sensitivity = -0.5 })

-- ---------------------------
-- Window rules
-- ---------------------------
hl.window_rule({ name = "suppress-maximize-events", match = { class = ".*" }, suppress_event = "maximize" })
hl.window_rule({ name = "signal-workspace", match = { class = "^(Signal)$" }, workspace = "special:magic" })
hl.window_rule({ name = "stayfocused-pinentry", match = { class = "^(pinentry-)" }, stay_focused = true })
hl.window_rule({ name = "float-syncthingtray", match = { class = "(syncthingtray)", title = "(Syncthing Tray)" }, float = true })
hl.window_rule({ name = "float-pip-firefox", match = { class = "(firefox)", title = "(Picture-in-Picture)" }, float = true })
hl.window_rule({ name = "float-owncloud", match = { class = "(desktopclient.owncloud.com.owncloud)", title = "(ownCloud)" }, float = true })
hl.window_rule({ name = "float-zoom", match = { class = "(zoom)", title = "(Zoom Workplace)" }, float = true })
hl.window_rule({ name = "float-calculator", match = { class = "(org.gnome.Calculator)" }, float = true })

-- ---------------------------
-- Keybinds
-- ---------------------------
local mainMod = "SUPER"

-- General
hl.bind(mainMod .. " + CTRL + L", hl.dsp.exec_cmd(lockScreen))
hl.bind(mainMod .. " + V", hl.dsp.exec_cmd("cliphist list | wofi --dmenu | cliphist decode | wl-copy"))
hl.bind(mainMod .. " + SHIFT + C", hl.dsp.window.center())
hl.bind(mainMod .. " + SHIFT + E", hl.dsp.exec_cmd(emacsclient))
hl.bind(mainMod .. " + ALT + E", hl.dsp.exec_cmd(emacs))
hl.bind(mainMod .. " + CTRL + E", hl.dsp.exec_cmd(gmacs))
hl.bind(mainMod .. " + SHIFT + F", hl.dsp.exec_cmd(browser))
hl.bind(mainMod .. " + SHIFT + Q", hl.dsp.exec_cmd("wlogout"))
hl.bind(mainMod .. " + SHIFT + R", hl.dsp.exec_cmd("hyprctl reload"))
hl.bind(mainMod .. " + SHIFT + T", hl.dsp.exec_cmd(terminal))
hl.bind(mainMod .. " + i", hl.dsp.layout("togglesplit"))
hl.bind(mainMod .. " + p", hl.dsp.window.pseudo())
hl.bind(mainMod .. " + q", hl.dsp.window.kill())
hl.bind(mainMod .. " + SPACE", hl.dsp.exec_cmd(menu))
hl.bind(mainMod .. " + u", hl.dsp.window.float({ action = "toggle" }))

-- Window switcher (macOS-style: hold SUPER, tap TAB, release to switch)
hl.bind(mainMod .. " + TAB", hl.dsp.exec_cmd("qs ipc call switcher toggle"))
hl.bind(mainMod .. " + SHIFT + TAB", hl.dsp.exec_cmd("qs ipc call switcher prev"))

-- Split ratio (< and >)
hl.bind(mainMod .. " + SHIFT + code:59", hl.dsp.layout("splitratio -0.1"))
hl.bind(mainMod .. " + SHIFT + code:60", hl.dsp.layout("splitratio 0.1"))

-- Move focus
hl.bind(mainMod .. " + h", hl.dsp.focus({ direction = "l" }))
hl.bind(mainMod .. " + l", hl.dsp.focus({ direction = "r" }))
hl.bind(mainMod .. " + k", hl.dsp.focus({ direction = "u" }))
hl.bind(mainMod .. " + j", hl.dsp.focus({ direction = "d" }))

-- Toggle the portable monitor (DDC/CI + Hyprland output)
hl.bind(mainMod .. " + m", hl.dsp.exec_cmd("~/.local/bin/monitor-control toggle"))

-- Move windows
hl.bind(mainMod .. " + SHIFT + H", hl.dsp.window.move({ direction = "l" }))
hl.bind(mainMod .. " + SHIFT + L", hl.dsp.window.move({ direction = "r" }))
hl.bind(mainMod .. " + SHIFT + K", hl.dsp.window.move({ direction = "u" }))
hl.bind(mainMod .. " + SHIFT + J", hl.dsp.window.move({ direction = "d" }))

-- Preselect next split
hl.bind(mainMod .. " + CTRL + H", hl.dsp.layout("preselect l"))
hl.bind(mainMod .. " + CTRL + L", hl.dsp.layout("preselect r"))
hl.bind(mainMod .. " + CTRL + K", hl.dsp.layout("preselect u"))
hl.bind(mainMod .. " + CTRL + J", hl.dsp.layout("preselect d"))

-- Resize active window
hl.bind(mainMod .. " + ALT + h", hl.dsp.window.resize({ x = -20, y = 0, relative = true }))
hl.bind(mainMod .. " + ALT + l", hl.dsp.window.resize({ x = 20, y = 0, relative = true }))
hl.bind(mainMod .. " + ALT + k", hl.dsp.window.resize({ x = 0, y = -20, relative = true }))
hl.bind(mainMod .. " + ALT + j", hl.dsp.window.resize({ x = 0, y = 20, relative = true }))

-- Switch workspaces
hl.bind(mainMod .. " + ALT + 1", hl.dsp.focus({ workspace = 1 }))
hl.bind(mainMod .. " + ALT + 2", hl.dsp.focus({ workspace = 2 }))
hl.bind(mainMod .. " + ALT + 3", hl.dsp.focus({ workspace = 3 }))
hl.bind(mainMod .. " + ALT + 4", hl.dsp.focus({ workspace = 4 }))

-- Move active window to a workspace
hl.bind(mainMod .. " + SHIFT + 1", hl.dsp.window.move({ workspace = 1 }))
hl.bind(mainMod .. " + SHIFT + 2", hl.dsp.window.move({ workspace = 2 }))
hl.bind(mainMod .. " + SHIFT + 3", hl.dsp.window.move({ workspace = 3 }))
hl.bind(mainMod .. " + SHIFT + 4", hl.dsp.window.move({ workspace = 4 }))

-- Move active window to a workspace silently
hl.bind(mainMod .. " + CTRL + 1", hl.dsp.window.move({ workspace = 1, follow = false }))
hl.bind(mainMod .. " + CTRL + 2", hl.dsp.window.move({ workspace = 2, follow = false }))
hl.bind(mainMod .. " + CTRL + 3", hl.dsp.window.move({ workspace = 3, follow = false }))
hl.bind(mainMod .. " + CTRL + 4", hl.dsp.window.move({ workspace = 4, follow = false }))

-- The portable monitor's named workspace ("Status" on HDMI-A-1). Mirrors the
-- 1-4 scheme above: ALT goes there, SHIFT sends the window and follows, CTRL
-- sends it silently.
hl.bind(mainMod .. " + ALT + 0", hl.dsp.focus({ workspace = "name:Status" }))
hl.bind(mainMod .. " + SHIFT + 0", hl.dsp.window.move({ workspace = "name:Status" }))
hl.bind(mainMod .. " + CTRL + 0", hl.dsp.window.move({ workspace = "name:Status", follow = false }))

-- Swap active workspaces between the current and next monitor
hl.bind(mainMod .. " + SHIFT + D", hl.dsp.workspace.swap_monitors({ monitor1 = "current", monitor2 = "+1" }))

-- Special workspace (scratchpad)
hl.bind(mainMod .. " + S", hl.dsp.workspace.toggle_special("magic"))
hl.bind(mainMod .. " + SHIFT + S", hl.dsp.window.move({ workspace = "special:magic" }))

-- Scroll through existing workspaces
hl.bind(mainMod .. " + mouse_down", hl.dsp.focus({ workspace = "e+1" }))
hl.bind(mainMod .. " + mouse_up", hl.dsp.focus({ workspace = "e-1" }))

-- Move/resize windows with mouse
hl.bind(mainMod .. " + mouse:272", hl.dsp.window.drag(), { mouse = true })
hl.bind(mainMod .. " + mouse:273", hl.dsp.window.resize(), { mouse = true })

-- Media bindings
hl.bind("XF86AudioLowerVolume", hl.dsp.exec_cmd(volumeLower), { repeating = true })
hl.bind("XF86AudioRaiseVolume", hl.dsp.exec_cmd(volumeRaise), { repeating = true })
hl.bind("XF86AudioMute", hl.dsp.exec_cmd(volumeToggle))

-- Brightness
hl.bind("code:232", hl.dsp.exec_cmd("brightnessctl set 10%-"))
hl.bind("code:233", hl.dsp.exec_cmd("brightnessctl set +10%"))

-- Screenshot
hl.bind(mainMod .. " + CTRL + S", hl.dsp.exec_cmd("~/.config/hypr/screenshot.sh"))

-- Dev scratchpad — loaded last, overrides everything above.
-- Edit ~/.config/hypr/overrides.lua directly (not managed by home-manager).
local _, _ = pcall(require, "overrides")
