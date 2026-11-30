-- This is your migrated Hyprland Lua config (from hyprland.conf)
-- Refer to the wiki: https://wiki.hypr.land/Configuring/Start/

-- You can split this into multiple files and require() them (recommended for larger configs)

-- Dracula-SGI is the only skin: SGI 4Dwm geometry with the Dracula palette.
-- The skinned helpers (waybar, rofi, dunst, hyprlock, kitty) read
-- HYPR_THEME. dracula-sgi.lua probes for HyprDwm at load time, so this file
-- is also safe to use unchanged when falling back to stock Hyprland.
local theme = "dracula-sgi"

local function shell_quote(s)
    return "'" .. s:gsub("'", "'\\''") .. "'"
end

local function realpath(path)
    local pipe = io.popen("readlink -f -- " .. shell_quote(path))
    if not pipe then
        return path
    end
    local real = pipe:read("*l")
    pipe:close()
    if real and real ~= "" then
        return real
    end
    return path
end

local home = os.getenv("HOME") or ""
local hyprLua = realpath(home .. "/.config/hypr/hyprland.lua")
local hyprDir = hyprLua:match("^(.*)/[^/]+$") or (home .. "/.config/hypr")
local dotfiles = hyprDir:match("^(.*)/hypr$")
if not dotfiles then
    dotfiles = home .. "/build/machine-build/dotfiles"
    hyprDir = dotfiles .. "/hypr"
end

------------------
---- MONITORS ----
------------------

-- See https://wiki.hypr.land/Configuring/Basics/Monitors/
hl.monitor({
    output   = "",
    mode     = "preferred",
    position = "auto",
    scale    = "auto",
})

hl.monitor({
    output   = "eDP-1",
    mode     = "1920x1080",
    position = "1920x0",
    scale    = 1,
})

-- XWayland fix
hl.config({
    xwayland = {
        force_zero_scaling = true
    }
})
---------------------
---- MY PROGRAMS ----
---------------------

local terminal = "kitty"
local fileManager = "nautilus"
local menu = "rofi -no-config -theme " .. shell_quote(dotfiles .. "/rofi/dracula-sgi.rasi") .. " -show drun"
local lockCmd = "hyprlock -c " .. shell_quote(hyprDir .. "/hyprlock.dracula-sgi.conf")
local dunstCmd = "dunst -conf " .. shell_quote(dotfiles .. "/dunst/dunstrc.dracula-sgi")

-------------------
---- AUTOSTART ----
-------------------

hl.on("hyprland.start", function()
    -- See https://wiki.hypr.land/Configuring/Basics/Autostart/
    hl.exec_cmd("nm-applet")
    hl.exec_cmd("~/bin/launch-waybar.sh || waybar")
    hl.exec_cmd("/usr/lib/polkit-gnome/polkit-gnome-authentication-agent-1")
    hl.exec_cmd("wl-clip-persist --clipboard regular")
    hl.exec_cmd("hypridle")
    hl.exec_cmd(dunstCmd)
    hl.exec_cmd("swaybg -c '#282a36'")

    -- Populate workspaces
    hl.exec_cmd("chromium")
    hl.exec_cmd("element-desktop")
    hl.exec_cmd("~/bin/emacs")
    hl.exec_cmd(terminal)
    hl.exec_cmd("thunderbird")
end)

-------------------------------
---- ENVIRONMENT VARIABLES ----
-------------------------------

hl.env("XCURSOR_SIZE", "24")
hl.env("HYPRCURSOR_SIZE", "24")
hl.env("SSH_AUTH_SOCK", "$XDG_RUNTIME_DIR/ssh-agent.socket")
hl.env("HYPR_THEME", theme)
hl.env("HYPR_DOTFILES", dotfiles)

-----------------------
---- LOOK AND FEEL ----
-----------------------

dofile(hyprDir .. "/dracula-sgi.lua")

-- The d-menu (rofi, Super+D) should appear and disappear instantly.
-- This targets only rofi's layer surface; other layers (dunst, waybar)
-- keep the skin's normal animations.
hl.layer_rule({
    name    = "dmenu-no-animation",
    match   = { namespace = "rofi" },
    no_anim = true,
})

-- Master layout
hl.config({
    master = {
        new_status = "master",
    },
})

---------------
---- INPUT ----
---------------

hl.config({
    input = {
        kb_layout  = "no",
        kb_variant = "",
        kb_model   = "",
        kb_options = "",
        kb_rules   = "",

        follow_mouse = 1,
        sensitivity  = 0,
        natural_scroll = false,

        touchpad = {
            natural_scroll = false,
        },
    },
})

hl.gesture({
    fingers   = 3,
    direction = "horizontal",
    action    = "workspace",
})

------------------
---- KEYBINDS ----
------------------

local mainMod = "SUPER"

-- Example binds
hl.bind(mainMod .. " + Return", hl.dsp.exec_cmd(terminal))
hl.bind(mainMod .. " + C",      hl.dsp.window.close())
hl.bind(mainMod .. " + M",      hl.dsp.exec_cmd("hyprctl dispatch 'hl.dsp.exit()'"))
hl.bind(mainMod .. " + N",      hl.dsp.exec_cmd(fileManager))
hl.bind(mainMod .. " + V",      hl.dsp.window.float({ action = "toggle" }))
hl.bind(mainMod .. " + D",      hl.dsp.exec_cmd(menu))
hl.bind(mainMod .. " + L",      hl.dsp.exec_cmd(lockCmd))
hl.bind(mainMod .. " + SHIFT + C", hl.dsp.exec_cmd("command -v hyprctl reload"))  -- Note: may not be needed in Lua
hl.bind(mainMod .. " + F",      hl.dsp.window.fullscreen())

-- Notifications
hl.bind(mainMod .. " + SHIFT + D", hl.dsp.exec_cmd("dunstctl close"))

-- Move focus
hl.bind(mainMod .. " + left",  hl.dsp.focus({ direction = "l" }))
hl.bind(mainMod .. " + right", hl.dsp.focus({ direction = "r" }))
hl.bind(mainMod .. " + up",    hl.dsp.focus({ direction = "u" }))
hl.bind(mainMod .. " + down",  hl.dsp.focus({ direction = "d" }))

-- Move windows
hl.bind(mainMod .. " + SHIFT + left",  hl.dsp.window.move({ direction = "l" }))
hl.bind(mainMod .. " + SHIFT + right", hl.dsp.window.move({ direction = "r" }))
hl.bind(mainMod .. " + SHIFT + up",    hl.dsp.window.move({ direction = "u" }))
hl.bind(mainMod .. " + SHIFT + down",  hl.dsp.window.move({ direction = "d" }))

-- Workspaces
for i = 1, 10 do
    local key = i % 10
    hl.bind(mainMod .. " + " .. key, hl.dsp.focus({ workspace = i }))
    hl.bind(mainMod .. " + SHIFT + " .. key, hl.dsp.window.move({ workspace = i }))
end

-- Special workspace
hl.bind(mainMod .. " + S",         hl.dsp.workspace.toggle_special("magic"))
hl.bind(mainMod .. " + SHIFT + S", hl.dsp.window.move({ workspace = "special:magic" }))

-- Scroll workspaces
hl.bind(mainMod .. " + mouse_down", hl.dsp.focus({ workspace = "e+1" }))
hl.bind(mainMod .. " + mouse_up",   hl.dsp.focus({ workspace = "e-1" }))

-- Mouse drag/resize
hl.bind(mainMod .. " + mouse:272", hl.dsp.window.drag(),   { mouse = true })
hl.bind(mainMod .. " + mouse:273", hl.dsp.window.resize(), { mouse = true })

-- Multimedia keys (bindel → use locked + repeating where appropriate)
hl.bind("XF86AudioRaiseVolume", hl.dsp.exec_cmd("wpctl set-volume -l 1 @DEFAULT_AUDIO_SINK@ 5%+"), { locked = true, repeating = true })
hl.bind("XF86AudioLowerVolume", hl.dsp.exec_cmd("wpctl set-volume @DEFAULT_AUDIO_SINK@ 5%-"),      { locked = true, repeating = true })
hl.bind("XF86AudioMute",        hl.dsp.exec_cmd("wpctl set-mute @DEFAULT_AUDIO_SINK@ toggle"),     { locked = true })
hl.bind("XF86AudioMicMute",     hl.dsp.exec_cmd("wpctl set-mute @DEFAULT_AUDIO_SOURCE@ toggle"),   { locked = true })
hl.bind("XF86MonBrightnessUp",  hl.dsp.exec_cmd("brightnessctl -e4 -n2 set 5%+"),                  { locked = true, repeating = true })
hl.bind("XF86MonBrightnessDown",hl.dsp.exec_cmd("brightnessctl -e4 -n2 set 5%-"),                  { locked = true, repeating = true })

-- Media controls
hl.bind("XF86AudioNext",  hl.dsp.exec_cmd("playerctl next"),       { locked = true })
hl.bind("XF86AudioPause", hl.dsp.exec_cmd("playerctl play-pause"), { locked = true })
hl.bind("XF86AudioPlay",  hl.dsp.exec_cmd("playerctl play-pause"), { locked = true })
hl.bind("XF86AudioPrev",  hl.dsp.exec_cmd("playerctl previous"),   { locked = true })

-- Screenshots
hl.bind("Print",      hl.dsp.exec_cmd("hyprshot -m window --clipboard"))
hl.bind("CTRL + Print", hl.dsp.exec_cmd("hyprshot -m region --clipboard"))
hl.bind("CTRL + ALT + Print", hl.dsp.exec_cmd("hyprshot -m window -m active --clipboard"))

--------------------------------
---- WINDOWS AND WORKSPACES ----
--------------------------------

-- Window rules
hl.window_rule({
    name  = "suppress-maximize-events",
    match = { class = ".*" },
    suppress_event = "maximize",
})

hl.window_rule({
    name  = "fix-xwayland-drags",
    match = {
        class      = "^$",
        title      = "^$",
        xwayland   = true,
        float      = true,
        fullscreen = false,
        pin        = false,
    },
    no_focus = true,
})

hl.window_rule({
    name  = "move-hyprland-run",
    match = { class = "hyprland-run" },
    move  = "20 monitor_h-120",
    float = true,
})

-- App-specific rules
-- No "silent" flag: when one of these opens on another workspace,
-- Hyprland switches to that workspace so the new window is visible.
hl.window_rule({
    name  = "browser",
    match = { class = "^(firefox|chromium)$" },
    workspace = 1,
})

hl.window_rule({
    name  = "chat",
    match = { class = "Element" },
    workspace = 2,
})

hl.window_rule({
    name  = "dev",
    match = { class = "emacs" },
    workspace = 3,
})

hl.window_rule({
    name  = "term",
    match = { class = "kitty" },
    workspace = 4,
})

hl.window_rule({
    name  = "mail",
    match = { class = "org.mozilla.Thunderbird" },
    workspace = 5,
})
