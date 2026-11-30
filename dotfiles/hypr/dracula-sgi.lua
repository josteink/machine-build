-- Dracula-SGI skin: SGI 4Dwm frame geometry with the Dracula palette.
-- Active frame #6272a4, inactive #939193, desktop #282a36.
-- The frame bevel is generated from the border colour, so the six-step
-- ramp and the 1px black edges need no special shader work.
--
-- Companion files: waybar/config.dracula-sgi, waybar/style.dracula-sgi.css,
-- rofi/dracula-sgi.rasi, dunst/dunstrc.dracula-sgi,
-- hyprlock.dracula-sgi.conf, kitty/dracula-sgi.conf.

-- HyprDwm adds decoration:border_bevel and decoration:titlebar:*. Stock
-- Hyprland rejects those keys, so probe before using them. This keeps the
-- same file usable as the fallback config when the fork will not boot.
local function hasConfig(key)
    if not hl.get_config then
        return false
    end
    local _, err = hl.get_config(key)
    return err == nil
end

local hasBevel    = hasConfig("decoration:border_bevel")
local hasTitlebar = hasConfig("decoration:titlebar:enabled")

hl.config({
    general = {
        gaps_in = 3,
        gaps_out = { top = 4, right = 4, bottom = 4, left = 4 },
        border_size = 8,

        col = {
            active_border   = "rgb(6272a4)",
            inactive_border = "rgb(939193)",
        },

        resize_on_border = true,
        extend_border_grab_area = 15,
        hover_icon_on_border = true,
        allow_tearing = false,
        layout = "dwindle",
    },

    decoration = {
        rounding = 0,

        active_opacity = 1.0,
        inactive_opacity = 1.0,

        shadow = {
            enabled = false,
        },

        blur = {
            enabled = false,
        },

        dim_inactive = false,
    },

    misc = {
        disable_hyprland_logo = true,
        disable_splash_rendering = true,
    },
})

-- Fork-only window chrome. The bevel gives the frame its 4Dwm ramp; the
-- title bar is the same panel with a 15% shine and matching buttons.
if hasBevel or hasTitlebar then
    hl.config({
        decoration = {
            border_bevel = hasBevel,
            titlebar = hasTitlebar and {
                enabled = true,
                shine = 20,
                height = 27,
                font_family = "Nimbus Sans",
                font_size = 15,
                col = {
                    active = -1,        -- follow the active border colour
                    inactive = -1,      -- follow the inactive border colour
                },
                text_color          = 0xff282a36,
                text_color_inactive = 0xff383a36,
                text_shadow         = false,
                close_button        = true,
            } or nil,
        },
    })
end

hl.curve("linear", { type = "bezier", points = { {0, 0}, {1, 1} } })

-- "speed" is the duration in deciseconds. 2.4 is 0.24s.
-- Layer surfaces (layersIn/Out and fadeLayersIn/Out) run at 0.12s.
hl.animation({ leaf = "global",        enabled = true,  speed = 2.4, bezier = "linear" })
hl.animation({ leaf = "border",        enabled = false })
hl.animation({ leaf = "windows",       enabled = true,  speed = 2.4, bezier = "linear" })
hl.animation({ leaf = "windowsIn",     enabled = true,  speed = 2.4, bezier = "linear" })
hl.animation({ leaf = "windowsOut",    enabled = true,  speed = 2.4, bezier = "linear" })
hl.animation({ leaf = "fadeIn",        enabled = true,  speed = 2.4, bezier = "linear" })
hl.animation({ leaf = "fadeOut",       enabled = true,  speed = 2.4, bezier = "linear" })
hl.animation({ leaf = "fade",          enabled = true,  speed = 2.4, bezier = "linear" })
hl.animation({ leaf = "layers",        enabled = true,  speed = 1.2, bezier = "linear" })
hl.animation({ leaf = "layersIn",      enabled = true,  speed = 1.2, bezier = "linear", style = "fade" })
hl.animation({ leaf = "layersOut",     enabled = true,  speed = 1.2, bezier = "linear", style = "fade" })
hl.animation({ leaf = "fadeLayersIn",  enabled = true,  speed = 1.2, bezier = "linear" })
hl.animation({ leaf = "fadeLayersOut", enabled = true,  speed = 1.2, bezier = "linear" })
hl.animation({ leaf = "workspaces",    enabled = true,  speed = 2.4, bezier = "linear", style = "fade" })
hl.animation({ leaf = "workspacesIn",  enabled = true,  speed = 2.4, bezier = "linear", style = "fade" })
hl.animation({ leaf = "workspacesOut", enabled = true,  speed = 2.4, bezier = "linear", style = "fade" })
hl.animation({ leaf = "zoomFactor",    enabled = true,  speed = 2.4, bezier = "linear" })
