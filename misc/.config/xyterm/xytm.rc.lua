-- xytm's configuration (docs/mux.md, Lua scripting). Run by each session's
-- server when it starts, and again on a reload (prefix R).

local mux = require("xytm.lib")

-- The defaults: settings, keys, vi copy keys. Leave this out to start from
-- nothing, or call only the parts wanted (.settings(), .keys(),
-- .copy_keys("emacs")).
require("xytm.defaults").all()

-- The palette from ~/.config/xyterm/xyterm.toml ([colors]): colors 0-15,
-- foreground, background and cursor. Colors 16-255 keep the session's.
mux.config.palette = {
  [0] = "#262626", [1] = "#8d170f", [2] = "#598540", [3] = "#d29910",
  [4] = "#0f7793", [5] = "#f76bcb", [6] = "#4fa691", [7] = "#c0c0c0",
  [8] = "#404040", [9] = "#bb1f14", [10] = "#70a751", [11] = "#efb426",
  [12] = "#149cc1", [13] = "#fa9bdc", [14] = "#6ebaa8", [15] = "#f0f0f0",
  fg = "#3b3a47", bg = "#e0e0e0", cursor = "#3b3a47",
}

-- Mosh drops OSC 12 (the terminal cursor color): draw the block cursor as
-- a cell in the palette's cursor color instead.
-- mux.config.draw_cursor = true

-- Then changes, for example:
-- mux.unbind("root", "M-z"); mux.bind("root", "C-a", "mode prefix")
mux.config.border_style = "heavy"
-- mux.bind("prefix", "|", "split horizontal")
-- mux.bind("root", "M-Left", "focus left")
-- mux.bind("prefix", "C-s", function(ctx) mux.split("vertical") end)

-- A pane that closes burns away from the top down where it was.
mux.config.close_effect = "burn"
mux.config.close_effect_seconds = 0.4
mux.config.close_effect_fps = 60

-- No titlebars: the focused pane's marks (<i>, copy mode's <c:BACK/HISTORY>,
-- <…>) show on the status line instead.
-- mux.config.pane_status.position = "off"

-- The status line in tmux's colors (~/.tmux.conf): black on bright yellow
-- (status-bg colour11), the current tag bright white on blue
-- (window-status-current-style bg=colour4,fg=colour15), and at the right,
-- while no titlebar shows the focused pane, its titlebar text on cyan
-- (status-right-style bg=colour14).
mux.config.status.fg = "0"
mux.config.status.bg = "11"
mux.config.status.current_fg = "15"
mux.config.status.current_bg = "4"
mux.config.status.titlebar_bg = "14"

-- Edge characters, candidates:        
-- A half block before it: that cell half yellow, half cyan.
-- mux.config.status.titlebar_edge = ""
mux.config.status.titlebar_edge = "▐"
-- Tags unpadded, a half block where a label's background meets another.
-- mux.config.status.tag_edges = true
mux.config.status.tag_edges = "" 
-- mux.config.status.tag_edges = ""
-- mux.config.status.tag_edges = ""
-- mux.config.status.tag_edges = ""
-- The template, the tags right after the profile with edges (their edge
-- cell the gap), a space between without.
mux.config.status.template = "{session}.{profile}"
  .. (mux.config.status.tag_edges and "" or " ")
  .. "{tags}{fill}{state}{layout}{titlebar}"
-- The defaults' green state and cyan layout, and yellow activity, are hard
-- to read on yellow: the state and layout in the bar's black, activity blue.
mux.config.status.state_fg = "default"
mux.config.status.layout_fg = "default"
mux.config.status.activity_fg = "4"
