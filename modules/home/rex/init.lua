-- Shortcuts recorded in the Rex app override this file, so change a key there too.

-- Unbound defaults
rex.unbind("cmd+f", "client.find.open")
rex.unbind("shift+cmd+u", "client.update.accept")
rex.unbind("cmd+w", "client.close")
rex.unbind("cmd+]", "pane.focus_next")
rex.unbind("cmd+[", "pane.focus_previous")
rex.unbind("alt+shift+cmd+enter", "pane.minimize_all_floating")
rex.unbind("alt+cmd+w", "client.tab.close")
rex.unbind("shift+cmd+w", "client.window.close")
rex.unbind("cmd+r", "session.refresh")
rex.unbind("shift+cmd+]", "client.tab.next")
rex.unbind("shift+cmd+[", "client.tab.previous")
rex.unbind("cmd+k", "session.switch")
rex.unbind("cmd+t", "client.tab.new")
rex.unbind("cmd+w", "pane.close")
rex.unbind("cmd+g", "client.find.next")
rex.unbind("shift+cmd+g", "client.find.previous")
rex.unbind("cmd+/", "client.sidebar.toggle")
rex.unbind("cmd+up", "client.prompt.previous")
rex.unbind("cmd+down", "client.prompt.next")
rex.unbind("shift+cmd+s", "client.tab_style.toggle")
rex.unbind("shift+cmd+n", "client.window.new")
rex.unbind("cmd+n", "session.new")

-- Sessions
rex.bind("shift+cmd+j", "session.next")
rex.bind("shift+cmd+k", "session.previous")
rex.bind("shift+cmd+r", "session.rename")
rex.bind("shift+cmd+w", "session.close")
rex.bind("shift+cmd+s", "session.switch")
rex.bind("shift+cmd+n", "session.new")

-- Tabs
rex.bind("cmd+r", "client.tab.rename")
rex.bind("cmd+j", "client.tab.next")
rex.bind("cmd+k", "client.tab.previous")
rex.bind("cmd+n", "client.tab.new")
rex.bind("cmd+w", "client.tab.close")
rex.bind("ctrl+cmd+k", "client.tab.move.backward")
rex.bind("ctrl+cmd+j", "client.tab.move.forward")

-- Panes
rex.bind("cmd+l", "pane.focus_next")
rex.bind("cmd+h", "pane.focus_previous")
rex.bind("cmd+i", "pane.new_floating")
rex.bind("shift+cmd+i", "pane.minimize_all_floating")
rex.bind("shift+cmd+x", "pane.close")
rex.bind("shift+cmd+a", "pane.select_all")

-- Find and scroll
rex.bind("cmd+s", "client.find.open")
rex.bind("alt+n", "client.find.next")
rex.bind("alt+shift+n", "client.find.previous")
rex.bind("cmd+up", "client.scroll.page_up")
rex.bind("cmd+down", "client.scroll.page_down")

-- Windows, sidebar, and app
rex.bind("ctrl+cmd+w", "client.window.close")
rex.bind("ctrl+shift+cmd+w", "client.close")
rex.bind("ctrl+cmd+n", "client.window.new")
rex.bind("cmd+e", "client.sidebar.toggle")

local function current_dir(ctx)
	local target = { session_id = ctx.session_id, block_id = ctx.block_id, args = {} }

	-- Nushell doesn't always chdir its own process, so trust the directory it reports first.
	local reported = rex.call("com.superlogical.terminal.pwd", target)
	if reported and reported.pwd then
		local path = reported.pwd:match("^file://[^/]*(/.*)$")
		if path then return (path:gsub("%%(%x%x)", function(hex) return string.char(tonumber(hex, 16)) end)) end
		return reported.pwd
	end

	local process = rex.call("com.superlogical.terminal.process", target)
	return process and process.foreground and process.foreground.cwd
end

rex.action({
	name = "browse_files",
	title = "Browse Files Here",
	run = function(ctx)
		local result, err = rex.session.new_split({
			anchor_id = ctx.block_id,
			direction = "horizontal",
			side = "after",
			focus = true,
			layout = rex.layout.block({
				flavor = "com.superlogical.fs.browser",
				options = { working_dir = current_dir(ctx) },
			}),
		})
		if err ~= nil then error(err, 0) end
		return { block_id = result.block_ids[1] }
	end,
})

rex.bind("cmd+f", "browse_files")
