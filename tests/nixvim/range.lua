-- Run by `run.sh range` in Neovim with `--clean`. The runtimepath has
-- editors/neovim. Checks lua/stackls/range.lua with an in-process mock of
-- stackls. Builds nothing. Exits with 0 when all checks pass and with 1 at
-- the first failed check.

local function fail(msg)
  io.stderr:write("FAIL: " .. msg .. "\n")
  vim.cmd("cquit 1")
end

local function check(ok, msg)
  if not ok then
    fail(msg)
  end
  io.stdout:write("ok: " .. msg .. "\n")
end

local function same(got, want, msg)
  if not vim.deep_equal(got, want) then
    fail(("%s: want %s, got %s"):format(msg, vim.inspect(want), vim.inspect(got)))
  end
  check(true, msg)
end

local range = require("stackls.range")

local function keys(k)
  vim.api.nvim_feedkeys(vim.keycode(k), "mx", false)
end

local function r(l1, c1, l2, c2)
  return { start = { line = l1, character = c1 }, ["end"] = { line = l2, character = c2 } }
end

-- Pure conversion ----------------------------------------------------------

-- Line 5 has a composed e (e, U+0301), a family emoji with ZWJ and a flag.
-- Neovim moves over each as one character.
local CLUSTERS = "ae\u{301}b\u{1F468}\u{200D}\u{1F469}\u{200D}\u{1F467}c\u{1F1F7}\u{1F1F4}d"
local LINES = { "abc def", "x\u{e9}y\u{1F600}z", "", "  1 2 +", CLUSTERS }
local function get(lnum)
  return LINES[lnum]
end
local function p(lnum, col)
  return { lnum = lnum, col = col }
end
local function conv(mode, a, b, sel)
  return (range.range(mode, a, b, sel or "inclusive", get))
end

same(conv("v", p(1, 2), p(1, 3)), r(0, 1, 0, 3), "inclusive forward")
same(conv("v", p(1, 3), p(1, 2)), r(0, 1, 0, 3), "inclusive reverse")
same(conv("v", p(1, 2), p(1, 3), "exclusive"), r(0, 1, 0, 2), "exclusive forward")
same(conv("v", p(1, 3), p(1, 2), "exclusive"), r(0, 1, 0, 2), "exclusive reverse")
same(conv("v", p(1, 2), p(1, 2), "exclusive"), r(0, 1, 0, 2), "exclusive one position has one character")
same(conv("v", p(1, 2), p(1, 8)), r(0, 1, 0, 7), "$ ends at the end of the line")
same(conv("v", p(1, 2), p(1, 8), "exclusive"), r(0, 1, 0, 7), "exclusive $ ends at the end of the line")
-- 'selection' old: after G$vk the cursor is on the last character "f" of
-- line 1, and curswant is $. The start keeps "f".
same(conv("v", p(2, 9), p(1, 7), "old"), r(0, 6, 1, 6), "old reverse G$vk starts at the last character")
same(conv("v", p(1, 2), p(1, 7), "old"), r(0, 1, 0, 7), "old $ has the last character")
-- Line 2 bytes: x=1, e-acute=2..3, y=4, U+1F600=5..8, z=9.
same(conv("v", p(2, 2), p(2, 2)), r(1, 1, 1, 2), "two-byte character is one UTF-16 unit")
same(conv("v", p(2, 5), p(2, 5)), r(1, 3, 1, 5), "astral character is two UTF-16 units")
same(conv("v", p(2, 9), p(2, 5), "exclusive"), r(1, 3, 1, 5), "exclusive reverse from z to the astral character")
same(conv("v", p(2, 6), p(2, 7)), r(1, 3, 1, 5), "a column inside a character is the whole character")
same(conv("v", p(1, 2), p(2, 9)), r(0, 1, 1, 6), "two lines")
same(conv("v", p(3, 1), p(3, 1)), r(2, 0, 2, 0), "empty line")
-- Line 5 bytes: a=0, e+U+0301=1..3, b=4, family=5..22, c=23, flag=24..31,
-- d=32. UTF-16: a=0, e+U+0301=1..2, b=3, family=4..11, c=12, flag=13..16.
same(conv("v", p(5, 2), p(5, 2)), r(4, 1, 4, 3), "a composing character is in the selection")
same(conv("v", p(5, 1), p(5, 2), "exclusive"), r(4, 0, 4, 1), "exclusive leaves out the composing character")
same(conv("v", p(5, 6), p(5, 6)), r(4, 4, 4, 12), "a ZWJ emoji is one character")
same(conv("v", p(5, 12), p(5, 12)), r(4, 4, 4, 12), "a column inside a ZWJ emoji is the whole emoji")
same(conv("v", p(5, 25), p(5, 24), "exclusive"), r(4, 12, 4, 13), "exclusive reverse leaves out the flag")
same(conv("v", p(5, 25), p(5, 25)), r(4, 13, 4, 17), "a flag is one character")
same(conv("V", p(2, 4), p(1, 3)), r(0, 0, 1, 6), "linewise reverse is whole lines")
same(conv("V", p(5, 3), p(5, 1)), r(4, 0, 4, 18), "linewise last line ends at the end of the document")
local none, why = range.range("\22", p(1, 1), p(2, 2), "inclusive", get)
check(none == nil and why == range.messages.blockwise, "blockwise is rejected: " .. tostring(why))

same(range.lines({ before = "(ptr)", after = "(ptr, int)" }), { "before: (ptr)", "after:  (ptr, int)" }, "stacks popup")
same(range.lines({ reason = "the selection is empty" }), { "the selection is empty" }, "reason popup")
check(range.lines({ before = "(ptr)" }) == nil and range.lines(vim.NIL) == nil, "a bad result has no popup")

-- The conversion against getregion() --------------------------------------

local oracle = vim.api.nvim_create_buf(true, true)
vim.api.nvim_set_current_buf(oracle)
vim.api.nvim_buf_set_lines(oracle, 0, -1, false, LINES)

local function text(buf, rg)
  local lines = vim.api.nvim_buf_get_lines(buf, rg.start.line, rg["end"].line + 1, false)
  local function byte(line, ch)
    return vim.str_byteindex(line, "utf-16", ch, false)
  end
  local last = lines[#lines]
  lines[#lines] = last:sub(1, byte(last, rg["end"].character))
  lines[1] = lines[1]:sub(byte(lines[1], rg.start.character) + 1)
  return table.concat(lines, "\n")
end

local got
vim.keymap.set("x", "Q", function()
  local v, cur = vim.fn.getpos("v"), vim.fn.getcurpos()
  local want = table.concat(vim.fn.getregion(v, vim.fn.getpos("."), { type = vim.fn.mode() }), "\n")
  local rg = range.range(vim.fn.mode(), { lnum = v[2], col = v[3] },
    { lnum = cur[2], col = cur[3] }, vim.o.selection, get)
  -- With 'selection' exclusive and an end at column 1 of a later line,
  -- getregion() leaves out the line end before it, but `y` keeps it. The
  -- range keeps it as `y`, and the server removes line ends at the ends.
  got = { want = want:gsub("\n$", ""), text = text(oracle, rg):gsub("\n$", "") }
end, { buffer = oracle })

local MOTIONS = {
  "gg0lvl", "gg0llvh", "gg0lv", "gg0lv$", "gg$vh", "gg0llv$h", "2G0lvl", "2G$vhh",
  "2G0lllv", "2G0lllvl", "3Gv", "3Gvj", "gg0lvj", "2G$vk", "gg0lvjo", "gg0lvjjj$",
  "ggVj", "4GVk", "4GV", "2G0lllv0",
  "5G0lv", "5G0vl", "5G0llvl", "5G0lllvl", "5G$hvh", "5G$hvhh", "G$vk", "4G$vj",
  "2G$vk", "G$vkk", "GVk", "5G0lvk",
}
for _, sel in ipairs({ "inclusive", "exclusive", "old" }) do
  vim.o.selection = sel
  for _, m in ipairs(MOTIONS) do
    got = nil
    keys(m .. "Q<Esc>")
    if got == nil or got.text ~= got.want then
      fail(("%s %s: range text is not getregion(): %s"):format(sel, m, vim.inspect(got)))
    end
  end
  check(true, sel .. ": range text is the text of getregion() for " .. #MOTIONS .. " selections")
end
vim.o.selection = "inclusive"

-- Mapping and replies with a mock stackls ---------------------------------

local root = vim.fn.tempname()
local log = {}
-- reply(params, respond) answers a stack/stackRange request.
local reply

local function mock(name)
  return function(dispatchers)
    local closing, id = false, 0
    return {
      request = function(method, params, callback, notify_reply)
        id = id + 1
        local rid = id
        local function respond(err, result)
          callback(err, result)
          if notify_reply then
            notify_reply(rid)
          end
        end
        table.insert(log, { server = name, method = method, params = params })
        if method == "initialize" then
          respond(nil, { capabilities = { hoverProvider = true, textDocumentSync = { openClose = true, change = 1 } } })
        elseif method == "shutdown" then
          respond(nil, vim.NIL)
        elseif method == range.method then
          reply(params, respond)
        end
        return true, rid
      end,
      notify = function(method, params)
        table.insert(log, { server = name, method = method, params = params })
        if method == "exit" and not closing then
          closing = true
          dispatchers.on_exit(0, 0)
        end
        return true
      end,
      is_closing = function()
        return closing
      end,
      terminate = function()
        if not closing then
          closing = true
          dispatchers.on_exit(0, 15)
        end
      end,
    }
  end
end

local notes = {}
vim.notify = function(msg, level)
  table.insert(notes, { msg = msg, level = level })
end

range.setup({ key = "K" })

local SRC = {
  "func f (ptr) (int) in",
  "    7 true pop \u{1F600}x",
  "end",
}
-- A buffer with a name that is never written: the text is not on disk.
local buf = vim.api.nvim_create_buf(true, false)
vim.api.nvim_buf_set_name(buf, root .. "/main.stack")
vim.api.nvim_set_current_buf(buf)
vim.bo[buf].filetype = "stack"
vim.api.nvim_buf_set_lines(buf, 0, -1, false, SRC)
local id = vim.lsp.start({ name = "stackls", cmd = mock("stackls"), root_dir = root }, { bufnr = buf })
check(id ~= nil, "mock stackls starts")
check(vim.wait(2000, function()
  return #vim.lsp.get_clients({ bufnr = buf, name = "stackls" }) == 1
end, 10), "mock stackls attaches")

local function xmap(b, mode)
  return vim.api.nvim_buf_call(b, function()
    return vim.fn.maparg("K", mode or "x", false, true)
  end)
end
check(xmap(buf).desc == range.desc, "visual K in the Stack buffer")
check(xmap(buf, "n").desc ~= range.desc, "normal K is not changed")
check(xmap(buf, "s").desc ~= range.desc, "select mode K is not changed")

-- A buffer of another filetype with another client.
local other = vim.api.nvim_create_buf(true, false)
vim.api.nvim_buf_set_name(other, root .. "/main.lua")
vim.bo[other].filetype = "lua"
local oid = vim.lsp.start({ name = "other", cmd = mock("other"), root_dir = root }, { bufnr = other })
check(vim.wait(2000, function()
  return #vim.lsp.get_clients({ bufnr = other, name = "other" }) == 1
end, 10), "other client attaches")
check(xmap(other).desc ~= range.desc, "no visual K in a buffer without stackls")
check(#vim.tbl_filter(function(m)
  return m.lhs == "K"
end, vim.api.nvim_get_keymap("x")) == 0, "no global visual K")

local function floats()
  local out = {}
  for _, w in ipairs(vim.api.nvim_list_wins()) do
    if vim.api.nvim_win_get_config(w).relative ~= "" then
      table.insert(out, vim.api.nvim_buf_get_lines(vim.api.nvim_win_get_buf(w), 0, -1, false))
    end
  end
  return out
end
local function close_floats()
  for _, w in ipairs(vim.api.nvim_list_wins()) do
    if vim.api.nvim_win_get_config(w).relative ~= "" then
      vim.api.nvim_win_close(w, true)
    end
  end
end
local function requests()
  return vim.tbl_filter(function(e)
    return e.method == range.method
  end, log)
end
local function reset()
  close_floats()
  log, notes = {}, {}
  vim.api.nvim_set_current_buf(buf)
  keys("<Esc>")
end
local function settle()
  vim.wait(50, function()
    return false
  end, 5)
end

-- Stacks, reverse selection and the astral character.
reply = function(_, respond)
  vim.schedule(function()
    respond(nil, { before = "(ptr)", after = "(ptr, int, bool)" })
  end)
end
reset()
keys("2G0wwevbbK")
check(vim.fn.mode() == "n", "K leaves visual mode")
check(vim.wait(1000, function()
  return #floats() == 1
end, 10), "a popup opens")
same(floats()[1], { "before: (ptr)", "after:  (ptr, int, bool)" }, "popup has the stacks")
local q = requests()
check(#q == 1, "one request")
same(q[1].params.range, r(1, 4, 1, 10), "range of the reverse selection")
check(q[1].params.textDocument.uri == vim.uri_from_bufnr(buf), "uri of the buffer")
check(q[1].params.textDocument.version == vim.lsp.util.buf_versions[buf], "version of the buffer")
check(#vim.tbl_filter(function(e)
  return e.server == "other"
end, log) == 0, "nothing is sent to the other client")

reset()
keys("2G0f\u{1F600}v$K")
settle()
same(requests()[1].params.range, r(1, 15, 1, 18), "astral character and $ end")

-- Linewise at the end of the document.
reset()
keys("GVkK")
settle()
same(requests()[1].params.range, r(1, 0, 2, 3), "linewise to the last line")

-- 'selection' old, reverse from the last line after $: the cursor is on
-- the last character "x" of line 2, with curswant $. The start keeps "x".
reset()
vim.o.selection = "old"
keys("3G$vkK")
vim.o.selection = "inclusive"
settle()
same(requests()[1].params.range, r(1, 17, 2, 3), "old reverse G$vk keeps the last character")

-- Unsaved change: the text goes to the server before the request.
reset()
vim.api.nvim_buf_set_lines(buf, 2, 2, false, { "    1 pop" })
keys("3GVK")
settle()
local change, req
for i, e in ipairs(log) do
  if e.method == "textDocument/didChange" then
    change = i
  elseif e.method == range.method then
    req = i
  end
end
check(change ~= nil and req ~= nil and change < req, "didChange is sent before the request")
local sent = log[change].params
check(sent.textDocument.version == log[req].params.textDocument.version,
  "the request has the version of the last change")
check(sent.contentChanges[1].text:find("    1 pop", 1, true) ~= nil, "the server has the unsaved text")

-- A reason.
reply = function(_, respond)
  vim.schedule(function()
    respond(nil, { reason = "the selection is empty" })
  end)
end
reset()
keys("2G0vK")
check(vim.wait(1000, function()
  return #floats() == 1
end, 10), "a popup for a reason")
same(floats()[1], { "the selection is empty" }, "popup has the reason")

-- An older server.
reply = function(_, respond)
  respond({ code = -32601, message = "Method not found" }, nil)
end
reset()
keys("2G0wvK")
settle()
check(#floats() == 0 and #notes == 1 and notes[1].msg:find(range.messages.not_supported, 1, true) ~= nil,
  "-32601 says not supported: " .. vim.inspect(notes))

-- Blockwise.
reset()
keys("2G0w<C-v>jK")
settle()
check(#requests() == 0 and #notes == 1 and notes[1].msg:find(range.messages.blockwise, 1, true) ~= nil,
  "blockwise is rejected: " .. vim.inspect(notes))

-- Stale replies: a newer request and a change of the buffer.
local held = {}
reply = function(params, respond)
  table.insert(held, { params = params, respond = respond })
end
local STACKS = { before = "()", after = "(int)" }
reset()
held = {}
keys("2G0wvK")
keys("2G0wveK")
held[1].respond(nil, STACKS)
settle()
check(#floats() == 0, "the reply of an older request is ignored")
held[2].respond(nil, STACKS)
settle()
check(#floats() == 1, "the reply of the newest request opens a popup")

reset()
held = {}
keys("2G0wvK")
vim.api.nvim_buf_set_lines(buf, 0, 0, false, { "-- new" })
held[1].respond(nil, STACKS)
settle()
check(#floats() == 0 and #notes == 0, "a reply after a change of the buffer is ignored")

reset()
held = {}
keys("2G0wvK")
vim.api.nvim_set_current_buf(other)
held[1].respond(nil, STACKS)
settle()
check(#floats() == 0, "a reply in another buffer is ignored")

-- A buffer-local visual K of the user stays at attach and detach.
reset()
local mine = vim.api.nvim_create_buf(true, false)
vim.api.nvim_buf_set_name(mine, root .. "/mine.stack")
vim.keymap.set("x", "K", "<Nop>", { buffer = mine, desc = "mine" })
vim.lsp.buf_attach_client(mine, id)
check(vim.wait(1000, function()
  return vim.lsp.buf_is_attached(mine, id)
end, 10), "stackls attaches to a buffer with a visual K of the user")
check(xmap(mine).desc == "mine", "the visual K of the user stays at attach")
vim.lsp.buf_detach_client(mine, id)
check(xmap(mine).desc == "mine", "the visual K of the user stays at detach")
-- The user replaces the visual K of the module after the attach.
vim.keymap.del("x", "K", { buffer = mine })
vim.lsp.buf_attach_client(mine, id)
check(vim.wait(1000, function()
  return xmap(mine).desc == range.desc
end, 10), "visual K of the module after attach")
-- The same description as the module: only the callback tells the owner.
local user_k = function() end
vim.keymap.set("x", "K", user_k, { buffer = mine, desc = range.desc })
vim.lsp.buf_detach_client(mine, id)
check(xmap(mine).callback == user_k,
  "a visual K of the user with the description of the module stays at detach")

-- mapleader changes between attach and detach: detach removes the key
-- that attach mapped, and a key of the user at the new leader stays.
local lead = vim.api.nvim_create_buf(true, false)
vim.g.mapleader = ","
range.attach(lead, "<leader>s")
local function lmap(lhs)
  return vim.api.nvim_buf_call(lead, function()
    return vim.fn.maparg(lhs, "x", false, true)
  end)
end
check(lmap(",s").desc == range.desc, "attach maps <leader>s as ,s")
vim.g.mapleader = " "
local user_s = function() end
vim.keymap.set("x", "<leader>s", user_s, { buffer = lead, desc = range.desc })
range.detach(lead)
check(vim.tbl_isempty(lmap(",s")), "detach removes ,s after mapleader changed")
check(lmap(" s").callback == user_s, "the <leader>s of the user at the new leader stays")
vim.g.mapleader = nil

-- Two stackls clients: the mapping stays until the last one detaches.
local id2 = vim.lsp.start({ name = "stackls", cmd = mock("stackls2"), root_dir = root .. "/b" }, { bufnr = buf })
check(id2 ~= nil and id2 ~= id and vim.wait(2000, function()
  return vim.lsp.buf_is_attached(buf, id2)
end, 10), "a second stackls attaches")
vim.lsp.buf_detach_client(buf, id2)
check(not vim.lsp.buf_is_attached(buf, id2) and xmap(buf).desc == range.desc,
  "visual K stays while one stackls is attached")

-- A reply after the client detached is ignored, and the last detach
-- removes the visual K of the module.
reset()
held = {}
keys("2G0wvK")
check(#held == 1, "a request before the detach")
vim.lsp.buf_detach_client(buf, id)
check(xmap(buf).desc == nil, "the last detach removes visual K")
check(xmap(buf, "n").desc ~= range.desc, "normal K is not changed at detach")
held[1].respond(nil, STACKS)
settle()
check(#floats() == 0 and #notes == 0, "a reply after the detach is ignored")

-- Attach again, then the client stops with a request that waits.
vim.lsp.buf_attach_client(buf, id)
check(vim.wait(1000, function()
  return xmap(buf).desc == range.desc
end, 10), "visual K again after a new attach")
reset()
held = {}
keys("2G0wvK")
check(#held == 1, "a request before the stop")
vim.lsp.get_client_by_id(id):stop(true)
check(vim.wait(2000, function()
  return #vim.lsp.get_clients({ bufnr = buf, name = "stackls" }) == 0
end, 10), "mock stackls stops")
check(xmap(buf).desc == nil, "the stop removes visual K")
pcall(held[1].respond, nil, STACKS)
settle()
check(#floats() == 0 and #notes == 0, "a reply after the stop is ignored")

-- Without stackls.
range.request(buf, r(1, 4, 1, 5))
check(#notes == 1 and notes[1].msg:find(range.messages.no_client, 1, true) ~= nil,
  "no stackls is a message: " .. vim.inspect(notes))

vim.lsp.get_client_by_id(oid):stop(true)
vim.cmd("qall!")
