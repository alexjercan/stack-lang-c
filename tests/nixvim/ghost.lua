-- Run by `run.sh ghost` in Neovim with `--clean`. The runtimepath has
-- editors/neovim. Checks lua/stackls/ghost.lua with an in-process mock of
-- stackls. Builds nothing. Exits with 0 when all checks pass and with 1 at
-- the first failed check.
--
-- The checks run in a coroutine that sleeps on timers, so the main loop
-- reads the keys and runs CursorMoved, ModeChanged and TextChanged as for
-- a user.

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

local co

local function sleep(ms)
  vim.defer_fn(function()
    local ok, err = coroutine.resume(co)
    if not ok then
      fail(debug.traceback(co, tostring(err)))
    end
  end, ms)
  coroutine.yield()
end

local function wait(cond, ms)
  local t = 0
  while not cond() do
    if t >= (ms or 2000) then
      return false
    end
    sleep(10)
    t = t + 10
  end
  return true
end

-- Keys as typed. They run when the coroutine sleeps.
local function keys(k)
  vim.api.nvim_feedkeys(vim.keycode(k), "m", false)
  sleep(10)
end

local DELAY = 80
-- Longer than the pause and a reply.
local function settle()
  sleep(DELAY * 3)
end

local function r(l1, c1, l2, c2)
  return { start = { line = l1, character = c1 }, ["end"] = { line = l2, character = c2 } }
end

local function main()
  vim.o.showmode = false
  local ghost = require("stackls.ghost")
  local range = require("stackls.range")

  same(ghost.text({ before = "(ptr)", after = "(ptr, int)" }), "-- (ptr) -> (ptr, int)", "hint text")
  check(ghost.text({ reason = "the selection is empty" }) == nil, "a reason has no hint")
  check(ghost.text({ before = "(ptr)" }) == nil and ghost.text(vim.NIL) == nil, "a bad result has no hint")

  local root = vim.fn.tempname()
  local log = {}
  -- reply(params, respond, id) answers a stack/stackRange request.
  local reply
  local held = {}
  -- The stack/stackRange requests without a reply that are not cancelled,
  -- and the most of them at one time.
  local active, max_active = {}, 0
  local function count_active()
    local n = 0
    for _ in pairs(active) do
      n = n + 1
    end
    return n
  end

  local function mock(name)
    return function(dispatchers)
      local closing, id = false, 0
      return {
        request = function(method, params, callback, notify_reply)
          id = id + 1
          local rid = id
          local function respond(err, result)
            active[rid] = nil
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
            active[rid] = true
            max_active = math.max(max_active, count_active())
            reply(params, respond, rid)
          end
          return true, rid
        end,
        notify = function(method, params)
          table.insert(log, { server = name, method = method, params = params })
          if method == "$/cancelRequest" then
            active[params.id] = nil
          end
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

  -- The default reply: stacks that tell the range.
  local function stacks(params, respond)
    local s, e = params.range.start, params.range["end"]
    vim.schedule(function()
      if s.line == 4 then
        respond(nil, { reason = "the selection does not end at the end of an expression of its block" })
      else
        respond(nil, { before = "(ptr)", after = ("(%d:%d-%d:%d)"):format(s.line, s.character, e.line, e.character) })
      end
    end)
  end
  local function hold(params, respond, rid)
    table.insert(held, { params = params, respond = respond, id = rid, time = vim.uv.now() })
  end
  reply = stacks

  local notes = {}
  vim.notify = function(msg, level)
    table.insert(notes, { msg = msg, level = level })
  end

  local SRC = {
    "func f (ptr) (int) in",
    "    7 true pop \u{1F600}x",
    "    1 2 +",
    "",
    "    true if",
    "end",
  }
  local buf = vim.api.nvim_create_buf(true, false)
  vim.api.nvim_buf_set_name(buf, root .. "/main.stack")
  vim.api.nvim_set_current_buf(buf)
  vim.bo[buf].filetype = "stack"
  vim.api.nvim_buf_set_lines(buf, 0, -1, false, SRC)

  -- Only the ghost hints, as with stackRange.key = null.
  ghost.setup({ delay = DELAY })
  local id = vim.lsp.start({ name = "stackls", cmd = mock("stackls"), root_dir = root }, { bufnr = buf })
  check(id ~= nil and wait(function()
    return vim.lsp.buf_is_attached(buf, id)
  end), "mock stackls attaches")

  local function requests()
    return vim.tbl_filter(function(e)
      return e.method == range.method
    end, log)
  end
  -- The hints in all buffers. There is never more than one.
  local function hints()
    local out = {}
    for _, b in ipairs(vim.api.nvim_list_bufs()) do
      for _, m in ipairs(vim.api.nvim_buf_get_extmarks(b, ghost.ns, 0, -1, { details = true })) do
        local vt = m[4].virt_text
        table.insert(out, { buf = b, row = m[2], text = vt[1][1], hl = vt[1][2], pos = m[4].virt_text_pos })
      end
    end
    if #out > 1 then
      fail("more than one hint: " .. vim.inspect(out))
    end
    return out
  end
  local function hint()
    return hints()[1]
  end
  local function has_hint()
    return hint() ~= nil
  end
  -- Answers the requests that wait, so that the next check starts with
  -- no request in flight, and puts the cursor on line 1, so that the next
  -- check starts in another state.
  local function reset()
    reply = stacks
    for _, h in ipairs(held) do
      h.respond(nil, vim.NIL)
    end
    keys("<Esc>gg")
    settle()
    log, notes, held = {}, {}, {}
  end
  local function xmap(b, mode)
    return vim.api.nvim_buf_call(b, function()
      return vim.fn.maparg("K", mode or "x", false, true)
    end)
  end

  check(vim.tbl_isempty(xmap(buf)), "ghost alone maps no visual K")
  check(xmap(buf, "n").desc ~= range.desc, "ghost does not change normal K")
  -- Neovim maps normal K to hover itself; no mapping is from stackls.
  local function ours(mode)
    return vim.tbl_filter(function(m)
      return (m.desc or ""):find("stackls", 1, true) ~= nil
    end, vim.api.nvim_buf_get_keymap(buf, mode))
  end
  check(#ours("n") == 0 and #ours("x") == 0 and #vim.api.nvim_buf_get_keymap(buf, "x") == 0,
    "ghost adds no mappings")

  -- Normal mode: the whole line, after the pause.
  reset()
  keys("2G")
  check(#requests() == 0 and not has_hint(), "no request before the pause")
  check(wait(has_hint), "a hint after the pause")
  same(hint(), {
    buf = buf,
    row = 1,
    text = "-- (ptr) -> (1:0-1:18)",
    hl = ghost.hl,
    pos = "eol",
  }, "hint at the end of the line with the stacks of the whole line")
  check(#requests() == 1, "one request")
  same(requests()[1].params.range, r(1, 0, 1, 18), "range of the whole line in UTF-16")
  check(requests()[1].params.textDocument.version == vim.lsp.util.buf_versions[buf], "version of the buffer")
  same(vim.api.nvim_buf_get_lines(buf, 0, -1, false), SRC, "the hint does not change the text")

  -- Moves in the same line keep the hint and send nothing.
  keys("wwl$0")
  settle()
  check(#requests() == 1 and hint() ~= nil and hint().row == 1, "moves in the line keep the hint")

  -- Another line: the hint goes at once, then a new one.
  keys("j")
  check(not has_hint(), "the hint goes at once on another line")
  check(wait(function()
    return has_hint() and hint().row == 2
  end), "a hint for the new line")
  same(hint().text, "-- (ptr) -> (2:0-2:9)", "stacks of the new line")

  -- Fast moves: one request after the last pause.
  reset()
  keys("3G")
  for _ = 1, 4 do
    keys("j")
    keys("k")
  end
  keys("k")
  check(not has_hint(), "no hint while the cursor moves")
  settle()
  check(#requests() == 1, "one request after fast moves, got " .. #requests())
  same(requests()[1].params.range, r(1, 0, 1, 18), "the request is for the last line")

  -- A reason and a blank line show nothing, and the reply is kept.
  reset()
  keys("5G")
  settle()
  check(#requests() == 1 and not has_hint(), "a reason shows no hint")
  keys("w$")
  settle()
  check(#requests() == 1, "moves in a line with a reason send nothing again")
  keys("4G")
  settle()
  check(#requests() == 1 and not has_hint(), "a blank line sends nothing")
  check(#notes == 0, "no messages")

  -- Characterwise visual: the selection, at the end of its last line.
  reset()
  keys("2G0wve")
  check(not has_hint(), "the normal hint goes when visual mode starts")
  check(wait(has_hint), "a hint in visual mode")
  check(vim.fn.mode() == "v", "still in visual mode")
  local q = requests()
  same(q[#q].params.range, r(1, 4, 1, 10), "range of the characterwise selection")
  same({ hint().row, hint().text }, { 1, "-- (ptr) -> (1:4-1:10)" }, "hint of the selection")
  keys("j")
  check(not has_hint(), "the hint goes at once when the selection changes")
  check(wait(function()
    return has_hint() and hint().row == 2
  end), "a hint at the end of the new last line")
  q = requests()
  same(q[#q].params.range, r(1, 4, 2, 9), "range of the two-line selection")

  -- Reverse characterwise: the end is the last line, not the cursor.
  reset()
  keys("3G$vk")
  check(wait(has_hint), "a hint for the reverse selection")
  same(hint().row, 2, "the reverse hint is on the last selected line")

  -- Linewise visual, both directions.
  reset()
  keys("2GVj")
  check(wait(has_hint), "a hint in linewise visual mode")
  same({ hint().row, requests()[#requests()].params.range }, { 2, r(1, 0, 2, 9) }, "linewise range and row")
  reset()
  keys("3GVk")
  check(wait(has_hint), "a hint in reverse linewise visual mode")
  same(hint().row, 2, "the reverse linewise hint is on the last selected line")

  -- Leaving visual mode takes the hint away at once.
  keys("<Esc>")
  check(not has_hint(), "Esc takes the visual hint away at once")

  -- Blockwise: nothing.
  reset()
  keys("2G<C-v>j")
  settle()
  check(#requests() == 0 and not has_hint(), "blockwise sends nothing and shows nothing")

  -- Insert mode: the hint goes at once and nothing is sent.
  reset()
  keys("3G")
  check(wait(has_hint), "a hint before insert mode")
  local before = #requests()
  keys("A")
  check(not has_hint(), "insert mode takes the hint away at once")
  keys(" 3")
  settle()
  check(#requests() == before and not has_hint(), "insert mode sends nothing")
  keys("<Esc>")
  check(wait(has_hint), "a hint again after insert mode")
  same(requests()[#requests()].params.range, r(2, 0, 2, 11), "the request has the new text of the line")
  vim.cmd("silent undo")
  sleep(10)
  check(not has_hint(), "undo takes the hint away at once")
  check(wait(has_hint), "a hint after undo")

  -- An edit in normal mode on another line also takes the hint away.
  reset()
  keys("2G")
  check(wait(has_hint), "a hint before the edit")
  keys("jddk")
  check(not has_hint(), "an edit takes the hint away")
  vim.cmd("silent undo")
  settle()

  -- At most one request waits. A reply for an old line is not shown, and
  -- the newest state is asked after it.
  reset()
  reply = hold
  keys("2G")
  check(wait(function()
    return #held == 1
  end), "a request waits")
  keys("j")
  settle()
  check(#held == 1, "no second request while one waits")
  held[1].respond(nil, { before = "(ptr)", after = "(old)" })
  check(wait(function()
    return #held == 2
  end), "the new line is asked after the reply")
  check(not has_hint(), "the old reply is not shown")
  same(held[2].params.range, r(2, 0, 2, 9), "the second request is for the current line")
  held[2].respond(nil, { before = "(ptr)", after = "(new)" })
  check(wait(has_hint) and hint().text == "-- (ptr) -> (new)" and hint().row == 2, "the reply of the current line shows")

  -- A waits, the delay of B ends, then a move to C. The reply of A does not
  -- send C before the delay of C, and B is never sent.
  reset()
  reply = hold
  keys("2G")
  check(wait(function()
    return #held == 1
  end), "request A waits")
  keys("j")
  sleep(DELAY * 2)
  check(#held == 1, "the delay of B ends while A waits")
  local t_c = vim.uv.now()
  keys("5G")
  held[1].respond(nil, { before = "(ptr)", after = "(A)" })
  sleep(DELAY / 2)
  check(#held == 1, "the reply of A does not send C before the delay of C")
  check(wait(function()
    return #held == 2
  end), "C is sent after its delay")
  same(held[2].params.range, r(4, 0, 4, 11), "the request after A is C, not B")
  check(held[2].time - t_c >= DELAY, "C waits its whole delay: " .. (held[2].time - t_c) .. " ms")
  check(not has_hint(), "the reply of A is not shown on C")
  settle()
  check(#held == 2, "B is never sent")
  held[2].respond(nil, { before = "(ptr)", after = "(C)" })
  check(wait(has_hint) and hint().text == "-- (ptr) -> (C)" and hint().row == 4, "the reply of C shows")

  -- A timeout cancels A, frees the slot and sends the state that waits,
  -- without a key. A late reply of A does nothing.
  ghost.timeout = 200
  reset()
  reply = hold
  keys("2G")
  check(wait(function()
    return #held == 1
  end), "request A waits for the timeout")
  keys("j")
  sleep(DELAY * 2)
  check(#held == 1, "B waits for the slot")
  check(wait(function()
    return #held == 2
  end, 1000), "after the timeout B is sent without a key")
  check(held[2].time - held[1].time >= ghost.timeout - 5,
    "B is sent at the timeout: " .. (held[2].time - held[1].time) .. " ms")
  same(held[2].params.range, r(2, 0, 2, 9), "the request at the timeout is B")
  check(#vim.tbl_filter(function(e)
    return e.method == "$/cancelRequest" and e.params.id == held[1].id
  end, log) == 1, "the timeout cancels A")
  check(count_active() == 1, "one active request after the timeout")
  held[1].respond(nil, { before = "(ptr)", after = "(late)" })
  sleep(20)
  check(not has_hint(), "a late reply of A is not shown")
  keys("k")
  sleep(DELAY * 2)
  check(#held == 2, "a late reply of A does not free the slot of B")
  held[2].respond(nil, { before = "(ptr)", after = "(B)" })
  check(wait(function()
    return #held == 3
  end), "the state that waited is sent after the reply of B")
  check(not has_hint(), "the reply of B is not shown on another line")
  same(held[3].params.range, r(1, 0, 1, 18), "the request after B is for the current line")
  held[3].respond(nil, { before = "(ptr)", after = "(now)" })
  check(wait(has_hint) and hint().text == "-- (ptr) -> (now)", "the reply of the current line shows")

  -- A timeout of the current state: no new request for it, and the slot
  -- is free for the next state.
  reset()
  reply = hold
  keys("2G")
  check(wait(function()
    return #held == 1
  end), "a request waits for the timeout")
  sleep(ghost.timeout + DELAY * 3)
  check(#held == 1 and not has_hint(), "no new request for a state with a timeout")
  check(count_active() == 0, "the request with a timeout is cancelled")
  keys("j")
  check(wait(function()
    return #held == 2
  end), "the next state is sent after the timeout")
  held[2].respond(nil, { before = "(ptr)", after = "(next)" })
  check(wait(has_hint) and hint().text == "-- (ptr) -> (next)", "the reply after a timeout shows")
  ghost.timeout = 10000

  -- A change of the text before the reply.
  reset()
  reply = hold
  keys("2G")
  check(wait(function()
    return #held == 1
  end), "a request before the change")
  vim.api.nvim_buf_set_lines(buf, 5, 5, false, { "    1 pop" })
  held[1].respond(nil, { before = "(ptr)", after = "(old)" })
  sleep(20)
  check(not has_hint(), "a reply after a change is not shown")
  vim.api.nvim_buf_set_lines(buf, 0, -1, false, SRC)
  settle()

  -- Another buffer before the reply.
  local other = vim.api.nvim_create_buf(true, false)
  vim.api.nvim_buf_set_lines(other, 0, -1, false, { "    7 true pop" })
  reset()
  reply = hold
  keys("2G")
  check(wait(function()
    return #held == 1
  end), "a request before the buffer changes")
  vim.api.nvim_set_current_buf(other)
  held[1].respond(nil, { before = "(ptr)", after = "(old)" })
  sleep(20)
  check(not has_hint(), "a reply for another buffer is not shown")
  keys("jk")
  settle()
  check(#held == 1, "a buffer without stackls sends nothing")
  vim.api.nvim_set_current_buf(buf)

  -- Another window with the same buffer before the reply.
  reset()
  reply = hold
  keys("2G")
  check(wait(function()
    return #held == 1
  end), "a request before the window changes")
  local first = vim.api.nvim_get_current_win()
  vim.cmd("split")
  local second = vim.api.nvim_get_current_win()
  held[1].respond(nil, { before = "(ptr)", after = "(old)" })
  sleep(20)
  check(not has_hint(), "a reply for another window is not shown")
  reply = stacks
  check(wait(has_hint), "a hint in the new window")
  if vim.api.nvim__ns_get ~= nil then
    same(vim.api.nvim__ns_get(ghost.ns).wins, { second }, "the hint is only in the window of the request")
  end
  vim.api.nvim_set_current_win(first)
  check(not has_hint(), "the hint goes at once in another window")
  vim.cmd("only")
  settle()

  check(max_active == 1, "never more than one active ghost request, got " .. max_active)

  -- The popup of the visual key works while a ghost request waits, and a
  -- hint does not close the popup.
  range.setup({ key = "K" })
  check(xmap(buf).desc == range.desc, "visual K after range.setup")
  reset()
  reply = hold
  keys("2G")
  check(wait(function()
    return #held == 1
  end), "a ghost request waits")
  keys("0wveK")
  check(wait(function()
    return #held == 2
  end), "visual K sends its request at once")
  same(held[2].params.range, r(1, 4, 1, 10), "range of visual K")
  held[2].respond(nil, { before = "(ptr)", after = "(ptr, int, bool)" })
  local function floats()
    local out = {}
    for _, w in ipairs(vim.api.nvim_list_wins()) do
      if vim.api.nvim_win_get_config(w).relative ~= "" then
        table.insert(out, vim.api.nvim_buf_get_lines(vim.api.nvim_win_get_buf(w), 0, -1, false))
      end
    end
    return out
  end
  check(wait(function()
    return #floats() == 1
  end), "the popup opens while a ghost request waits")
  held[1].respond(nil, { before = "(ptr)", after = "(ghost)" })
  check(wait(has_hint) and hint().text == "-- (ptr) -> (ghost)", "the ghost hint shows with the popup")
  same(floats(), { { "before: (ptr)", "after:  (ptr, int, bool)" } }, "the hint does not close the popup")
  check(xmap(buf, "n").desc ~= range.desc, "normal K is not changed")
  -- The popup request was the second one. Count the ghost requests again.
  reset()
  max_active = count_active()

  -- Errors show nothing and no message.
  reset()
  reply = function(_, respond)
    vim.schedule(function()
      respond({ code = -32603, message = "boom" }, nil)
    end)
  end
  keys("2G")
  settle()
  check(#requests() == 1 and not has_hint() and #notes == 0, "an error shows nothing")

  -- Detach: the hint goes, and a reply after it is ignored.
  reset()
  keys("3G")
  check(wait(has_hint), "a hint before the detach")
  local sent = #requests()
  vim.lsp.buf_detach_client(buf, id)
  check(not has_hint(), "the detach takes the hint away")
  keys("2G")
  settle()
  check(#requests() == sent and not has_hint(), "nothing is sent after the detach")
  vim.lsp.buf_attach_client(buf, id)
  check(wait(has_hint), "a hint again after a new attach")
  reset()
  reply = hold
  keys("3G")
  check(wait(function()
    return #held == 1
  end), "a request before the detach")
  vim.lsp.buf_detach_client(buf, id)
  held[1].respond(nil, { before = "(ptr)", after = "(old)" })
  settle()
  check(not has_hint(), "a reply after the detach is ignored")

  vim.lsp.buf_attach_client(buf, id)
  sleep(20)

  -- Detach and attach again before the old reply. The old request is
  -- cancelled, the same line of the same client is asked again, and the
  -- old reply does not change the new request.
  local function cancelled(rid)
    return #vim.tbl_filter(function(e)
      return e.method == "$/cancelRequest" and e.params.id == rid
    end, log)
  end
  local function reattach()
    vim.lsp.buf_detach_client(buf, id)
    vim.lsp.buf_attach_client(buf, id)
  end
  -- The old reply comes before the new request.
  reset()
  reply = hold
  keys("3G")
  check(wait(function()
    return #held == 1
  end), "a request before the new attach")
  reattach()
  check(not has_hint(), "no hint after the new attach")
  check(cancelled(held[1].id) == 1, "the new attach cancels the old request")
  held[1].respond(nil, { before = "(ptr)", after = "(old)" })
  sleep(20)
  check(not has_hint(), "the old reply is not shown after the new attach")
  check(wait(function()
    return #held == 2
  end), "the same line is asked again after the new attach")
  same(held[2].params.range, held[1].params.range, "the new request is for the same line")
  held[2].respond(nil, { before = "(ptr)", after = "(new)" })
  check(wait(has_hint) and hint().text == "-- (ptr) -> (new)", "the new reply shows")
  -- The old reply comes while the new request waits.
  reset()
  reply = hold
  keys("3G")
  check(wait(function()
    return #held == 1
  end), "a request before the second new attach")
  reattach()
  check(wait(function()
    return #held == 2
  end), "a new request after the second new attach")
  held[1].respond(nil, { before = "(ptr)", after = "(old)" })
  sleep(20)
  check(not has_hint(), "the old reply does not show while the new request waits")
  check(count_active() == 1, "the new request is the one active request")
  keys("k")
  sleep(DELAY * 2)
  check(#held == 2, "the old reply does not free the slot of the new request")
  keys("j")
  sleep(20)
  held[2].respond(nil, { before = "(ptr)", after = "(new)" })
  check(wait(has_hint) and hint().text == "-- (ptr) -> (new)" and hint().row == 2,
    "the reply of the new request shows")
  settle()
  check(#held == 2, "no request after the new reply for the same line")
  -- A reason, then a new attach: the same line is asked again.
  reset()
  keys("5G")
  settle()
  check(#requests() == 1 and not has_hint(), "a reason before the new attach")
  reattach()
  settle()
  check(#requests() == 2, "the line with a reason is asked again after the new attach")

  -- A stackls without stack/stackRange: nothing, and no more requests.
  reset()
  reply = function(_, respond)
    vim.schedule(function()
      respond({ code = -32601, message = "Method not found" }, nil)
    end)
  end
  keys("2G")
  settle()
  check(#requests() == 1 and not has_hint() and #notes == 0, "method not found shows nothing")
  keys("j")
  settle()
  check(#requests() == 1, "no more requests to a server without stack/stackRange")

  check(max_active <= 1, "never more than one active ghost request after the popup, got " .. max_active)

  vim.lsp.get_client_by_id(id):stop(true)
  check(wait(function()
    return #vim.lsp.get_clients({ bufnr = buf }) == 0
  end), "mock stackls stops")
  check(not has_hint(), "no hint after the stop")
  ghost.disable()
  vim.cmd("qall!")
end

co = coroutine.create(main)
-- Start after the startup, when the main loop reads keys.
vim.defer_fn(function()
  local ok, err = coroutine.resume(co)
  if not ok then
    fail(debug.traceback(co, tostring(err)))
  end
end, 10)
