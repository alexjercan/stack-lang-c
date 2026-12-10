-- Ghost stack hints: the stack types before and after the current line or
-- visual selection, as dim virtual text at the end of a line, from the
-- custom request `stack/stackRange` of stackls (see docs/stackls.md).
--
--   require("stackls.ghost").setup({ delay = 300 })
--
-- In a buffer where the client `stackls` is attached:
--
-- - Normal mode asks for the whole current line.
-- - Characterwise and linewise visual mode ask for the selection. The hint
--   is at the end of the last selected line.
-- - Other modes, blockwise visual mode, a reason of the server and errors
--   show nothing.
--
-- The hint is an extmark, not text of the buffer. It goes away at once when
-- the line, the selection, the buffer, the window, the mode or the text
-- changes, or when stackls detaches. A request is sent after a pause of
-- `delay` ms. At most one request waits for a reply. This module adds no
-- mappings and does not change the popup of `stackls.range`.

local range = require("stackls.range")

local M = {}

M.ns = vim.api.nvim_create_namespace("stackls.ghost")
M.hl = "StackRangeGhost"
M.delay = 300
-- After this many ms without a reply, a request is cancelled and its slot
-- is free.
M.timeout = 10000

--- The virtual text for a result, or nil.
function M.text(result)
  if type(result) == "table" and type(result.before) == "string" and type(result.after) == "string" then
    return "-- " .. result.before .. " -> " .. result.after
  end
  return nil
end

-- The buffers with a stackls client: attached[buf] = true.
local attached = {}
-- The clients that answered -32601 (method not found).
local unsupported = {}
-- The state of the last reply that was for the current state, shown or
-- not. No request is sent again for it.
local answered
-- The hint that shows: { buf = BUF, client = ID } or nil.
local shown
-- Each new state starts a generation. gen_key is the state of generation
-- gen. Only the delay timer of generation gen can send a request.
local gen, gen_key = 0, nil
-- The generation whose delay ended while a request waited, or nil. It is
-- sent when the slot is free and it is still the current generation.
local due
-- The one request that waits for a reply, or nil:
-- { key = KEY, client = CLIENT, id = ID, timer = TIMER }.
local pending
local timer
local enabled = false

--- What a hint of the current state is for, or nil when no hint can show:
--- { win, buf, tick, mode, client, line, range }. `line` is the 0-based line
--- of the hint.
function M.key()
  local buf = vim.api.nvim_get_current_buf()
  if not attached[buf] then
    return nil
  end
  local mode = vim.api.nvim_get_mode().mode
  local rg
  if mode == "n" then
    local lnum = vim.api.nvim_win_get_cursor(0)[1]
    local line = vim.api.nvim_buf_get_lines(buf, lnum - 1, lnum, false)[1] or ""
    if not line:find("%S") then
      return nil -- a blank line has no stacks
    end
    rg = range.line_range(buf, lnum)
  elseif mode == "v" or mode == "V" then
    rg = range.visual_range(buf, mode) -- nil for blockwise
  end
  if rg == nil then
    return nil
  end
  local client = range.client(buf)
  if client == nil or unsupported[client.id] then
    return nil
  end
  return {
    win = vim.api.nvim_get_current_win(),
    buf = buf,
    tick = vim.api.nvim_buf_get_changedtick(buf),
    mode = mode,
    client = client.id,
    line = rg["end"].line,
    range = rg,
  }
end

local function same(a, b)
  return a ~= nil and b ~= nil and vim.deep_equal(a, b)
end

--- Removes the hint.
function M.clear()
  if shown ~= nil and vim.api.nvim_buf_is_valid(shown.buf) then
    vim.api.nvim_buf_clear_namespace(shown.buf, M.ns, 0, -1)
  end
  shown, answered = nil, nil
end

local function show(key, text)
  M.clear()
  -- Only in the window of the request, where the API allows it.
  if vim.api.nvim__ns_set ~= nil then
    pcall(vim.api.nvim__ns_set, M.ns, { wins = { key.win } })
  end
  local ok = pcall(vim.api.nvim_buf_set_extmark, key.buf, M.ns, key.line, 0, {
    virt_text = { { text, M.hl } },
    virt_text_pos = "eol",
    hl_mode = "combine",
  })
  if ok then
    shown = { buf = key.buf, client = key.client }
  end
end

local function stop(t)
  if t ~= nil and not t:is_closing() then
    t:stop()
    t:close()
  end
end

-- Frees the slot of request p. Nothing happens when p is not the request
-- that waits.
local function release(p)
  if pending ~= p then
    return false
  end
  pending = nil
  stop(p.timer)
  return true
end

local dispatch

-- Sends the request of generation `due` when the slot is free and no state
-- came after it.
local function kick()
  if pending == nil and due ~= nil then
    local g = due
    due = nil
    if g == gen then
      dispatch()
    end
  end
end

-- Sends the request for the current generation.
dispatch = function()
  local key = M.key()
  if not same(key, gen_key) then
    -- The state changed without an event: start a new pause.
    M.update()
    return
  end
  if same(answered, key) then
    return
  end
  local client = vim.lsp.get_client_by_id(key.client)
  if client == nil then
    return
  end
  local mine = { key = key, client = client }
  pending = mine
  -- Client:request sends the pending changes of the buffer first.
  local ok, id = client:request(range.method, range.params(key.buf, key.range), function(err, result)
    if not release(mine) then
      return -- an old reply: after a timeout or a detach
    end
    if err ~= nil and err.code == -32601 then
      unsupported[key.client] = true
    end
    -- Shown only for the same window, buffer, text, mode, range and client.
    if enabled and same(M.key(), key) then
      local text = err == nil and M.text(result) or nil
      if text ~= nil then
        show(key, text)
      else
        M.clear()
      end
      answered = key
    end
    kick()
  end, key.buf)
  if not ok then
    release(mine)
    return
  end
  if pending == mine then
    mine.id = id
    mine.timer = vim.uv.new_timer()
    mine.timer:start(M.timeout, 0, vim.schedule_wrap(function()
      if not release(mine) then
        return
      end
      pcall(client.cancel_request, client, id)
      -- No new request for the same state: a server that does not answer
      -- gets one request for each state.
      if enabled and same(M.key(), key) then
        answered = key
      end
      kick()
    end))
  end
end

--- The end of the delay of generation g.
local function fire(g)
  if not enabled or g ~= gen then
    return -- a timer of an old generation
  end
  if pending ~= nil then
    due = g
    return
  end
  dispatch()
end

--- Removes the hint at once when it is not for the current state, and
--- starts the delay of a new generation. The same state keeps its delay.
function M.update()
  if not enabled then
    return
  end
  local key = M.key()
  if same(answered, key) or same(gen_key, key) then
    return
  end
  M.clear()
  timer:stop()
  gen, gen_key, due = gen + 1, key, nil
  if key ~= nil then
    local g = gen
    timer:start(M.delay, 0, vim.schedule_wrap(function()
      fire(g)
    end))
  end
end

-- Forgets the state of `buf` with the client `client_id` (or any client
-- when it is nil), at a detach or an unload: the hint, the reply, the
-- request that waits and the generation. A new attach asks again.
local function forget(buf, client_id)
  local function mine(key)
    return key ~= nil and key.buf == buf and (client_id == nil or key.client == client_id)
  end
  if shown ~= nil and shown.buf == buf and (client_id == nil or shown.client == client_id) then
    M.clear()
  end
  if mine(answered) then
    answered = nil
  end
  if pending ~= nil and mine(pending.key) then
    local p = pending
    release(p)
    if p.id ~= nil then
      pcall(p.client.cancel_request, p.client, p.id)
    end
    -- Not now: the client still is attached in LspDetach.
    vim.schedule(kick)
  end
  if mine(gen_key) then
    -- The delay that runs and a state that waits are for the old attach.
    timer:stop()
    gen, gen_key, due = gen + 1, nil, nil
  end
end

local function is_stackls(id)
  local client = vim.lsp.get_client_by_id(id)
  return client ~= nil and client.name == range.client_name
end

--- Shows hints in the buffers of stackls. opts.delay: the pause in ms
--- before a request (default 300). opts.timeout: after this many ms
--- without a reply, the request is cancelled (default 10000).
function M.setup(opts)
  opts = opts or {}
  M.delay = opts.delay or 300
  M.timeout = opts.timeout or 10000
  if timer == nil then
    timer = vim.uv.new_timer()
  end
  enabled = true
  vim.api.nvim_set_hl(0, M.hl, { link = "Comment", default = true })
  local group = vim.api.nvim_create_augroup("stackls.ghost", { clear = true })
  vim.api.nvim_create_autocmd("ColorScheme", {
    group = group,
    callback = function()
      vim.api.nvim_set_hl(0, M.hl, { link = "Comment", default = true })
    end,
  })
  vim.api.nvim_create_autocmd({
    "CursorMoved",
    "ModeChanged",
    "TextChanged",
    "BufEnter",
    "WinEnter",
  }, {
    group = group,
    callback = M.update,
  })
  vim.api.nvim_create_autocmd({ "BufUnload", "BufWipeout" }, {
    group = group,
    callback = function(args)
      attached[args.buf] = nil
      forget(args.buf)
      M.update()
    end,
  })
  vim.api.nvim_create_autocmd("LspAttach", {
    group = group,
    callback = function(args)
      if is_stackls(args.data.client_id) then
        attached[args.buf] = true
        M.update()
      end
    end,
  })
  vim.api.nvim_create_autocmd("LspDetach", {
    group = group,
    callback = function(args)
      if not is_stackls(args.data.client_id) then
        return
      end
      forget(args.buf, args.data.client_id)
      -- The client that detaches is still attached in LspDetach.
      local last = true
      for _, client in ipairs(vim.lsp.get_clients({ bufnr = args.buf, name = range.client_name })) do
        if client.id ~= args.data.client_id then
          last = false
        end
      end
      if last then
        attached[args.buf] = nil
      end
      -- The client is detached after this autocmd. Then ask the next
      -- stackls client, if there is one, after the pause.
      vim.schedule(M.update)
    end,
  })
  for _, client in ipairs(vim.lsp.get_clients({ name = range.client_name })) do
    for buf in pairs(client.attached_buffers) do
      attached[buf] = true
    end
  end
  M.update()
end

--- Removes the hint and the autocmds.
function M.disable()
  enabled = false
  if timer ~= nil then
    timer:stop()
  end
  M.clear()
  if pending ~= nil then
    release(pending)
  end
  gen, gen_key, due = gen + 1, nil, nil
  pcall(vim.api.nvim_del_augroup_by_name, "stackls.ghost")
end

return M
