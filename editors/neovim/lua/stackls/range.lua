-- Stack types before and after a visual selection, from the custom request
-- `stack/stackRange` of stackls (see docs/stackls.md).
--
--   require("stackls.range").setup({ key = "K" })
--
-- setup() maps `key` in visual mode (`:xmap`) in each buffer where the client
-- `stackls` attaches, and removes that mapping when the last `stackls`
-- client detaches. Normal mode and other buffers do not change.

local M = {}

M.method = "stack/stackRange"
M.client_name = "stackls"
M.focus_id = "stack/stackRange"

M.messages = {
  blockwise = "blockwise selection is not supported",
  no_client = "stackls is not attached to this buffer",
  not_supported = "this stackls does not support stack/stackRange",
  no_result = "stackls gave no stacks",
}

-- Length in bytes and in UTF-16 code units of the character at byte i
-- (1-based) of s. An invalid byte is one character of one unit.
local function char_at(s, i)
  local b = s:byte(i)
  local len, units = 1, 1
  if b >= 0xF0 and b <= 0xF4 then
    len, units = 4, 2
  elseif b >= 0xE0 and b < 0xF0 then
    len = 3
  elseif b >= 0xC2 and b < 0xE0 then
    len = 2
  end
  for k = 1, len - 1 do
    local c = s:byte(i + k)
    if c == nil or c < 0x80 or c > 0xBF then
      return 1, 1
    end
  end
  return len, units
end

--- The byte span [first, last) (0-based) of the character that has byte
--- `byte` (0-based) of `line`, as the cursor of Neovim sees it: a base
--- character with its composing characters, or a grapheme cluster such as
--- an emoji with ZWJ, is one character.
function M.char_span(line, byte)
  if byte >= #line then
    return #line, #line
  end
  local k = vim.fn.charidx(line, byte)
  local first, last = vim.fn.byteidx(line, k), vim.fn.byteidx(line, k + 1)
  if first < 0 or first > byte then
    first = byte
  end
  if last < 0 or last <= byte then
    last = #line
  end
  return first, last
end

--- The UTF-16 code units of the first `byte` bytes of `line`.
function M.utf16(line, byte)
  local i, n = 1, 0
  while i <= byte and i <= #line do
    local len, units = char_at(line, i)
    i, n = i + len, n + units
  end
  return n
end

local function before(a, b)
  return a.lnum < b.lnum or (a.lnum == b.lnum and a.col < b.col)
end

--- The LSP range of a visual selection, or nil and a reason.
---
--- mode: "v", "V" or "\22" (CTRL-V). a, b: the two ends in any order, as
--- `{ lnum = 1-based line, col = 1-based byte column }` from getpos(). A
--- column after the last character is the end of the line. selection: the
--- value of 'selection'; "old" is as "inclusive". get_line(lnum): the text
--- of a 1-based line.
---
--- The column, not curswant, tells where an end is. After `$` the column is
--- after the line with "inclusive" and "exclusive", but on the last
--- character with "old", also when that end is the start (`G$vk`).
---
--- The range has 0-based lines and UTF-16 characters, and the end is not in
--- the range. A characterwise end after the end of a line, and the end of a
--- linewise selection, is the end of the line.
function M.range(mode, a, b, selection, get_line)
  if mode == "\22" then
    return nil, M.messages.blockwise
  end
  if before(b, a) then
    a, b = b, a
  end
  local first, last = get_line(a.lnum), get_line(b.lnum)
  local function at_eol(p, line)
    return p.col - 1 >= #line
  end
  local function eol(p, line)
    return { line = p.lnum - 1, character = M.utf16(line, #line) }
  end

  if mode == "V" then
    return { start = { line = a.lnum - 1, character = 0 }, ["end"] = eol(b, last) }
  end

  local start
  if at_eol(a, first) then
    start = eol(a, first)
  else
    local s = M.char_span(first, a.col - 1)
    start = { line = a.lnum - 1, character = M.utf16(first, s) }
  end

  local stop
  if at_eol(b, last) then
    stop = eol(b, last)
  else
    local s, e = M.char_span(last, b.col - 1)
    -- 'selection' exclusive leaves out the last character, but one
    -- character when both ends are the same position.
    local same = a.lnum == b.lnum and a.col == b.col
    if selection == "exclusive" and not same then
      e = s
    end
    stop = { line = b.lnum - 1, character = M.utf16(last, e) }
  end
  return { start = start, ["end"] = stop }
end

--- The lines of the popup for a result, or nil.
function M.lines(result)
  if type(result) ~= "table" then
    return nil
  end
  if type(result.before) == "string" and type(result.after) == "string" then
    return { "before: " .. result.before, "after:  " .. result.after }
  end
  if type(result.reason) == "string" then
    return { result.reason }
  end
  return nil
end

local function notify(msg, level)
  vim.notify("stackls: " .. msg, level or vim.log.levels.WARN)
end

M.show = function(lines)
  -- focus = false: a new reply replaces the popup and does not enter it.
  vim.lsp.util.open_floating_preview(lines, "", { focus_id = M.focus_id, focus = false })
end

--- The first stackls client of `buf`, or nil.
function M.client(buf)
  return vim.lsp.get_clients({ bufnr = buf, name = M.client_name })[1]
end

--- The params of the request for `range` of `buf`, with the version of the
--- buffer.
function M.params(buf, range)
  return {
    textDocument = {
      uri = vim.uri_from_bufnr(buf),
      version = vim.lsp.util.buf_versions[buf],
    },
    range = range,
  }
end

local function getter(buf)
  return function(lnum)
    return vim.api.nvim_buf_get_lines(buf, lnum - 1, lnum, false)[1] or ""
  end
end

--- The LSP range of the whole line `lnum` (1-based) of `buf`.
function M.line_range(buf, lnum)
  local p = { lnum = lnum, col = 1 }
  return (M.range("V", p, p, vim.o.selection, getter(buf)))
end

--- The LSP range of the visual selection of the current window, which shows
--- `buf`, in visual mode `mode` ("v", "V" or "\22"), or nil and a reason.
--- Call it in visual mode: getpos("v") is the other end of the selection.
function M.visual_range(buf, mode)
  local v, cur = vim.fn.getpos("v"), vim.fn.getcurpos()
  local a = { lnum = v[2], col = v[3] }
  local b = { lnum = cur[2], col = cur[3] }
  return M.range(mode, a, b, vim.o.selection, getter(buf))
end

-- The latest request. A reply of an older request is ignored.
local latest = 0
-- The buffer and the client of the latest request.
local latest_buf, latest_client

--- Makes the reply of a request in `buf` (to the client `client_id`, or to
--- any client when it is nil) that is not answered yet stale.
function M.forget(buf, client_id)
  if latest_buf == buf and (client_id == nil or client_id == latest_client) then
    latest = latest + 1
    latest_buf, latest_client = nil, nil
  end
end

--- Sends the request for `range` of `buf` and shows the reply. A reply is
--- ignored when a newer request was sent, the buffer changed, it is not
--- the current buffer any more, or the client detached from it.
function M.request(buf, range)
  local client = M.client(buf)
  if client == nil then
    notify(M.messages.no_client)
    return
  end
  latest = latest + 1
  latest_buf, latest_client = buf, client.id
  local token, client_id = latest, client.id
  local tick = vim.api.nvim_buf_get_changedtick(buf)
  local params = M.params(buf, range)
  local function stale()
    return token ~= latest
      or not vim.api.nvim_buf_is_valid(buf)
      or vim.api.nvim_buf_get_changedtick(buf) ~= tick
      or vim.api.nvim_get_current_buf() ~= buf
      or not vim.lsp.buf_is_attached(buf, client_id)
  end
  -- Client:request sends the pending changes of buf first.
  local ok = client:request(M.method, params, function(err, result)
    if stale() then
      return
    end
    if err ~= nil then
      if err.code == -32601 then -- MethodNotFound: an older stackls
        notify(M.messages.not_supported)
      else
        notify(M.method .. ": " .. tostring(err.message), vim.log.levels.ERROR)
      end
      return
    end
    local lines = M.lines(result)
    if lines == nil then
      notify(M.messages.no_result)
      return
    end
    M.show(lines)
  end, buf)
  if not ok then
    notify(M.messages.no_client)
  end
end

--- The handler of the visual mapping: reads the selection of the current
--- window, leaves visual mode and sends the request.
function M.visual()
  local buf = vim.api.nvim_get_current_buf()
  local range, reason = M.visual_range(buf, vim.fn.mode())
  vim.cmd("normal! " .. vim.keycode("<Esc>"))
  if range == nil then
    notify(reason)
    return
  end
  M.request(buf, range)
end

M.desc = "stackls: stack types before and after the selection"

-- The mappings of attach(): owned[buf][lhsraw] = { lhs = LHS, callback = FN }.
-- LHS is the resolved key (after <Leader>), so detach() finds it also when
-- mapleader changed. FN is a new function for each mapping: a mapping of the
-- user, also with the same description, has another callback.
local owned = {}

local function xmaparg(buf, lhs)
  return vim.api.nvim_buf_call(buf, function()
    return vim.fn.maparg(lhs, "x", false, true)
  end)
end

local function is_owned(buf, entry)
  local map = xmaparg(buf, entry.lhs)
  return map.buffer == 1 and map.callback == entry.callback
end

--- Maps `key` (default "K") in visual mode in buffer `buf`. A buffer-local
--- visual mapping of `key` that is not from this module stays.
function M.attach(buf, key)
  key = key or "K"
  local mine = owned[buf] or {}
  local map = xmaparg(buf, key)
  if map.buffer == 1 then
    -- Ours from an earlier attach, or the user's: keep it.
    return
  end
  local callback = function()
    M.visual()
  end
  vim.keymap.set("x", key, callback, { buffer = buf, desc = M.desc })
  map = xmaparg(buf, key)
  mine[map.lhsraw] = { lhs = map.lhs, callback = callback }
  owned[buf] = mine
end

--- Removes the mappings of attach() from `buf`, and only those: a mapping
--- of the user that replaced one stays.
function M.detach(buf)
  M.forget(buf)
  local mine = owned[buf]
  owned[buf] = nil
  if mine == nil or not vim.api.nvim_buf_is_valid(buf) then
    return
  end
  for _, entry in pairs(mine) do
    if is_owned(buf, entry) then
      vim.api.nvim_buf_del_keymap(buf, "x", entry.lhs)
    end
  end
end

local function is_stackls(id)
  local client = vim.lsp.get_client_by_id(id)
  return client ~= nil and client.name == M.client_name
end

--- Calls attach() for each buffer where the client stackls attaches, and
--- for the buffers where it is attached now. When the last stackls client
--- of a buffer detaches, calls detach().
function M.setup(opts)
  local key = (opts or {}).key or "K"
  local group = vim.api.nvim_create_augroup("stackls.range", { clear = true })
  vim.api.nvim_create_autocmd("LspAttach", {
    group = group,
    callback = function(args)
      if is_stackls(args.data.client_id) then
        M.attach(args.buf, key)
      end
    end,
  })
  vim.api.nvim_create_autocmd("LspDetach", {
    group = group,
    callback = function(args)
      if not is_stackls(args.data.client_id) then
        return
      end
      -- The client that detaches is still attached in LspDetach.
      M.forget(args.buf, args.data.client_id)
      for _, client in ipairs(vim.lsp.get_clients({ bufnr = args.buf, name = M.client_name })) do
        if client.id ~= args.data.client_id then
          return
        end
      end
      M.detach(args.buf)
    end,
  })
  for _, client in ipairs(vim.lsp.get_clients({ name = M.client_name })) do
    for buf in pairs(client.attached_buffers) do
      M.attach(buf, key)
    end
  end
end

return M
