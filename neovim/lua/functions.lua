function _G.statusline_git_branch()
  if vim.fn.exists("*FugitiveHead") == 1 then
    return vim.fn.FugitiveHead()
  end
  return ""
end

function in_a_git_repo()
  return os.execute("git status >/dev/null 2>/dev/null") == 0
end

function _G.markdown_lines_in_code_block(first, last)
  local ok, parser = pcall(vim.treesitter.get_parser, 0, "markdown")
  if not ok or parser == nil then return false end

  local root = parser:parse()[1]:root()

  for lnum = first, last do
    local node = root:descendant_for_range(lnum - 1, 0, lnum - 1, 0)
    while node do
      local type = node:type()
      if type == "fenced_code_block" or type == "indented_code_block" then
        return true
      end
      node = node:parent()
    end
  end

  return false
end

-- Delimiter pairs whose contents should be shielded from autoformatting.
-- Add a { open = "...", close = "..." } entry to protect more sequences.
_G.markdown_escape_sequences = {
  { open = "{{<", close = ">}}" },
  { open = "{{%", close = "%}}" },
}

-- True if any line in [first, last] sits inside a Hugo-style escape such as
-- {{< ... >}} or {{% ... %}}. These delimiters aren't part of the Markdown
-- grammar, so we pair them ourselves, scanning from the top (a line's state
-- depends on every opener/closer above it) but no further than `last`.
function _G.markdown_lines_in_escape_sequence(first, last)
  local lines = vim.api.nvim_buf_get_lines(0, 0, last, false)
  local closer = nil

  for lnum, text in ipairs(lines) do
    local inside = closer ~= nil    -- region carried over from a previous line?
    local col = 1

    while col <= #text do
      if closer then                -- inside a region: look for its closer
        local _, stop = text:find(closer, col, true)
        if not stop then break end  -- region runs on past the end of this line
        closer, col = nil, stop + 1
      else                          -- outside: open at the earliest opener
        local start, opener
        for _, pair in ipairs(markdown_escape_sequences) do
          local s = text:find(pair.open, col, true)
          if s and (not start or s < start) then start, opener = s, pair end
        end
        if not start then break end
        closer, inside, col = opener.close, true, start + #opener.open
      end
    end

    if inside and lnum >= first then return true end
  end

  return false
end

-- True if any line in [first, last] belongs to YAML-style front matter: a
-- '---' fence that must open on the very first line of the buffer, closed by
-- the next '---'. A '---' anywhere else is a thematic break, not front matter.
function _G.markdown_lines_in_front_matter(first, last)
  if vim.api.nvim_buf_get_lines(0, 0, 1, false)[1] ~= "---" then return false end

  for lnum, text in ipairs(vim.api.nvim_buf_get_lines(0, 1, -1, false)) do
    if text == "---" then return first <= lnum + 1 end
  end

  return false
end

-- True if line `first` sits in a paragraph made up of reference-style link
-- definitions ([label]: destination) -- a list of link targets, not prose, so
-- wrapping it would corrupt the definitions. The cursor's own line is treated
-- leniently: it may be blank (a line just opened with `o`) or a half-typed
-- "[..." so that autoformat doesn't join a new definition onto the block while
-- you are still typing it. A blank cursor line borrows the adjacent block.
function _G.markdown_lines_in_reference_links(first, last)
  local lines = vim.api.nvim_buf_get_lines(0, 0, -1, false)
  local cursor = vim.api.nvim_win_get_cursor(0)[1]

  local function blank(l) return not (lines[l] and lines[l]:match("%S")) end
  local function def(l) return lines[l] ~= nil and lines[l]:match("^%s*%[[^%]]+%]:%s") ~= nil end

  local anchor = first
  if blank(anchor) then
    if def(anchor - 1) then anchor = anchor - 1
    elseif def(anchor + 1) then anchor = anchor + 1
    elseif not blank(anchor - 1) then anchor = anchor - 1
    elseif not blank(anchor + 1) then anchor = anchor + 1
    else return false end
  end

  local top, bottom = anchor, anchor
  while top > 1 and not blank(top - 1) do top = top - 1 end
  while bottom < #lines and not blank(bottom + 1) do bottom = bottom + 1 end

  local found = false
  for lnum = top, bottom do
    if def(lnum) then
      found = true
    elseif not (lnum == cursor and lines[lnum]:match("^%s*%[")) then
      return false
    end
  end

  return found
end

function _G.markdown_lines_protected(first, last)
  return markdown_lines_in_front_matter(first, last)
      or markdown_lines_in_code_block(first, last)
      or markdown_lines_in_escape_sequence(first, last)
      or markdown_lines_in_reference_links(first, last)
end

function _G.markdown_formatexpr()
  local first = vim.v.lnum
  local last  = first + vim.v.count - 1
  return markdown_lines_protected(first, last) and 0 or 1
end

function bootstrap_lazynvim()
  local lazypath = vim.fn.stdpath("data") .. "/lazy/lazy.nvim"
  if not vim.loop.fs_stat(lazypath) then
    vim.fn.system({
      "git",
      "clone",
      "--filter=blob:none",
      "https://github.com/folke/lazy.nvim.git",
      "--branch=stable",
      lazypath
    })
  end
  vim.opt.rtp:prepend(lazypath)
end
