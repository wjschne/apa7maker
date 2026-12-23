-- word-import.lua: a pandoc filter for the paper apa7maker is given in Word.
--
-- It takes the title, the abstract and the keywords out of the text, so that
-- the app can put them in its own boxes, takes out what apaquarto makes for
-- itself (Word's table of contents, headings with nothing in them), gives
-- the reference list its place, and counts what is left to do by hand.
--
-- What it found goes back to the app as JSON, in a comment on the first line
-- of the document, which www/word-import.js reads and takes off again. It
-- runs after readable-keys.lua, word-citations.lua and word-floats.lua, and
-- is no part of the apaquarto extension.
--
-- It is careful in one direction: what it is not sure of it leaves in the
-- text, since a line too many is seen and a line lost is not.

local str = pandoc.utils.stringify

-- The text of something, with Word's fixed spaces as plain ones
local function text_of(el)
  return (str(el):gsub("\u{a0}", " "):gsub("%s+", " "):gsub("^ ", ""):gsub(" $", ""))
end

-- Text to compare: no case and no punctuation
local function plain(text)
  return (pandoc.text.lower(text):gsub("%p", ""):gsub("%s+", " "):gsub("^ ", ""):gsub(" $", ""))
end

local function words_in(text)
  local count = 0
  for _ in text:gmatch("%S+") do count = count + 1 end
  return count
end

-- A paragraph that is bold from end to end, as a typed title or heading is
local function all_bold(block)
  if block.t ~= "Para" and block.t ~= "Plain" then return false end
  local bold = false
  for _, inline in ipairs(block.content) do
    if inline.t == "Strong" then
      bold = true
    elseif inline.t ~= "Space" and inline.t ~= "SoftBreak"
        and inline.t ~= "LineBreak" then
      return false
    end
  end
  return bold
end

-- "Table 1", "Figure A2.": the number of a float, on a line of its own or
-- with its title after it
local function float_title(text)
  return text:match("^Table %u?%d") or text:match("^Figure %u?%d")
    or text:match("^Fig%. %u?%d")
end

-- A line of Word's own table of contents: a link to a place in the document
-- and nothing else
local function contents_line(block)
  if block.t ~= "Para" and block.t ~= "Plain" then return false end
  local link = false
  for _, inline in ipairs(block.content) do
    if inline.t == "Link" and inline.target:sub(1, 1) == "#" then
      link = true
    elseif inline.t ~= "Space" then
      return false
    end
  end
  return link
end

local contents_titles = {
  ["contents"] = true, ["table of contents"] = true,
  ["list of tables"] = true, ["list of figures"] = true,
}
local reference_titles = {
  ["references"] = true, ["reference list"] = true, ["bibliography"] = true,
  ["works cited"] = true, ["references cited"] = true,
}

local function markdown(blocks)
  return (pandoc.write(pandoc.Pandoc(blocks), "markdown",
    { wrap_text = "none" }):gsub("%s+$", ""))
end

-- The blocks without the ones a test says to leave out, and how many those were
local function without(blocks, test)
  local kept, dropped = pandoc.Blocks({}), 0
  for i, block in ipairs(blocks) do
    if test(block, i) then dropped = dropped + 1 else kept:insert(block) end
  end
  return kept, dropped
end

local function first_header(blocks)
  for i, block in ipairs(blocks) do
    if block.t == "Header" then return i end
  end
end

function Pandoc(doc)
  local found = {}
  local blocks = doc.blocks

  -- What word-citations.lua made of the typed citations, if there was a .bib
  -- file to look them up in
  local typed = doc.meta["apa7maker-citations"]
  typed = typed and pandoc.json.decode(str(typed), false) or { live = 0, matched = 0 }
  found.typed = typed

  -- Word's table of contents, and then headings with nothing in them --------
  blocks, found.contents = without(blocks, contents_line)
  blocks, found.empty = without(blocks, function(block)
    return block.t == "Header" and text_of(block) == ""
      and not str(block):find("%S") and #block.content:filter(function(x)
        return x.t ~= "Space" and x.t ~= "LineBreak" and x.t ~= "SoftBreak"
          and x.t ~= "Span"
      end) == 0
  end)
  -- A list of tables or figures that was typed goes with its heading
  local listing = false
  blocks = without(blocks, function(block)
    local text = text_of(block)
    if plain(text) == "list of tables" or plain(text) == "list of figures" then
      listing = true
      return false
    end
    listing = listing and block.t == "Para" and float_title(text) ~= nil
    return listing
  end)
  blocks = without(blocks, function(block, i)
    local after = blocks[i + 1]
    return block.t == "Header" and contents_titles[plain(text_of(block))]
      and (after == nil or after.t == "Header")
  end)

  -- The title: Word's Title style, which pandoc puts in the metadata, or the
  -- first paragraph on the title page that is all in bold -------------------
  if doc.meta.title then found.title = text_of(doc.meta.title) end
  if doc.meta.subtitle then found.subtitle = text_of(doc.meta.subtitle) end
  if not found.title or found.title == "" then
    found.title = nil
    local last = math.min((first_header(blocks) or 16) - 1, 15, #blocks)
    for i = 1, last do
      local text = text_of(blocks[i])
      if all_bold(blocks[i]) and words_in(text) > 1 and not float_title(text)
          and plain(text) ~= "author note" then
        found.title = text
        blocks:remove(i)
        break
      end
    end
  end
  -- The title is typed again over the first page of the text, where
  -- apaquarto sets it for itself
  if found.title then
    local title = plain(found.title)
    blocks = without(blocks, function(block, i)
      return i <= 60 and (block.t == "Header" or block.t == "Para")
        and plain(text_of(block)) == title
    end)
  end

  -- The abstract, under a line that says so ----------------------------------
  if doc.meta.abstract then
    local held = doc.meta.abstract
    local kind = pandoc.utils.type(held)
    found.abstract = markdown(kind == "Blocks" and held
      or pandoc.Blocks({ pandoc.Para(held) }))
  else
    for i = 1, math.min(#blocks, 100) do
      if (blocks[i].t == "Header" or blocks[i].t == "Para")
          and plain(text_of(blocks[i])) == "abstract" then
        local taken, ended = pandoc.Blocks({}), false
        for j = i + 1, math.min(#blocks, i + 5) do
          local block, text = blocks[j], text_of(blocks[j])
          if block.t ~= "Para" or all_bold(block)
              or text:match("^[Kk][Ee][Yy] ?[Ww][Oo][Rr][Dd]") then
            ended = true
            break
          end
          taken:insert(block)
        end
        -- With no sign of where it ends, only its first paragraph: the ones
        -- after it may be the paper's
        if not ended and i + #taken < #blocks then
          taken = pandoc.Blocks({ taken[1] })
        end
        if #taken > 0 then
          found.abstract = markdown(taken)
          blocks = without(blocks, function(_, k)
            return k >= i and k <= i + #taken
          end)
        end
        break
      end
    end
  end

  -- The keywords ---------------------------------------------------------------
  for i = 1, math.min(#blocks, 100) do
    local list = blocks[i].t == "Para" and text_of(blocks[i])
      :match("^[Kk][Ee][Yy] ?[Ww][Oo][Rr][Dd][Ss]? ?[:.] ?(.+)$")
    if list then
      found.keywords = pandoc.List({})
      for word in list:gsub("%.$", ""):gmatch("[^,;]+") do
        word = word:gsub("^%s+", ""):gsub("%s+$", "")
        if word ~= "" then found.keywords:insert(word) end
      end
      blocks:remove(i)
      break
    end
  end

  -- What is left of the title page
  local start = first_header(blocks)
  found.before_heading = start and start - 1 or 0

  -- The citations, and the place of the reference list -------------------------
  found.citations = 0
  blocks:walk { Cite = function(cite)
    for _, citation in ipairs(cite.citations) do
      -- word-floats.lua has made the mentions of tables and figures into these
      if not citation.id:find("^tbl%-") and not citation.id:find("^fig%-") then
        found.citations = found.citations + 1
      end
    end
  end }
  local refs, appendix
  for i, block in ipairs(blocks) do
    if block.t == "Header" then
      local text = plain(text_of(block))
      if reference_titles[text] then refs = i end
      if not appendix and text:match("^appendix") then appendix = i end
    end
  end
  -- Typed citations are looked for in the text, not in a typed list
  local text_ends = refs or #blocks + 1
  if found.citations > 0 then
    -- As text, because pandoc leaves an empty Div out at the end of a document
    local place = pandoc.RawBlock("markdown", "::: {#refs}\n:::")
    if refs and (blocks[refs + 1] == nil or blocks[refs + 1].t == "Header") then
      blocks:insert(refs + 1, place)
    elseif refs then
      found.typed_references = true
      -- With the citations looked up, the old list is only there to be
      -- compared with the new one, which goes over it
      if typed.sources then
        blocks:insert(refs + 1, place)
        found.both_lists = true
      end
    else
      local at = appendix or #blocks + 1
      blocks:insert(at, pandoc.Header(1, "References"))
      blocks:insert(at + 1, place)
      text_ends = at
    end
  elseif refs then
    found.typed_references = true
  end

  -- What is left to do by hand ---------------------------------------------------
  found.tables, found.figures, found.typed_citations, found.mentions = 0, 0, 0, 0
  -- The ones word-floats.lua gave their titles, which only want checking
  found.titled = pandoc.List({})
  for _, block in ipairs(blocks) do
    local label = block.t == "Div" and block.identifier:find("^tbl%-") and block.identifier
      or block.t == "RawBlock" and block.text:match("{#(fig%-[%w%-]+)")
    if label then found.titled:insert(label) end
    if label and block.t == "Div" then found.tables = found.tables - 1 end
  end
  found.bold_headings = pandoc.List({})
  found.chapters, found.appendices = pandoc.List({}), pandoc.List({})
  blocks:walk {
    Table = function() found.tables = found.tables + 1 end,
    Image = function() found.figures = found.figures + 1 end,
  }
  for i, block in ipairs(blocks) do
    local text = text_of(block)
    if block.t == "Header" then
      if text:lower():match("^chapter %w+") then found.chapters:insert(text) end
      if text:lower():match("^appendix") then found.appendices:insert(text) end
    elseif block.t == "Para" and all_bold(block) and not float_title(text)
        and words_in(text) <= 12 and i > found.before_heading then
      found.bold_headings:insert(text)
    end
    if block.t ~= "Header" and block.t ~= "Table" and block.t ~= "Figure"
        and not float_title(text) and i < text_ends then
      local typed = text_of(pandoc.Div({ block }):walk {
        Cite = function() return {} end
      })
      for _ in typed:gmatch("%f[%a]Table %u?%d") do
        found.mentions = found.mentions + 1
      end
      for _ in typed:gmatch("%f[%a]Fig[ure.]+ %u?%d") do
        found.mentions = found.mentions + 1
      end
      for inside in typed:gmatch("%(([^()]*)%)") do
        if inside:match("^[12][089]%d%d%l?$")
            or inside:match("%a.*, [12][089]%d%d%l?%f[%W]")
            or inside:match("^[12][089]%d%d%l?, pp?%.") then
          found.typed_citations = found.typed_citations + 1
        end
      end
    end
  end

  -- Inside a comment, so nothing in it may end one
  local json = pandoc.json.encode(found):gsub(">", "\\u003e")
  blocks:insert(1, pandoc.RawBlock("markdown", "<!--apa7maker " .. json .. "-->"))
  return pandoc.Pandoc(blocks)
end
