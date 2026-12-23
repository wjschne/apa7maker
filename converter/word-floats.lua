-- word-floats.lua: a pandoc filter that gives the tables and pictures of a
-- Word paper their titles, notes and labels, and links the text to them.
--
-- In a Word file a table's number, title and note are paragraphs like any
-- other. They follow a pattern in most papers:
--
--     Table 1                   or on one line, "Table 1. Means by Group",
--     Means by Group            as a paragraph, a heading, or Word's caption
--     (the table)
--     Note. N = 120.
--     *p < .05.
--
-- Where a paper follows it, the table becomes the block apaquarto reads,
--
--     ::: {#tbl-means-group apa-note="N = 120."}
--
-- and "see Table 1" in the text becomes "see @tbl-means-group". Where it
-- does not, everything is left as it was, and word-import.lua, which runs
-- after this, counts it among what is left to do by hand. Runs after
-- readable-keys.lua, so that a citation in a note has its final key.

local str = pandoc.utils.stringify

-- Letters are spelled out in the patterns below, since %a takes in parts of
-- quotation marks and dashes on some computers.

-- ---- text ----

-- Word's fixed spaces as ordinary ones, so that "Table 1" is always two words
local function plain_spaces(inlines)
  return inlines:walk {
    Str = function(el)
      if not el.text:find("\u{a0}") then return nil end
      local out, first = pandoc.Inlines({}), true
      for piece in (el.text .. "\u{a0}"):gmatch("(.-)\u{a0}") do
        if not first then out:insert(pandoc.Space()) end
        if piece ~= "" then out:insert(pandoc.Str(piece)) end
        first = false
      end
      return out
    end
  }
end

local function text_of(el)
  return (str(el):gsub("\u{a0}", " "):gsub("%s+", " "):gsub("^ ", ""):gsub(" $", ""))
end

local function words_in(text)
  local count = 0
  for _ in text:gmatch("%S+") do count = count + 1 end
  return count
end

local function is_space(el)
  return el.t == "Space" or el.t == "SoftBreak" or el.t == "LineBreak"
end

local function trim(inlines)
  while #inlines > 0 and is_space(inlines[1]) do inlines:remove(1) end
  while #inlines > 0 and is_space(inlines[#inlines]) do inlines:remove(#inlines) end
  return inlines
end

-- Takes the first characters off, however Word split them into runs. Spaces
-- at the front are not counted.
local function take_off(inlines, count)
  local out, left = pandoc.Inlines({}), count
  local started = false
  for _, el in ipairs(inlines) do
    if left <= 0 then
      out:insert(el)
    elseif is_space(el) then
      if started then left = left - 1 end
    elseif el.t == "Str" then
      started = true
      if #el.text > left then
        out:insert(pandoc.Str(el.text:sub(left + 1)))
        left = 0
      else
        left = left - #el.text
      end
    elseif el.content then
      started = true
      local length = #text_of(el)
      if length > left then
        el.content = take_off(el.content, left)
        out:insert(el)
        left = 0
      else
        left = left - length
      end
    else
      out:insert(el)
    end
  end
  return out
end

-- A title that is italic or bold from end to end, without the italics, which
-- apaquarto adds for itself
local function unwrapped(inlines)
  trim(inlines)
  for _, kind in ipairs({ "Span", "Emph", "Strong", "Underline", "Emph", "Strong" }) do
    local all = #inlines > 0
    for _, el in ipairs(inlines) do
      if el.t ~= kind and not is_space(el) then all = false end
    end
    if all then
      local out = pandoc.Inlines({})
      for _, el in ipairs(inlines) do
        if is_space(el) then out:insert(el) else out:extend(el.content) end
      end
      inlines = trim(out)
    end
  end
  return inlines:walk { LineBreak = pandoc.Space, SoftBreak = pandoc.Space }
end

local function markdown(inlines)
  return (pandoc.write(pandoc.Pandoc({ pandoc.Plain(inlines) }), "markdown",
    { wrap_text = "none" }):gsub("%s+$", ""))
end

-- ---- the lines around a table or a picture ----

-- A paragraph that holds only text: anything else is not a title or a note
local function only_text(block)
  if block.t ~= "Para" and block.t ~= "Plain" and block.t ~= "Header" then
    return false
  end
  local fine = true
  pandoc.Div({ block }):walk {
    Image = function() fine = false end,
    Note = function() fine = false end,
    RawInline = function() fine = false end,
  }
  return fine
end

-- "Table 1", "Figure A2", "Fig. 3", "Table 4.1": what is numbered, its
-- number, and how long that is with the punctuation after it
local function numbered(text)
  local kinds = { Table = "tbl", TABLE = "tbl", Figure = "fig", FIGURE = "fig", ["Fig."] = "fig" }
  local word, number, rest = text:match("^([A-Za-z]+%.?) ([A-Z]?%.?%d+[%.%-]?%d*)(.*)$")
  local kind = word and kinds[word]
  if not kind then return nil end
  number = number:gsub("[%.%-]$", function(mark)
    rest = mark .. rest
    return ""
  end)
  -- "Table 10th", "Table 1a"
  if rest:find("^[A-Za-z0-9]") then return nil end
  local mark = rest:match("^%s*[%.:]?%s*")
  local after = rest:sub(#mark + 1)
  return {
    kind = kind, number = number, title = after,
    marked = mark:find("[%.:]") ~= nil,
    length = #text - #after,
  }
end

-- Whether the words after "Table 1" are set apart from it, by a line break
-- or by being in italics, so that they are its title and not a sentence that
-- begins with it
local function set_apart(block, found)
  if found.marked or block.t == "Header" then return true end
  local rest = trim(take_off(plain_spaces(block.content:clone()), found.length))
  local all, broken = #rest > 0, false
  for _, el in ipairs(rest) do
    if el.t ~= "Emph" and not is_space(el) then all = false end
  end
  block.content:walk { LineBreak = function() broken = true end }
  return all or broken
end

local longest_title = 45

-- The title over a table or picture: how many blocks it takes up, going back
-- from block i, what it says, and its number
local function title_above(blocks, i, kind)
  local one = blocks[i]
  if not one or not only_text(one) then return nil end
  local text = text_of(one)
  local found = numbered(text)
  if found and found.kind == kind and found.title ~= ""
      and words_in(text) <= longest_title and set_apart(one, found) then
    return 1, unwrapped(take_off(plain_spaces(one.content:clone()), found.length)),
      found.number
  end
  local two = blocks[i - 1]
  if two and only_text(two) then
    found = numbered(text_of(two))
    if found and found.kind == kind and found.title == "" and only_text(two)
        and not numbered(text) and text ~= "" and words_in(text) <= longest_title then
      return 2, unwrapped(plain_spaces(one.content:clone())), found.number
    end
  end
end

-- A picture's title under it, as papers before the seventh edition have it.
-- Only on one line with its number, since a number alone may belong to
-- the picture after it.
local function title_below(blocks, i)
  local block = blocks[i]
  if not block or block.t ~= "Para" or not only_text(block) then return nil end
  local text = text_of(block)
  local found = numbered(text)
  if found and found.kind == "fig" and found.title ~= ""
      and words_in(text) <= longest_title and set_apart(block, found) then
    return 1, unwrapped(take_off(plain_spaces(block.content:clone()), found.length)),
      found.number
  end
end

-- The note under a table or picture: its general note, and the ones for
-- single cells and for probability that come after it
local function note_below(blocks, i)
  local paragraphs, used = pandoc.List({}), 0
  while blocks[i + used] and blocks[i + used].t == "Para"
      and only_text(blocks[i + used]) do
    local block = blocks[i + used]
    local text = text_of(block)
    local start = text:match("^[Nn][Oo][Tt][Ee][Ss]?%s?[%.:]%s?")
    if used == 0 and start and #start < #text then
      local rest = trim(take_off(plain_spaces(block.content:clone()), #start))
      -- A note set in italics from end to end is not meant to be
      if #rest == 1 and rest[1].t == "Emph" and words_in(text_of(rest)) > 4 then
        rest = rest[1].content
      end
      paragraphs:insert(markdown(rest))
    elseif text:match("^[%*†‡]+ ?[Pp] ?[<=>≤]") or text:match("^[Pp] ?[<≤] ?%.%d")
        or (used > 0 and block.content[1].t == "Superscript"
            and words_in(text) <= 40) then
      local note = markdown(plain_spaces(block.content))
      -- "Note." goes in front of the first paragraph unless it is told not to
      paragraphs:insert(used == 0 and "NoNote " .. note or note)
    else
      break
    end
    used = used + 1
  end
  if used == 0 then return 0, nil end
  if used == 1 then return 1, paragraphs[1] end
  -- How quarto hands on a note of several paragraphs, which is how
  -- apaquarto reads one: no quotation mark in it is escaped
  return used, '["' .. table.concat(paragraphs, '","') .. '"]'
end

-- The one picture of a paragraph that holds nothing else
local function lone_image(block)
  if not block or (block.t ~= "Para" and block.t ~= "Plain") then return nil end
  local image
  for _, el in ipairs(block.content) do
    if el.t == "Image" and not image then
      image = el
    elseif not is_space(el) then
      return nil
    end
  end
  return image
end

-- ---- labels ----

local small = {}
for word in ("a an and are as at by for from in is its of on or per the to versus vs with"):gmatch("%a+") do
  small[word] = true
end
local taken = {}

-- "Means by Group" makes tbl-means-group
local function label_for(kind, title, number)
  local parts = {}
  for word in pandoc.text.lower(text_of(title)):gmatch("[a-z0-9]+") do
    if #parts < 3 and not small[word] and #word > 1 then parts[#parts + 1] = word end
  end
  local base = kind .. "-" .. (#parts > 0 and table.concat(parts, "-")
    or (number or "untitled"):lower():gsub("[^a-z0-9]", "-"))
  local label, count = base, 1
  while taken[label] do
    count = count + 1
    label = base .. "-" .. count
  end
  taken[label] = true
  return label
end

-- ---- mentions in the text ----

local labels = { tbl = {}, fig = {} }

-- A number that two tables have says nothing about which is meant
local function remember(kind, number, label)
  if not number then return end
  labels[kind][number] = labels[kind][number] == nil and label or false
end

local function reference(label)
  return pandoc.Cite({ pandoc.Str("@" .. label) },
    { pandoc.Citation(label, "AuthorInText") })
end

local mention_words = {
  Table = "tbl", Tables = "tbl", Figure = "fig", Figures = "fig",
  ["Fig."] = "fig", ["Figs."] = "fig", table = "tbl", figure = "fig",
}

-- The number at the front of a word, if one of the tables has it, and the
-- punctuation after it
local function label_of(kind, text)
  local number, rest = text:match("^([A-Z]?%.?%d+[%.%-]?%d*)(.*)$")
  if not number then return nil end
  number = number:gsub("[%.%-]$", function(mark)
    rest = mark .. rest
    return ""
  end)
  local label = labels[kind][number]
  if not label then return nil end
  -- "Table 1a" is a part of a table, and "Tables 1–3" more than two
  if rest ~= "" and not rest:find("^[%.,;:%)%]!%?'\"]")
      and not rest:find("^’") and not rest:find("^”") and not rest:find("^—") then
    return nil
  end
  return label, rest
end

-- In brackets with a year, as in "(Austen, 1990, Table 2)", it is somebody
-- else's table
local function cited_there(inlines, i)
  local before, after = "", ""
  for j = i, 1, -1 do before = str(inlines[j]) .. before end
  for j = i + 1, math.min(#inlines, i + 40) do after = after .. str(inlines[j]) end
  local open = before:match("%(([^()]*)$")
  return open ~= nil and (open .. (after:match("^([^()]*)") or "")):find("[12]%d%d%d") ~= nil
end

-- Splits "Table 1" where Word has a fixed space in it, and leaves the other
-- fixed spaces of the text as they are
local function split_mentions(inlines)
  local out = pandoc.Inlines({})
  for _, el in ipairs(inlines) do
    local word, number
    if el.t == "Str" then
      word, number = el.text:match("^([^A-Za-z]*[A-Za-z]+%.?)\u{a0}([A-Z]?%.?%d.*)$")
    end
    if word and mention_words[word:match("[A-Za-z]+%.?$")] then
      out:extend({ pandoc.Str(word), pandoc.Space(), pandoc.Str(number) })
    else
      out:insert(el)
    end
  end
  return out
end

local function link_mentions(inlines)
  local out, i = pandoc.Inlines({}), 1
  while i <= #inlines do
    local el, step = inlines[i], 1
    local front, word
    if el.t == "Str" then
      front, word = el.text:match("^([^A-Za-z]*)([A-Za-z]+%.?)$")
      if front and front:find("%d") then word = nil end
    end
    local kind = word and mention_words[word]
    local number = inlines[i + 2]
    if kind and inlines[i + 1] and is_space(inlines[i + 1])
        and number and number.t == "Str" then
      local label, rest = label_of(kind, number.text)
      -- A line that begins "@tbl-means. " would be an item of a numbered
      -- list to pandoc, and every other mention of the table its number. It
      -- is a title or a line of a typed list of tables, and stays as it is.
      if i == 1 and label and rest:find("^[%.%)]") then label = nil end
      if label and not cited_there(inlines, i) then
        local made = pandoc.Inlines({ reference(label) })
        step = 3
        -- "Tables 1 and 2", "Figures 1, 2, and 3": all of them or none
        if word:find("s%.?$") then
          local at = i + 3
          while label and (rest == "" or rest == ",") do
            local joined = pandoc.Inlines({})
            local j = at
            if inlines[j] and is_space(inlines[j]) then j = j + 1 end
            local join = inlines[j] and inlines[j].t == "Str" and inlines[j].text
            if join == "and" or join == "&" or join == "or" then
              joined:insert(pandoc.Str(join))
              joined:insert(pandoc.Space())
              j = j + 2
            elseif rest ~= "," then
              break
            end
            local nxt = inlines[j]
            if not (nxt and nxt.t == "Str" and nxt.text:find("^[A-Z]?%d")) then break end
            local more, tail = label_of(kind, nxt.text)
            if not more then label = nil break end
            made:insert(pandoc.Str(rest))
            made:insert(pandoc.Space())
            made:extend(joined)
            made:insert(reference(more))
            rest, at = tail, j + 1
          end
          step = at - i
        end
        if label then
          if front ~= "" then out:insert(pandoc.Str(front)) end
          out:extend(made)
          if rest ~= "" then out:insert(pandoc.Str(rest)) end
        else
          step = 1
          out:insert(el)
        end
      else
        out:insert(el)
      end
    else
      out:insert(el)
    end
    i = i + step
  end
  return out
end

-- A cross-reference made in Word is a link to a place in the document
local function word_reference(link)
  if link.target:sub(1, 1) ~= "#" then return nil end
  local found = numbered(text_of(link))
  local label = found and found.title == "" and not found.marked
    and labels[found.kind][found.number]
  return label and reference(label) or nil
end

local linked = {
  traverse = "topdown",
  -- What another program or the paper itself has linked is left alone
  Cite = function(el) return el, false end,
  Link = function(el) return word_reference(el) or el, false end,
  Header = function(el) return el, false end,
  Table = function(el) return el, false end,
  Inlines = function(inlines) return link_mentions(split_mentions(inlines)) end,
}

-- ---- the document ----

function Pandoc(doc)
  local blocks = doc.blocks
  -- What becomes of each block: nothing, or a float in place of several
  local used, floats = {}, {}

  for i, block in ipairs(blocks) do
    local kind, image, own
    if block.t == "Table" then
      kind, own = "tbl", block.caption.long
    elseif block.t == "Figure" then
      image = #block.content == 1 and lone_image(block.content[1])
      kind, own = image and "fig", block.caption.long
    else
      image = lone_image(block)
      kind = image and "fig"
    end
    if kind then
      local first, last, title, number = i, i, nil, nil
      -- Word's own caption, with or without its number. A picture's without
      -- one can be its description, so a title typed over it comes first.
      if own and kind == "fig" and not numbered(text_of(own))
          and title_above(blocks, i - 1, kind) then
        own = nil
      end
      if own and text_of(own) ~= "" and #own == 1 and only_text(own[1]) then
        local found = numbered(text_of(own))
        title = plain_spaces(own[1].content:clone())
        if found and found.kind == kind and found.title ~= "" then
          title, number = take_off(title, found.length), found.number
        end
        title = unwrapped(title)
      end
      if not title then
        local count
        count, title, number = title_above(blocks, i - 1, kind)
        if count then
          first = i - count
          for j = first, i - 1 do
            if used[j] then title = nil end
          end
          if not title then first = i end
        end
      end
      local below, note = note_below(blocks, i + 1)
      if not title and kind == "fig" then
        local count
        count, title, number = title_below(blocks, i + 1)
        if count then
          last = i + count
          below, note = note_below(blocks, last + 1)
        end
      end
      if title and text_of(title) ~= "" then
        local label = label_for(kind, title, number)
        remember(kind, number, label)
        last = last + below
        for j = first, last do used[j] = true end
        local float
        if kind == "tbl" then
          local attributes = note and { { "apa-note", note } } or {}
          block.caption = { long = {} }
          float = pandoc.Div({ block, pandoc.Para(title) },
            pandoc.Attr(label, {}, attributes))
        else
          local alt = text_of(image.caption)
          image.identifier = label
          if alt ~= "" and alt ~= text_of(title) and not (own and alt == text_of(own)) then
            image.attributes["fig-alt"] = alt
          end
          if note then image.attributes["apa-note"] = note end
          image.caption = title
          -- As text, because pandoc writes a picture alone in a paragraph
          -- with a mark that stops it being a figure
          local line = pandoc.write(pandoc.Pandoc({ pandoc.Para({ image }) }),
            "markdown", { wrap_text = "none" })
          float = pandoc.RawBlock("markdown",
            (line:gsub("%s+$", ""):gsub("\\$", "")) .. "\n")
        end
        floats[first] = float
      end
    end
  end

  local out = pandoc.Blocks({})
  for i, block in ipairs(blocks) do
    if floats[i] then
      out:insert(floats[i])
    elseif not used[i] then
      out:extend(pandoc.Blocks({ block }):walk(linked))
    end
  end
  doc.blocks = out
  return doc
end
