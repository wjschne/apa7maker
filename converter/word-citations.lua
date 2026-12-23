-- word-citations.lua: a pandoc filter that turns the citations typed in a Word
-- paper into working ones, with the .bib file its writer has.
--
--     (Austen, 1990; see also Smith et al., 2001, p. 5)
--     Austen and Shelley (1990) wrote
--
-- become
--
--     [@austen1990; see also @smith2001, p. 5]
--     @austenshelley1990 wrote
--
-- A citation is replaced only when its authors and its year agree with one
-- source in the .bib file and no other. The citation then prints as it was
-- typed. Every other citation stays as it is, and is reported with what
-- seems to be wrong with it. The paper's own list of references settles
-- which source is 2001a and which is 2001b, and gives way to the new list
-- when each source in it has been found and cited.
--
-- The .bib file is given to pandoc as typed.bib, beside the paper. With none,
-- this changes nothing. It runs after readable-keys.lua, so that citations
-- made with Zotero have their final keys, and before word-floats.lua, so
-- that a citation in a table's note is in the note it makes. What it found
-- goes to word-import.lua as JSON, in the metadata. The .bib file for the
-- citations made with Zotero is made with it too, so that both know a source
-- by the same key.

local str = pandoc.utils.stringify

-- ---- text to compare ----

local plain = {}
for letter, all in pairs({
  a = "áàäâãåāăą", c = "çćčĉċ", d = "ďđð", e = "éèëêęěēėĕ", g = "ğĝġģ",
  h = "ĥħ", i = "íìïîıīįĩĭ", j = "ĵ", k = "ķ", l = "łľĺļ", n = "ñńňņ",
  o = "óòöôõøōőŏ", r = "řŕŗ", s = "šśşșŝ", t = "ťțţŧ", u = "úùüûūůűųũŭ",
  w = "ŵ", y = "ýÿŷ", z = "žżź", ae = "æ", oe = "œ", ss = "ß", th = "þ",
  ["'"] = "’‘ʼ`´", ['"'] = "“”„", ["-"] = "–—‐‑−", [" "] = "\u{a0}\u{2009}\u{202f}\t\n",
  [" and "] = "&", [""] = ".,\u{ad}\u{200b}\u{feff}",
}) do
  for _, code in utf8.codes(all) do plain[utf8.char(code)] = letter end
end

-- Text with no capitals, accents, commas or full stops, and one space at a
-- time, and where each of its bytes came from, so that a place in it can be
-- found in the text again.
local function fold(text)
  local out, at, last = {}, {}, " "
  for place, code in utf8.codes(text) do
    if code < 0x300 or code > 0x36f then -- accents that stand by themselves
      local char = utf8.char(code)
      local low = plain[char]
      if not low then
        low = pandoc.text.lower(char)
        low = plain[low] or low
      end
      for i = 1, #low do
        local byte = low:sub(i, i)
        if byte ~= " " or last ~= " " then
          out[#out + 1], at[#at + 1], last = byte, place, byte
        end
      end
    end
  end
  at[#at + 1] = #text + 1
  return table.concat(out), at
end

local function folded(text)
  return (fold(text):gsub(" $", ""))
end

-- Letters and numbers alone, for titles
local function squeezed(text)
  return (fold(text):gsub("[^A-Za-z0-9\x80-\xff]", ""))
end

-- ---- the sources in the .bib file ----

local function words(value) return value and str(value) or "" end

-- What an author can be called: the family name, with its particle or not.
-- The first is what is printed.
local function names_of(person)
  local literal = words(person.literal)
  if literal ~= "" then return { folded(literal) }, true end
  local family = words(person.family)
  local before = words(person["non-dropping-particle"])
  local dropped = words(person["dropping-particle"])
  local names = pandoc.List({ before == "" and family or before .. " " .. family })
  if before ~= "" then names:insert(family) end
  if dropped ~= "" then
    names:insert(dropped .. " " .. names[1])
  end
  return names:map(folded), false
end

-- "American Psychological Association" is APA
local function initials_of(name)
  local out = {}
  for word in name:gmatch("[^ ]+") do
    if word:match("^[A-Z]") then out[#out + 1] = word:sub(1, 1):lower() end
  end
  return #out > 1 and table.concat(out) or nil
end

-- Every way the authors of a source can be typed, folded. A value of false
-- is a way that is not the way they will be printed, so the typed words are
-- kept, and only the year is made by the citation.
local function ways_to_type(ref)
  local ways = {}
  local function add(way, printed)
    if way ~= "" and ways[way] == nil then ways[way] = printed end
  end
  local people = ref.author or ref.editor
  if not people or #people == 0 then
    local title = words(ref.title)
    add(folded(title), true)
    add('"' .. folded(title) .. '"', true)
    -- A long title is cited by its first words
    local first = title:match("^(.-)[:?]")
    if first then
      add(folded(first), false)
      add('"' .. folded(first) .. '"', false)
    end
    return ways
  end
  local all = {}
  for i, person in ipairs(people) do all[i] = names_of(person) end
  for first, name in ipairs(all[1]) do
    local printed = first == 1
    if #all == 1 then
      add(name, printed)
      local literal = words(people[1].literal)
      local short = literal ~= "" and initials_of(literal)
      if short then
        add(short, false)
        add(name .. " [" .. short .. "]", false)
        add(name .. " (" .. short .. ")", false)
      end
    else
      if #all > 2 then add(name .. " et al", printed) end
      local list = name
      for i = 2, #all do
        if i == #all then
          -- The last author has "and" before them, whatever name they go by
          for which, other in ipairs(all[i]) do
            add(list .. " and " .. other, printed and which == 1)
          end
        end
        list = list .. " " .. all[i][1]
        if i < #all then add(list .. " et al", true) end
      end
    end
  end
  return ways
end

local function year_of(ref)
  local year = words(ref.issued):match("%d%d%d%d")
  local status = folded(words(ref.status))
  if status == "in press" or status == "forthcoming" then return "in press" end
  return year or "nd"
end

-- The first author, for a citation that agrees with a source in part
local function first_author(ref)
  local people = ref.author or ref.editor
  return people and people[1] and names_of(people[1])[1] or nil
end

local by_year, by_first, families = {}, {}, {}

local function read_sources(references)
  local titles = {}
  for _, ref in ipairs(references) do
    local title = squeezed(words(ref.title))
    local source = {
      id = str(ref.id), year = year_of(ref), title = title,
      original = words(ref["original-date"]):match("%d%d%d%d"),
      ways = ways_to_type(ref), first = first_author(ref),
      count = ref.author and #ref.author or 0,
    }
    -- The same work twice in the file is one source
    local same = title ~= "" and title .. "|" .. source.year .. "|" .. (source.first or "")
    if not same or not titles[same] then
      if same then titles[same] = source end
      by_year[source.year] = by_year[source.year] or {}
      table.insert(by_year[source.year], source)
      if source.first then
        by_first[source.first] = by_first[source.first] or {}
        table.insert(by_first[source.first], source)
        families[source.first:match("[^ ]+$")] = true
      end
    end
  end
  return titles
end

-- ---- the years of a citation ----

-- The year that starts at a place in the folded text, and where it ends
local function year_at(text, at)
  local year, letter, stop = text:match("^([12]%d%d%d)([a-z]?)()", at)
  if year then
    local after = text:sub(stop, stop)
    if after:match("[A-Za-z0-9]") then return nil end
    -- 1900/1990, an old work in a later printing
    local later, ends = text:match("^/([12]%d%d%d)()", stop)
    if later and letter == "" then
      return { year = later, original = year, letter = "" }, ends
    end
    return { year = year, letter = letter }, stop
  end
  letter, stop = text:match("^nd%-?([a-z]?)()", at)
  if letter and not text:sub(stop, stop):match("[A-Za-z0-9]") then
    return { year = "nd", letter = letter }, stop
  end
  letter, stop = text:match("^in press%-?([a-z]?)()", at)
  if letter and not text:sub(stop, stop):match("[A-Za-z0-9]") then
    return { year = "in press", letter = letter }, stop
  end
end

-- One year or more, "1990, 1992a", from a place in the folded text
local function years_at(text, at)
  local years, stop = {}, at
  local year, ends = year_at(text, at)
  while year do
    years[#years + 1], stop = year, ends
    local next_at = text:match("^ ()", stop)
    if next_at then year, ends = year_at(text, next_at) else year = nil end
  end
  return years, stop
end

-- ---- the authors of a citation ----

local particles = {}
for word in ("van von de der den la le du di da del el al bin ten ter"):gmatch("[^ ]+") do
  particles[word] = true
end

-- Whether what stands before the names leaves them whole. "Jones, Smith, &"
-- before "Brown" says that Brown is not the first author.
local function whole_before(before, inside)
  local rest = before:gsub("[ ]+$", "")
  if rest == "" then return true end
  if rest:match("&$") then return false end
  local word = rest:match("([^ ]+)$")
  local bare = folded(word):gsub("^[%(%[\"']+", ""):gsub(" ", "")
  local previous = rest:sub(1, #rest - #word):match("([^ ]+)[ ]*$")
  if particles[bare] then return false end
  if bare == "and" then
    return not (previous and (previous:match("^[A-Z]") or previous:match("^[\xc3-\xc5]")))
  end
  if families[bare] and word:match(",$") then return false end
  if inside then
    -- "see", "e.g.," and the like, but not a name that was not understood
    return word:match("^[%(%[]?[a-z]") ~= nil or word:match("^E%.g%.,?$") ~= nil
      or word:match("^See,?$") ~= nil or word:match("^Cf%.$") ~= nil
      or word:match("^[:]$") ~= nil or word:match(":$") ~= nil
  end
  return true
end

-- The sources of a year whose authors are typed at the end of the text, and
-- where in it they start
local function sources_before(text, year, inside)
  local low, at = fold(text)
  low = low:gsub(" $", "")
  local found, longest, kept = {}, 0, false
  for _, source in ipairs(by_year[year.year] or {}) do
    for way, printed in pairs(source.ways) do
      if #way >= longest and #low >= #way and low:sub(-#way) == way
          and not low:sub(-#way - 1, -#way - 1):match("[A-Za-z0-9'%-\x80-\xff]") then
        if #way > longest then found, longest, kept = {}, #way, false end
        found[#found + 1] = source
        kept = kept or not printed
      end
    end
  end
  if #found == 0 then return nil end
  local start = at[#low - longest + 1]
  local before = text:sub(1, start - 1)
  -- "J. Austen": the initials go in with the name
  local lead = before:match("^(.-)[A-Z]%.[ %-A-Z%.]*$")
  if lead and (lead == "" or lead:match("[ %(]$")) then
    if inside then
      start, before = #lead + 1, lead
    else
      kept = true
    end
  end
  if not whole_before(before, inside) then return nil end
  if year.original then
    local filter = {}
    for _, source in ipairs(found) do
      if source.original == year.original then filter[#filter + 1] = source end
    end
    found = filter
    if #found == 0 then return nil end
  end
  return found, start, kept
end

-- ---- the paper's own list of references ----

local entries = {}

local function read_entries(blocks)
  for _, block in ipairs(blocks) do
    local lines = block.t == "BulletList" and block.content
      or block.t == "OrderedList" and block.content or { { block } }
    for _, line in ipairs(lines) do
      local text = str(pandoc.Blocks(line)):gsub(" +", " ")
      if text:match("[^ ]") then
        local low = fold(text)
        local year = low:match("%(([12]%d%d%d[a-z]?)[%) ]") or low:match("%(([12]%d%d%d[a-z]?)")
          or low:match("%((nd%-?[a-z]?)") or low:match("%((in press%-?[a-z]?)")
        entries[#entries + 1] = {
          text = text, low = low, title = squeezed(text), year = year,
        }
      end
    end
  end
end

-- The entry of a source, by its title and first author
local function entry_of(source)
  if source.entry ~= nil then return source.entry end
  source.entry = false
  -- Enough of a long title to know it by, since the ends of titles differ
  local title = source.title:sub(1, 45)
  if #title >= 4 then
    for _, entry in ipairs(entries) do
      if entry.title:find(title, 1, true)
          and (not source.first or entry.low:find(source.first, 1, true)) then
        -- One title in two years is two entries
        if not source.entry or (entry.year or ""):sub(1, 4) == source.year then
          source.entry = entry
        end
      end
    end
  end
  return source.entry
end

-- The one source a citation means, or what is unclear about it
local function choose(found, year)
  if year.letter ~= "" then
    local wanted = (year.year .. year.letter):gsub("%-", "")
    local fits = {}
    for _, source in ipairs(found) do
      local entry = entry_of(source)
      if entry and (entry.year or ""):gsub("%-", "") == wanted then
        fits[#fits + 1] = source
      end
    end
    if #fits == 1 then return fits[1] end
    return nil, #found > 1 and "several" or "letter"
  end
  if #found == 1 then return found[1] end
  local listed = {}
  for _, source in ipairs(found) do
    if entry_of(source) then listed[#listed + 1] = source end
  end
  if #listed == 1 then return listed[1] end
  return nil, "several"
end

-- ---- what is reported ----

local found = { live = 0, matched = 0, unmatched = pandoc.List({}) }
local cited, reported = {}, {}

local months = {}
for month in ("january february march april may june july august september october november december"):gmatch("[^ ]+") do
  months[month] = true
end
local not_names = {}
for word in ("in the since during by until from of on at to and between before after around about circa study experiment sample table figure version phase wave grade")
  :gmatch("[^ ]+") do
  not_names[word] = true
end

local function same_source_years(name)
  local years, seen = pandoc.List({}), {}
  for _, source in ipairs(by_first[name] or {}) do
    if not seen[source.year] then
      years:insert(source.year == "nd" and "n.d." or source.year)
      seen[source.year] = true
    end
  end
  table.sort(years)
  return years
end

local function report(text, names, year, why)
  text = text:gsub("[ ]+", " "):gsub("^ ", ""):gsub(" $", "")
  if reported[text] then
    reported[text].count = reported[text].count + 1
    return
  end
  local item = { text = text, count = 1 }
  if why then
    item.why = why
  else
    -- What the .bib file has that is nearest to it: the first author's
    -- other years, or the same year with other authors
    local first = folded(names):gsub(" et al$", ""):gsub("'s?$", ""):gsub(" and .*$", "")
    local years = same_source_years(first)
    if #years == 0 then
      first = folded((names:match("^[^,&]+") or names)):gsub(" et al$", ""):gsub(" and .*$", "")
      years = same_source_years(first)
    end
    if #years > 0 then
      item.why = years:includes(year == "nd" and "n.d." or year) and "authors" or "year"
      item.years = years
    end
  end
  reported[text] = item
  found.unmatched:insert(item)
end

-- Whether words before a year look like the author of something
local function like_authors(names, inside)
  local low = folded(names)
  if low == "" or low:find("personal communication", 1, true) then return false end
  if not names:match("[A-Z]") and not names:match("[\xc3-\xc5]") then return false end
  local last = low:match("([^ ]+)$")
  if months[last] or low:match("%d$") then return false end
  if low:match(" et al$") then return true end
  if inside then
    return names:match(",[ ]*$") ~= nil and not low:match("[=<>]")
  end
  return not not_names[last] and #last > 1
end

-- ---- text with its formatting ----
--
-- A citation can be split into runs of text by Word in any way, with "et al."
-- in italics or half of it in a link. So the text is laid out in one line,
-- and the pieces around a citation are cut out of the formatting they are in.

local barrier = "\u{1}"

local wrappers = {
  Emph = true, Strong = true, Underline = true, Span = true, Link = true,
  SmallCaps = true, Strikeout = true, Superscript = true, Subscript = true,
}
local breaks = { Space = true, SoftBreak = true, LineBreak = true }

local function text_of(inlines)
  local out = {}
  for _, el in ipairs(inlines) do
    if el.t == "Str" then
      -- A fixed space as two plain ones, which take as many bytes
      out[#out + 1] = (el.text:gsub("\u{a0}", "  "))
    elseif breaks[el.t] then out[#out + 1] = " "
    elseif wrappers[el.t] then out[#out + 1] = text_of(el.content)
    else out[#out + 1] = barrier end
  end
  return table.concat(out)
end

-- The part of the inlines from one byte of their text to another
local function slice(inlines, from, to)
  local out, at = pandoc.Inlines({}), 1
  for _, el in ipairs(inlines) do
    local length = el.t == "Str" and #el.text
      or wrappers[el.t] and #text_of(el.content) or 1
    local first, last = math.max(from, at), math.min(to, at + length - 1)
    if first <= last then
      if first == at and last == at + length - 1 then
        out:insert(el)
      elseif el.t == "Str" then
        out:insert(pandoc.Str(el.text:sub(first - at + 1, last - at + 1)))
      elseif wrappers[el.t] then
        local part = el:clone()
        part.content = slice(el.content, first - at + 1, last - at + 1)
        out:insert(part)
      end
    end
    at = at + length
  end
  return out
end

-- A slice without the spaces at its ends
local function trimmed(inlines, text, from, to)
  while from <= to and text:sub(from, from):match(" ") do from = from + 1 end
  while to >= from and text:sub(to, to):match(" ") do to = to - 1 end
  return slice(inlines, from, to)
end

-- ---- one pair of parentheses ----

-- A citation in parentheses: "see Austen, 1990, p. 5". Gives the citations it
-- makes, or nil, with whether it looked like one.
local function read_piece(inlines, whole, from, to)
  local text = whole:sub(from, to)
  if text:find(barrier, 1, true) then return nil, false end
  -- In "Freud, 1900, as cited in Austen, 1990", Austen is what is cited
  local start = 1
  for _, words_before in ipairs({ "as cited in", "as quoted in", "cited in", "quoted in" }) do
    local _, stop = text:find(words_before, 1, true)
    if stop then start = stop + 1 break end
  end
  local part = text:sub(start)
  local low, at = fold(part)
  local years, stop, names_end
  local look = 1
  while look <= #low do
    if (look == 1 or not low:sub(look - 1, look - 1):match("[A-Za-z0-9%-/]")) then
      years, stop = years_at(low, look)
      if #years > 0 then names_end = at[look] - 1 break end
    end
    look = look + 1
  end
  if not years or #years == 0 then return nil, false end
  local names = part:sub(1, names_end)
  if look == 1 then return nil, false end
  local rest_at = at[stop - 1]
  -- Past the last letter of the year, and past the full stop of "n.d."
  rest_at = rest_at + #part:match("^[%z\1-\127\194-\244][\128-\191]*", rest_at)
  if years[#years].year == "nd" and part:sub(rest_at, rest_at) == "." then
    rest_at = rest_at + 1
  end
  local rest = part:sub(rest_at)
  local looks = like_authors(names, true)
  -- A second work in the same breath, "Austen, 1990, and Shelley, 1991"
  local tail = fold(rest)
  if tail:match("%f[A-Za-z0-9][12]%d%d%d%f[%W]") and not tail:match("pp? ?%d")
      or rest ~= "" and not rest:match("^[ ,:;.]") then
    if looks then report(text, names, years[1].year, "form") end
    return nil, looks
  end
  local out, last_kept = {}, false
  for i, year in ipairs(years) do
    local sources, names_at, kept = sources_before(names, year, true)
    if not sources then
      if looks then report(text, names:gsub("[ ,]+$", ""), year.year) end
      return nil, looks
    end
    local source, why = choose(sources, year)
    if not source then
      report(text, names, year.year, why)
      return nil, true
    end
    local prefix, suffix = pandoc.Inlines({}), pandoc.Inlines({})
    if i == 1 then
      local upto = kept and names_end or names_at - 1
      prefix = trimmed(inlines, whole, from, from + start - 1 + upto - 1)
      last_kept = kept
    end
    if i == #years and rest:match("[^ ]") then
      suffix = slice(inlines, from + start - 1 + rest_at - 1, to)
    end
    out[i] = {
      source = source,
      citation = pandoc.Citation(source.id,
        last_kept and "SuppressAuthor" or "NormalCitation", prefix, suffix),
    }
  end
  return out, true
end

-- The parentheses after an author in the text: "(1990, p. 5)"
local function read_years(inlines, whole, from, to)
  local text = whole:sub(from, to)
  if text:find(barrier, 1, true) then return nil end
  local low, at = fold(text)
  local years, stop = years_at(low, low:match("^ ?()"))
  if #years == 0 then return nil end
  local rest_at = at[stop - 1]
  rest_at = rest_at + #text:match("^[%z\1-\127\194-\244][\128-\191]*", rest_at)
  if years[#years].year == "nd" and text:sub(rest_at, rest_at) == "." then
    rest_at = rest_at + 1
  end
  local rest = text:sub(rest_at)
  if rest ~= "" and not rest:match("^[ ]*[,:]") and rest:match("[^ ]") then return nil end
  if rest:match("%f[A-Za-z0-9][12]%d%d%d%f[%W]") and not fold(rest):match("pp? ?%d") then
    return nil
  end
  return years, rest:match("[^ ]")
    and slice(inlines, from + rest_at - 1, to) or pandoc.Inlines({})
end

-- ---- a line of text ----

local walk_blocks

local function convert(inlines)
  local text = text_of(inlines)
  local edits, done = {}, 0
  local at = 1
  while true do
    local open, inner, close = text:match("()%(([^()]*)%)()", at)
    if not open then break end
    at = close
    local low = fold(inner)
    local years, suffix = read_years(inlines, text, open + 1, close - 2)
    if years then
      -- The author is in the text before the parentheses ----
      local before = text:sub(done + 1, open - 1)
      -- not across what is no text, nor from the sentence before
      local from = done + 1
      local wall = before:match(".*()" .. barrier)
      if wall then from, before = from + wall, before:sub(wall + 1) end
      local names, spaces = before:match("^(.-)([ ]*)$")
      local owner = names:match("^(.-)'s$") or names:match("^(.-)’s$")
        or names:match("^(.-s)'$") or names:match("^(.-s)’$")
      if spaces ~= "" then
        local all, start, keep = {}, nil, owner ~= nil
        local why, failed
        for i, year in ipairs(years) do
          local sources, names_at, kept = sources_before(owner or names, year, false)
          local source
          if sources then source, why = choose(sources, year) end
          if not source then failed = true break end
          if i == 1 then start = names_at end
          keep = keep or kept
          all[i] = source
        end
        if not failed then
          local citations = pandoc.List({})
          -- "@austen1990 [p. 5]": the comma comes with it
          if #all == 1 and not keep and #suffix > 0 then
            local inside = text_of(suffix)
            suffix = slice(suffix, #inside:match("^[ ,:]*") + 1, #inside)
          end
          for i, source in ipairs(all) do
            citations:insert(pandoc.Citation(source.id,
              keep and "SuppressAuthor" or i == 1 and "AuthorInText" or "NormalCitation",
              {}, i == #all and suffix or {}))
            cited[source.id] = source
            found.matched = found.matched + 1
          end
          edits[#edits + 1] = {
            from = keep and open or from + start - 1, to = close - 1,
            citations = citations,
          }
          done = close - 1
        else
          -- The words with capitals just before it are what may be a name
          local tail = names:match("([^ ]+[ ]+et al%.?)$")
            or names:match("([A-Z][^ ,;:.]*,?[ ]+and[ ]+[A-Z][^ ,;:.]*)$")
            or names:match("([A-Z][^ ,;:.]*[ ]+&[ ]+[A-Z][^ ,;:.]*)$")
            or names:match("([^ ]+)$") or ""
          if why or (tail:match("^[A-Z]") or tail:match("^[\xc3-\xc5]"))
              and like_authors(tail, false) then
            report(tail .. " (" .. inner .. ")", owner and tail:gsub("['’]s?$", "") or tail,
              years[1].year, why)
          end
        end
      end
    elseif low:match("[12]%d%d%d") or low:match("%f[A-Za-z0-9]nd%f[%W]") or low:match("in press") then
      -- The author is inside ----
      local citations, failed = pandoc.List({}), false
      local new = {}
      local from = open + 1
      local before = text:sub(1, open - 1)
      for piece in (inner .. ";"):gmatch("([^;]*);") do
        local got
        if piece:match("[^ ]") then
          got = read_piece(inlines, text, from, from + #piece - 1)
          if not got then failed = true else
            for _, one in ipairs(got) do new[#new + 1] = one end
          end
        end
        from = from + #piece + 1
      end
      -- One that is not known leaves all of them as they are: the others
      -- would be in parentheses of their own
      if not failed and #new > 0 then
        for _, one in ipairs(new) do
          citations:insert(one.citation)
          cited[one.source.id] = one.source
          found.matched = found.matched + 1
        end
        edits[#edits + 1] = {
          from = open, to = close - 1, citations = citations,
        }
        done = close - 1
      end
    end
  end

  local out, from = pandoc.Inlines({}), 1
  for _, edit in ipairs(edits) do
    out:extend(slice(inlines, from, edit.from - 1))
    out:insert(pandoc.Cite(slice(inlines, edit.from, edit.to), edit.citations))
    from = edit.to + 1
  end
  out:extend(slice(inlines, from, #text))
  -- Footnotes are paragraphs of their own
  for i, el in ipairs(out) do
    if el.t == "Note" then
      el.content = walk_blocks(el.content)
      out[i] = el
    end
  end
  return out
end

walk_blocks = function(blocks)
  return pandoc.Blocks(blocks):walk {
    traverse = "topdown",
    Header = function(el) return el, false end,
    CodeBlock = function(el) return el, false end,
    Inlines = function(inlines) return convert(inlines), false end,
  }
end

-- ---- the paper ----

local reference_titles = {
  ["references"] = true, ["reference list"] = true, ["bibliography"] = true,
  ["works cited"] = true, ["references cited"] = true,
}

-- Where the typed list of references starts and ends
local function find_list(blocks)
  local first
  for i, block in ipairs(blocks) do
    if (block.t == "Header" or block.t == "Para")
        and reference_titles[folded(str(block)):gsub("[: ]+$", "")] then
      first = i
    end
  end
  if not first then return nil end
  local last = #blocks
  for i = first + 1, #blocks do
    local text = folded(str(blocks[i]))
    if blocks[i].t == "Header" or text:match("^appendix") and #text < 60
        or text:match("^tables?$") or text:match("^figures?$")
        or text:match("^table [A-Za-z0-9]+$") or text:match("^figure [A-Za-z0-9]+$")
        or blocks[i].t == "Table" then
      last = i - 1
      break
    end
  end
  return first, last
end

-- A source cited with Zotero that is in the .bib file too goes by the key it
-- has there, and one that only shares a key with another source gets a new one
local function agree(doc, ids, titles)
  local renamed, dropped, used = {}, {}, {}
  for id in pairs(ids) do used[id] = true end
  local kept = pandoc.List({})
  for _, ref in ipairs(doc.meta.references or {}) do used[str(ref.id)] = true end
  for _, ref in ipairs(doc.meta.references or {}) do
    local id = str(ref.id)
    local same = titles[squeezed(words(ref.title)) .. "|" .. year_of(ref) .. "|"
      .. (first_author(ref) or "")]
    if same then
      renamed[id], dropped[id] = same.id, true
    elseif ids[id] then
      local letter = string.byte("b")
      while used[id .. string.char(letter)] do letter = letter + 1 end
      renamed[id] = id .. string.char(letter)
      used[renamed[id]] = true
      ref.id = renamed[id]
    end
    if not dropped[id] then kept:insert(ref) end
  end
  if doc.meta.references then doc.meta.references = kept end
  doc.blocks = doc.blocks:walk {
    Cite = function(cite)
      for _, citation in ipairs(cite.citations) do
        citation.id = renamed[citation.id] or citation.id
      end
      return cite
    end
  }
  return #kept
end

function Pandoc(doc)
  doc.blocks:walk { Cite = function(cite) found.live = found.live + #cite.citations end }

  local file = io.open("typed.bib", "r")
  if not file then
    doc.meta["apa7maker-citations"] = pandoc.json.encode(found)
    return doc
  end
  local source_text = file:read("a")
  file:close()
  local ok, library = pcall(pandoc.read, source_text, "biblatex")
  local references = ok and library.meta.references or {}
  found.sources = #references
  if #references == 0 then
    found.problem = ok and "empty" or "unreadable"
    doc.meta["apa7maker-citations"] = pandoc.json.encode(found)
    return doc
  end

  local ids = {}
  for _, ref in ipairs(references) do ids[str(ref.id)] = true end
  local titles = read_sources(references)
  found.live_sources = agree(doc, ids, titles)

  local blocks = doc.blocks
  local first, last = find_list(blocks)
  if first then
    local list = pandoc.Blocks({})
    for i = first + 1, last do list:insert(blocks[i]) end
    read_entries(list)
  end
  local before, after = pandoc.Blocks({}), pandoc.Blocks({})
  for i, block in ipairs(blocks) do
    if not first or i < first then before:insert(block)
    elseif i > last then after:insert(block) end
  end
  before, after = walk_blocks(before), walk_blocks(after)
  if doc.meta.abstract and pandoc.utils.type(doc.meta.abstract) == "Blocks" then
    doc.meta.abstract = walk_blocks(doc.meta.abstract)
  elseif doc.meta.abstract and pandoc.utils.type(doc.meta.abstract) == "Inlines" then
    doc.meta.abstract = convert(doc.meta.abstract)
  end

  -- The typed list against the .bib file and the text
  local by_entry = {}
  for _, sources in pairs(by_year) do
    for _, source in ipairs(sources) do
      local entry = entry_of(source)
      if entry and (not by_entry[entry] or cited[source.id]) then
        by_entry[entry] = source
      end
    end
  end
  found.not_in_bib, found.not_cited = pandoc.List({}), pandoc.List({})
  found.other_year = pandoc.List({})
  for _, entry in ipairs(entries) do
    local source = by_entry[entry]
    if not source then
      found.not_in_bib:insert(entry.text)
    elseif (entry.year or ""):gsub("[a-z]$", ""):gsub("%-$", "") ~= source.year then
      found.other_year:insert({ text = entry.text, year = source.year })
    elseif not cited[source.id] then
      found.not_cited:insert(entry.text)
    end
  end

  local out = before
  if first then
    out:insert(blocks[first].t == "Header" and blocks[first]
      or pandoc.Header(1, "References"))
    -- The new list says all that the old one did
    found.list_replaced = #entries > 0 and #found.not_in_bib == 0
      and #found.not_cited == 0 and #found.other_year == 0
      and #found.unmatched == 0
    if not found.list_replaced then
      for i = first + 1, last do out:insert(blocks[i]) end
    end
  end
  out:extend(after)
  doc.blocks = out

  -- In words, by what there is to do about them
  local left = {}
  for _, kind in ipairs({ "year", "authors", "unclear", "form", "missing" }) do
    left[kind] = pandoc.List({})
  end
  for _, item in ipairs(found.unmatched) do
    local more = pandoc.List({})
    if item.count > 1 then more:insert(item.count .. " times") end
    if item.why == "year" then
      more:insert(table.concat(item.years, ", ") .. " in the .bib file")
    end
    local kind = (item.why == "several" or item.why == "letter") and "unclear"
      or item.why or "missing"
    left[kind]:insert("\u{201c}" .. item.text .. "\u{201d}"
      .. (#more > 0 and " (" .. table.concat(more, "; ") .. ")" or ""))
  end
  found.left, found.unmatched = left, #found.unmatched
  doc.meta["apa7maker-citations"] = pandoc.json.encode(found)
  return doc
end
