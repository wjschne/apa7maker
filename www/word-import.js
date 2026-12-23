// Converts a Word paper in the browser, for the "Start from a Word paper"
// box on the Title and Authors tab.
//
// The work is done by pandoc, compiled for the browser, in converter/. That
// folder is not part of the app: a shinylive export would put all of it in
// app.json, which everyone downloads. It sits beside the app on the website,
// and is fetched only when somebody chooses a file. The paper is never sent
// anywhere.
//
// R is given the text and what the filter found. The pictures and the .bib
// stay here until the download is made, since R has no use for them.
(() => {
  // On the website the app runs in a frame at <site>/app_<id>/, a folder the
  // service worker makes up. In a local run app.R serves the folder itself.
  const here = window.location.href;
  const inFrame = here.match(/^(.*\/)app_[^/]*\//);
  const root = new URL("converter/", inFrame ? inFrame[1] : here).href;

  let worker, count = 0, turn = 0;
  const waiting = {};
  let paper = null; // { bib, media } of the last paper converted
  let chosen = null, typed = null; // the Word file and the .bib file

  const fail = (why) => {
    for (const id in waiting) {
      waiting[id].reject(new Error(why));
      delete waiting[id];
    }
    worker?.terminate();
    worker = null;
  };

  // A worker is refused if it is loaded from the site directly, because of
  // the headers shinylive sets on the frame, so it starts from a line of
  // text that imports it. Nothing relative resolves from there, hence href.
  const start = () => {
    const line = `import ${JSON.stringify(root + "worker.js")};`;
    const url = URL.createObjectURL(new Blob([line], { type: "text/javascript" }));
    worker = new Worker(url, { type: "module" });
    worker.onerror = () => fail("The converter could not be loaded.");
    worker.onmessage = ({ data }) => {
      const asked = waiting[data.id];
      if (!asked) return;
      if (data.ready) return asked.onready?.();
      delete waiting[data.id];
      if (data.error) asked.reject(new Error(data.error));
      else asked.resolve(data);
    };
  };

  const pandoc = (options, files, onready) => new Promise((resolve, reject) => {
    if (!worker) start();
    waiting[++count] = { resolve, reject, onready };
    worker.postMessage({ id: count, options, files });
  });

  // ---- .zip files ----
  //
  // pandoc hands the pictures back as a .zip. The download is that same .zip
  // with the text files added to it, so all that is needed is to find its
  // directory, and to write entries that are not compressed.
  const table = Uint32Array.from({ length: 256 }, (_, n) => {
    for (let k = 0; k < 8; k++) n = n & 1 ? 0xedb88320 ^ (n >>> 1) : n >>> 1;
    return n >>> 0;
  });
  const crc32 = (bytes) => {
    let c = 0xffffffff;
    for (const b of bytes) c = table[(c ^ b) & 255] ^ (c >>> 8);
    return (c ^ 0xffffffff) >>> 0;
  };

  const readZip = (bytes) => {
    const view = new DataView(bytes.buffer, bytes.byteOffset, bytes.length);
    let end = bytes.length - 22;
    while (end >= 0 && view.getUint32(end, true) !== 0x06054b50) end--;
    if (end < 0) return null;
    const total = view.getUint16(end + 10, true);
    const size = view.getUint32(end + 12, true);
    const offset = view.getUint32(end + 16, true);
    const names = [], places = {};
    for (let i = 0, at = offset; i < total; i++) {
      const length = view.getUint16(at + 28, true);
      const name = new TextDecoder().decode(bytes.subarray(at + 46, at + 46 + length));
      names.push(name);
      places[name] = {
        packed: view.getUint16(at + 10, true) !== 0,
        size: view.getUint32(at + 20, true),
        at: view.getUint32(at + 42, true),
      };
      at += 46 + length + view.getUint16(at + 30, true) + view.getUint16(at + 32, true);
    }
    // The text of one file in it, or nothing if it is not there
    const read = async (name) => {
      const place = places[name];
      if (!place) return "";
      const from = place.at + 30 + view.getUint16(place.at + 26, true) + view.getUint16(place.at + 28, true);
      const data = new Blob([bytes.subarray(from, from + place.size)]);
      return place.packed
        ? new Response(data.stream().pipeThrough(new DecompressionStream("deflate-raw"))).text()
        : data.text();
    };
    return {
      names,
      read,
      entries: bytes.subarray(0, offset),
      directory: bytes.subarray(offset, offset + size),
    };
  };

  const addToZip = (zip, texts) => {
    const encoder = new TextEncoder();
    const now = new Date();
    const time = (now.getHours() << 11) | (now.getMinutes() << 5) | (now.getSeconds() >> 1);
    const date = ((now.getFullYear() - 1980) << 9) | ((now.getMonth() + 1) << 5) | now.getDate();
    const parts = zip ? [zip.entries] : [];
    const directory = zip ? [zip.directory] : [];
    let at = zip ? zip.entries.length : 0;
    let count = zip ? zip.names.length : 0;
    for (const [name, text] of Object.entries(texts)) {
      const title = encoder.encode(name), data = encoder.encode(text);
      // What an entry's own header and its line in the directory share
      const shared = new DataView(new ArrayBuffer(26));
      [20, 0x0800, 0, time, date].forEach((v, i) => shared.setUint16(i * 2, v, true));
      [crc32(data), data.length, data.length].forEach((v, i) => shared.setUint32(10 + i * 4, v, true));
      shared.setUint16(22, title.length, true);
      const local = new Uint8Array(30);
      local.set([0x50, 0x4b, 3, 4]);
      local.set(new Uint8Array(shared.buffer), 4);
      const line = new Uint8Array(46);
      line.set([0x50, 0x4b, 1, 2, 20, 0]);
      line.set(new Uint8Array(shared.buffer), 6);
      new DataView(line.buffer).setUint32(42, at, true);
      parts.push(local, title, data);
      directory.push(line, title);
      at += 30 + title.length + data.length;
      count++;
    }
    const size = directory.reduce((sum, d) => sum + d.length, 0);
    const end = new DataView(new ArrayBuffer(22));
    end.setUint32(0, 0x06054b50, true);
    end.setUint16(8, count, true);
    end.setUint16(10, count, true);
    end.setUint32(12, size, true);
    end.setUint32(16, at, true);
    return new Blob([...parts, ...directory, end], { type: "application/zip" });
  };

  // ---- the box ----
  const say = (text, kind = "info") => {
    const box = document.getElementById("wordstatus");
    if (!box) return;
    box.className = text ? `alert alert-${kind} mt-2` : "";
    box.textContent = text;
  };

  const fetchFile = async (name) => {
    const answer = await fetch(root + name);
    if (!answer.ok) throw new Error("The converter could not be loaded.");
    return answer.blob();
  };

  const convertPaper = async (file) => {
    const mine = ++turn;
    const current = () => mine === turn;
    try {
      if (!/\.docx$/i.test(file.name)) {
        throw new Error("Choose a .docx file. If yours is a .doc or a Google Doc, save or download it as .docx first.");
      }
      const inside = readZip(new Uint8Array(await file.arrayBuffer()));
      if (!inside || !inside.names.includes("[Content_Types].xml")) {
        throw new Error("This does not look like a Word document. If it has a password, take that off in Word first.");
      }
      say("Getting the converter (about 16 MB, the first time only)…");
      const filters = ["readable-keys.lua", "word-citations.lua",
        "word-floats.lua", "word-import.lua"];
      const sources = typed && await typed.text();
      const scripts = await Promise.all(
        filters.map(async (name) => [name, await fetchFile(name)]));
      const files = () => ({
        "paper.docx": file, ...Object.fromEntries(scripts),
        ...(sources !== null && { "typed.bib": new Blob([sources]) }),
      });
      const reader = { from: "docx+citations", "input-files": ["paper.docx"] };
      const text = await pandoc({
        ...reader, to: "markdown", wrap: "none", "output-file": "paper.qmd",
        "extract-media": "media.zip",
        filters,
      }, files(), () => current() && say("Converting your paper…"));
      const whole = text.files["paper.qmd"] && await text.files["paper.qmd"].text();
      const note = whole && whole.match(/^<!--apa7maker (.*)-->\s*/);
      if (!note) throw new Error(text.stderr || "Nothing came back from the converter.");
      const found = JSON.parse(note[1]);
      // What does not come over, which only the Word file itself can tell.
      // A browser too old to look inside it goes without these reminders.
      found.charts = inside.names.filter((n) => /^word\/charts\/chart\d*\.xml$/.test(n)).length;
      try {
        found.comments = /<w:comment\s/.test(await inside.read("word/comments.xml"));
        found.changes = /<w:(ins|del)\s[^>]*w:author/.test(await inside.read("word/document.xml"));
      } catch (e) {
        console.warn("apa7maker could not look for comments:", e);
      }

      // The .bib file that was given, if there was anything in it, and then
      // the sources cited with Zotero that are not in it
      const cites = found.typed;
      const given = cites.sources > 0 ? sources.trimEnd() + "\n" : null;
      let bib = given;
      if (cites.live > 0 && (!given || cites.live_sources > 0)) {
        const refs = await pandoc({
          ...reader, to: "biblatex", standalone: true,
          "output-file": "references.bib", filters: filters.slice(0, 2),
        }, files());
        const live = refs.files["references.bib"] && await refs.files["references.bib"].text();
        bib = [given, live].filter(Boolean).join("\n") || null;
      }
      const media = text.files["media.zip"]
        ? readZip(new Uint8Array(await text.files["media.zip"].arrayBuffer())) : null;
      // Another file was chosen while this one was being converted
      if (!current()) return;
      paper = { bib, media };
      Shiny.setInputValue("wordpaper", {
        name: file.name,
        body: whole.slice(note[0].length),
        found: JSON.stringify(found),
        sources: (cites.sources || 0)
          + (bib && bib !== given ? (bib.slice(given ? given.length : 0).match(/^@/gm) || []).length : 0),
        pictures: media ? media.names.length : 0,
      }, { priority: "event" });
      say("");
    } catch (e) {
      if (current()) say(`Your paper could not be converted. ${e.message}`, "danger");
    }
  };

  document.addEventListener("change", (e) => {
    if (!e.target.matches?.("#wordbox input[type=file]")) return;
    const file = e.target.files[0];
    if (e.target.matches("[data-file=bib]")) {
      if (file && !/\.bib$/i.test(file.name)) {
        e.target.value = "";
        typed = null;
        say("Choose a .bib file. In Zotero, right-click your collection, choose Export Collection, and pick BibTeX.", "danger");
        return;
      }
      typed = file || null;
      // Its citations are looked up again with the file that is there now
      if (chosen) convertPaper(chosen);
      else say("");
    } else if (file) {
      chosen = file;
      convertPaper(file);
    }
  });

  // ---- the download ----
  //
  // R sends the finished document each time it is built, and the button that
  // R puts beside it makes the .zip.
  let documents = null;
  const listen = () => Shiny.addCustomMessageHandler("worddocument", (m) => { documents = m; });
  if (window.Shiny?.addCustomMessageHandler) listen();
  else document.addEventListener("DOMContentLoaded", listen);

  document.addEventListener("click", (e) => {
    if (!e.target.closest?.("#downloadword") || !documents) return;
    const texts = { "paper.qmd": documents.qmd };
    if (paper?.bib) texts["references.bib"] = paper.bib;
    if (documents.todo) texts["to-do.md"] = documents.todo;
    const link = document.createElement("a");
    link.href = URL.createObjectURL(addToZip(paper?.media, texts));
    link.download = "paper.zip";
    document.body.append(link);
    link.click();
    link.remove();
    setTimeout(() => URL.revokeObjectURL(link.href), 60000);
  });
})();
