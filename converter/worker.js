// Runs pandoc out of the way of the page, which stays usable meanwhile.
// www/word-import.js starts this and sends it one conversion at a time.
// pandoc.js is asked for at the first of them, because loading it is what
// downloads pandoc itself.
//
// One at a time, because pandoc.js keeps the files of a conversion in one
// place: a second one started early would take the first one's away.
let api, last = Promise.resolve();

onmessage = ({ data }) => { last = last.then(() => run(data)); };

const run = async ({ id, options, files }) => {
  try {
    api ??= import("./pandoc.js");
    const { convert } = await api;
    postMessage({ id, ready: true });
    const given = new Set(Object.keys(files));
    const { stderr } = await convert(options, null, files);
    const made = {};
    for (const name in files) {
      if (!given.has(name)) made[name] = files[name];
    }
    postMessage({ id, stderr, files: made });
  } catch (e) {
    postMessage({ id, error: String((e && e.message) || e) });
  }
};
