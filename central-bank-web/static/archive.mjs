// Keeps games and the pace of time in the browser's local storage. The game (CentralBank.Web.App) calls these
// functions and knows what is in the texts; here they are only stored.
//
// Other pages may share the storage, so only keys with our prefix are ever touched.
// Without storage, or when it is full, the game goes on and is just not kept.

const ROOT = "central-bank-simulator/";
const SUMMARY = `${ROOT}summary/`;
const DETAILS = `${ROOT}details/`;
const CURRENT = `${ROOT}current`; // The game to go on with when the page is opened.
const PACE = `${ROOT}pace`; // The same for all games, and never removed to make room for them.
const TRIED = `${ROOT}tried`; // The games to which the game has tried to add their state.
const BACKUP = `${ROOT}backup`; // The last one whose state was only estimated, as it was before.
const LIMIT = 40;

const attempt = (action, otherwise) => {
  try {
    return action();
  } catch {
    return otherwise;
  }
};

const inWords = new Intl.DateTimeFormat("ja-JP", { dateStyle: "medium", timeStyle: "short" });

// Newest first. What is not even JSON cannot be from any version of the game.
function shelf() {
  const games = [];
  for (const name of Object.keys(localStorage)) {
    if (!name.startsWith(SUMMARY)) continue;
    const key = name.slice(SUMMARY.length);
    const game = attempt(() => {
      const { updated, content } = JSON.parse(localStorage.getItem(name));
      const named = Boolean(JSON.parse(content).title);
      return Number.isFinite(updated) ? { key, updated, content, named } : null;
    }, null);
    if (game) games.push(game);
    else remove(key);
  }
  return games.sort((a, b) => b.updated - a.updated);
}

function remove(key) {
  attempt(() => {
    localStorage.removeItem(SUMMARY + key);
    localStorage.removeItem(DETAILS + key);
    if (localStorage.getItem(CURRENT) === key) localStorage.removeItem(CURRENT);
  });
}

const tried = () => attempt(() => JSON.parse(localStorage.getItem(TRIED)), null) ?? [];

// Games that have a name go last.
function removeOldest(except) {
  const others = shelf().filter((game) => game.key !== except);
  const victim = others.findLast((game) => !game.named) ?? others.at(-1);
  if (victim) remove(victim.key);
  return Boolean(victim);
}

function store(name, text, key) {
  for (;;) {
    try {
      localStorage.setItem(name, text);
      return;
    } catch (problem) {
      if (problem?.name !== "QuotaExceededError") throw problem;
      if (localStorage.getItem(BACKUP) !== null) localStorage.removeItem(BACKUP);
      else if (!removeOldest(key)) throw problem;
    }
  }
}

// Files and the clipboard carry games to other browsers.
let delivered = "";

function save(text) {
  const link = document.createElement("a");
  const day = new Date();
  const two = (n) => String(n).padStart(2, "0");
  link.download = `central-bank-simulator-${day.getFullYear()}-${two(day.getMonth() + 1)}-${two(day.getDate())}.json`;
  link.href = URL.createObjectURL(new Blob([text], { type: "application/json" }));
  document.body.append(link);
  link.click();
  link.remove();
  setTimeout(() => URL.revokeObjectURL(link.href), 60000);
}

// The game cannot wait for a file, so it is told when the text is there.
function deliver(text) {
  delivered = text;
  dispatchEvent(new Event("central-bank-delivery"));
}

addEventListener("change", async ({ target }) => {
  if (!(target instanceof HTMLInputElement) || target.type !== "file" || !target.files.length) return;
  const text = await target.files[0].text().catch(() => "");
  target.value = ""; // So that the same file can be chosen again.
  deliver(text);
});

// The clipboard carries one game as a word that no messenger tears apart.
const WORD = "CBS1.";

const through = (bytes, stream) => new Response(new Blob([bytes]).stream().pipeThrough(stream));

async function pack(text) {
  const bytes = new Uint8Array(await through(text, new CompressionStream("gzip")).arrayBuffer());
  const letters = btoa(Array.from(bytes, (byte) => String.fromCharCode(byte)).join(""));
  return WORD + letters.replaceAll("+", "-").replaceAll("/", "_").replaceAll("=", "");
}

async function unpack(text) {
  const found = text.replace(/\s/g, "").match(/CBS1\.([\w-]+)/);
  if (!found) return text; // Perhaps the contents of a file.
  const letters = atob(found[1].replaceAll("-", "+").replaceAll("_", "/"));
  const bytes = Uint8Array.from(letters, (letter) => letter.charCodeAt(0));
  return through(bytes, new DecompressionStream("gzip")).text();
}

// Safari allows this only during the click, so the text has to be promised.
addEventListener("click", async ({ target }) => {
  const button = target instanceof Element && target.closest("[data-copy]");
  if (!button) return;
  try {
    const game = JSON.parse(button.dataset.copy);
    const { updated } = JSON.parse(localStorage.getItem(SUMMARY + game.key));
    const word = pack(
      JSON.stringify({ game: "central-bank-simulator", format: 1, games: [{ ...game, updated }] }),
    );
    await (globalThis.ClipboardItem
      ? navigator.clipboard.write([
          new ClipboardItem({
            "text/plain": word.then((text) => new Blob([text], { type: "text/plain" })),
          }),
        ])
      : word.then((text) => navigator.clipboard.writeText(text)));
    dispatchEvent(new Event("central-bank-copied"));
  } catch {
    dispatchEvent(new Event("central-bank-not-copied"));
  }
});

// Whatever gets into the field is taken at once: pasted, dropped or typed by a tool.
addEventListener("input", async ({ target }) => {
  if (!(target instanceof HTMLInputElement) || !target.matches(".paste") || !target.value) return;
  const text = target.value;
  target.value = "";
  deliver(await unpack(text).catch(() => ""));
});

globalThis.centralBankArchive = {
  newKey: () => String(Date.now()),

  // JSON: [[key, date in words, summary], …]
  list: () =>
    attempt(
      () => JSON.stringify(shelf().map((x) => [x.key, inWords.format(x.updated), x.content])),
      "[]",
    ),

  // Empty if there is nothing.
  details: (key) => attempt(() => localStorage.getItem(DETAILS + key), null) ?? "",
  current: () => attempt(() => localStorage.getItem(CURRENT), null) ?? "",

  // Without details, only the summary changes: the game has got another name.
  write(key, summary, details, unfinished) {
    attempt(() => {
      const before = attempt(() => JSON.parse(localStorage.getItem(SUMMARY + key)).updated);
      if (details) {
        store(DETAILS + key, details, key);
        if (unfinished) store(CURRENT, key, key);
        else if (localStorage.getItem(CURRENT) === key) localStorage.removeItem(CURRENT);
      }
      const updated = details ? Date.now() : (before ?? Date.now());
      store(SUMMARY + key, JSON.stringify({ updated, content: summary }), key);
      while (shelf().length > LIMIT && removeOldest(key));
    });
  },

  remove,

  // The details, unless they were given out before.
  untried: (key) =>
    attempt(() => (tried().includes(key) ? null : localStorage.getItem(DETAILS + key)), null) ?? "",

  // Better details for the same game, or empty ones if there are none. They replace the old ones
  // only if nobody has played on in the meantime, and never push out other games.
  improve(key, before, after) {
    attempt(() => {
      if (after && localStorage.getItem(DETAILS + key) === before) localStorage.setItem(DETAILS + key, after);
    });
    attempt(() => {
      const keys = tried().filter((other) => localStorage.getItem(DETAILS + other) !== null);
      localStorage.setItem(TRIED, JSON.stringify([...keys, key]));
    });
  },

  backUp: (key) =>
    attempt(() => {
      const [summary, details] = [SUMMARY, DETAILS].map((prefix) => localStorage.getItem(prefix + key));
      if (summary && details) localStorage.setItem(BACKUP, JSON.stringify({ key, summary, details }));
    }),

  export: () =>
    attempt(() => {
      const games = shelf()
        .map(({ key, updated, content }) => ({
          key,
          updated,
          summary: content,
          details: localStorage.getItem(DETAILS + key),
        }))
        .filter((game) => game.details);
      save(JSON.stringify({ game: "central-bank-simulator", format: 1, games }));
    }),

  delivered: () => delivered,

  // Puts a game from a file here. Unlike write, this never makes room by removing others.
  // Answers added, replaced, untouched or refused.
  take(key, updated, summary, details) {
    const when = Math.min(Number(updated), Date.now());
    try {
      const names = [DETAILS + key, SUMMARY + key];
      const before = names.map((name) => localStorage.getItem(name));
      const here = attempt(() => JSON.parse(before[1])?.updated, null) ?? null;
      if (here !== null && here >= when) return "untouched";
      if (here === null && shelf().length >= LIMIT) return "refused";
      try {
        localStorage.setItem(names[0], details);
        localStorage.setItem(names[1], JSON.stringify({ updated: when, content: summary }));
      } catch {
        names.forEach((name, i) =>
          before[i] === null ? localStorage.removeItem(name) : localStorage.setItem(name, before[i]),
        );
        return "refused";
      }
      if (localStorage.getItem(CURRENT) === key) localStorage.removeItem(CURRENT);
      return here === null ? "added" : "replaced";
    } catch {
      return "refused";
    }
  },

  pace: () => attempt(() => localStorage.getItem(PACE), null) ?? "",
  setPace: (pace) => attempt(() => localStorage.setItem(PACE, pace)),

  // The player left the game on purpose, so do not open it again unasked.
  leave: () => attempt(() => localStorage.removeItem(CURRENT)),
};
