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
      if (problem?.name !== "QuotaExceededError" || !removeOldest(key)) throw problem;
    }
  }
}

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

  pace: () => attempt(() => localStorage.getItem(PACE), null) ?? "",
  setPace: (pace) => attempt(() => localStorage.setItem(PACE, pace)),

  // The player left the game on purpose, so do not open it again unasked.
  leave: () => attempt(() => localStorage.removeItem(CURRENT)),
};
