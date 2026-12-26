// Sounds that tell when a decision is due and how tense the country is.
//
// The game describes itself in data attributes of its <main> element:
//   data-moment: running | meeting | summoned | incident | alarm | offer | farewell | over
//   data-alarm:  quiet | warning | emergency
//   data-sound:  on | off
// The switch for the sound is inside an element with data-switch="sound".
// This module only listens to them, so the game itself knows nothing about audio.
//
// If a device stays silent, open the page with #sound at the end of its address:
// the page then tells what the device says about the sound.

const LEVELS = ["quiet", "warning", "emergency"];
let context = null;
let stale = false; // whether the page was hidden since the context was made
let waiting = null; // the latest cue that could not be heard yet
let last = null;
let problem = "-"; // the latest error, for #sound
let notes = 0; // the notes played so far, for #sound

// Browsers allow sound only after the user has touched the page. A finger counts
// when it is lifted, not when it is put down, so pointerdown would be too early.
for (const gesture of ["pointerup", "touchend", "click", "keydown"]) {
  addEventListener(gesture, unlock, { capture: true, passive: true });
}

// Phones in silent mode mute the sounds of a page, unless it calls them playback,
// which also stops the music of other apps. Only do so for players who turn the
// sound on themselves. The context is made anew at once, because a running
// context may not notice the change, and only a touch allows a new one.
addEventListener("click", ({ target }) => {
  if (!target.matches?.('[data-switch="sound"] input')) return;
  const session = navigator.audioSession;
  if (!session) return;
  try {
    session.type = read()?.sound === "off" ? "playback" : "auto";
  } catch (error) {
    problem = String(error);
  }
  stale = true;
  unlock();
}, { capture: true });

// Safari on phones interrupts the sound of a hidden page. Afterwards the context
// may stay interrupted, or claim to run in silence. Only a new one is reliable.
function unlock() {
  if (stale) {
    context?.close().catch(() => {});
    context = null;
    stale = false;
  }
  if (!context) {
    context = new AudioContext();
    context.addEventListener("statechange", catchUp);
  }
  resume();
}

function resume() {
  if (context && context.state !== "running") {
    context.resume().then(catchUp, (error) => (problem = String(error)));
  }
}

document.addEventListener("visibilitychange", () => {
  if (document.hidden) stale = context !== null;
  else resume(); // It may work without a touch. Otherwise the next one helps.
});

const audible = () => context?.state === "running";

// The touch that allows sound is often the one that causes the first cue, which
// must then wait for the context. An old cue would only confuse.
function play(cue) {
  if (!cue) return;
  if (audible()) cue();
  else waiting = { cue, since: performance.now() };
}

function catchUp() {
  if (!waiting || !audible()) return;
  const { cue, since } = waiting;
  waiting = null;
  if (performance.now() - since < 1000) cue();
}

// One note: frequency in Hz, start and length in seconds, loudness from 0 to 1.
function note(frequency, start, length, loudness = 0.5, type = "sine") {
  const from = context.currentTime + start;
  const tone = context.createOscillator();
  const volume = context.createGain();
  tone.type = type;
  tone.frequency.value = frequency;
  volume.gain.setValueAtTime(0, from);
  volume.gain.linearRampToValueAtTime(0.25 * loudness, from + 0.015);
  volume.gain.exponentialRampToValueAtTime(0.0001, from + length);
  tone.connect(volume).connect(context.destination);
  tone.start(from);
  tone.stop(from + length + 0.05);
  notes += 1;
}

const cues = {
  meeting: () => [659, 880].forEach((f, i) => note(f, 0.16 * i, 0.9)),
  summoned: () => [880, 659].forEach((f, i) => note(f, 0.13 * i, 0.6, 0.45)),
  incident: () => [784, 784, 1047].forEach((f, i) => note(f, 0.11 * i, 0.3, 0.45, "triangle")),
  warning: () => [440, 349, 440, 349].forEach((f, i) => note(f, 0.22 * i, 0.3, 0.55, "triangle")),
  emergency: () =>
    [587, 415, 587, 415, 587, 415].forEach((f, i) => note(f, 0.2 * i, 0.28, 0.45, "sawtooth")),
  running: () => note(196, 0, 0.18, 0.6, "triangle"),
  relief: () => [523, 659, 784].forEach((f, i) => note(f, 0.09 * i, 1.1, 0.35)),
  offer: () => [523, 659, 784, 1047].forEach((f, i) => note(f, 0.14 * i, 0.9, 0.45)),
  farewell: () => [784, 659, 698, 523].forEach((f, i) => note(f, 0.3 * i, 1.4, 0.4)),
  over: () => [392, 330, 262, 131].forEach((f, i) => note(f, 0.38 * i, 1.4, 0.6, "triangle")),
};

function read() {
  const main = document.querySelector("main[data-moment]");
  return main && { ...main.dataset };
}

function react() {
  const now = read();
  // Neither the guide nor the start screen describes a moment. The guide only
  // interrupts the game, so what was heard before it still counts.
  if (!now) {
    if (document.querySelector("main.choosing, main.reviewing")) last = null;
    return;
  }
  const before = last;
  last = now;
  if (now.sound !== "on") return;
  if (now.moment !== before?.moment) {
    play(cues[now.moment === "alarm" ? now.alarm : now.moment]);
  } else if (before.sound !== "on") {
    play(cues.meeting); // Turning the sound on proves that it works.
  } else if (LEVELS.indexOf(now.alarm) < LEVELS.indexOf(before.alarm)) {
    play(cues.relief);
  }
}

new MutationObserver(react).observe(document.body, {
  subtree: true,
  childList: true,
  attributes: true,
  attributeFilter: ["data-moment", "data-alarm", "data-sound"],
});

// A quiet pulse while time runs in a tense country, faster in an emergency.
let beats = 0;
setInterval(() => {
  beats += 1;
  const now = read();
  if (!audible() || !now || now.sound !== "on" || now.moment !== "running" || document.hidden) return;
  if (now.alarm === "emergency" || (now.alarm === "warning" && beats % 2 === 0)) {
    note(82, 0, 0.22, 0.9);
    note(82, 0.2, 0.22, 0.6);
  }
}, 900);

if (location.hash === "#sound") {
  const line = document.createElement("p");
  line.style = "position: fixed; inset: auto 0 5rem; margin: 0; padding: 0.5rem; background: #000; color: #fff; z-index: 99";
  document.body.append(line);
  setInterval(() => {
    line.textContent = [
      `sound: ${context?.state ?? "none"}`,
      `clock ${context?.currentTime.toFixed(1) ?? "-"} s`,
      `${notes} notes`,
      `session ${navigator.audioSession?.type ?? "unknown"}/${navigator.audioSession?.state ?? "-"}`,
      `switch ${read()?.sound ?? "-"}`,
      `error ${problem}`,
    ].join(" | ");
  }, 500);
}
