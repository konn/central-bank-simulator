// Sounds that tell when a decision is due and how tense the country is.
//
// The game describes itself in data attributes of its <main> element:
//   data-moment: running | meeting | summoned | incident | alarm | offer | farewell | over
//   data-alarm:  quiet | warning | emergency
//   data-sound:  on | off
// This module only listens to them, so the game itself knows nothing about audio.

const LEVELS = ["quiet", "warning", "emergency"];
let context = null;
let last = null;

// Browsers allow sound only after the user has touched the page.
for (const gesture of ["pointerdown", "keydown"]) {
  addEventListener(gesture, () => {
    context ??= new AudioContext();
    if (context.state === "suspended") context.resume();
  });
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
  if (!context || now.sound !== "on") return;
  if (now.moment !== before?.moment) {
    cues[now.moment === "alarm" ? now.alarm : now.moment]?.();
  } else if (before.sound !== "on") {
    cues.meeting(); // Turning the sound on proves that it works.
  } else if (LEVELS.indexOf(now.alarm) < LEVELS.indexOf(before.alarm)) {
    cues.relief();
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
  if (!context || !now || now.sound !== "on" || now.moment !== "running" || document.hidden) return;
  if (now.alarm === "emergency" || (now.alarm === "warning" && beats % 2 === 0)) {
    note(82, 0, 0.22, 0.9);
    note(82, 0.2, 0.22, 0.6);
  }
}, 900);
