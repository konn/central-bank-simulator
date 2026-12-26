// Shows a new screen from its beginning, instead of wherever the last one was scrolled to.
//
// On a small screen the game has panes (data-pane of <main>), and it turns to the meeting
// by itself when a decision is due. The same width decides in style.css.

const small = matchMedia("(max-width: 62rem)");
let last = null;

function react() {
  const main = document.querySelector("#game main");
  if (!main) return;
  const now = { screen: main.classList[0], pane: main.dataset.pane };
  const before = last;
  last = now;
  if (!before) return;
  if (now.screen !== before.screen) {
    scrollTo(0, 0);
  } else if (now.pane !== before.pane && small.matches) {
    // The header stays out of sight if it was.
    scrollTo(0, Math.min(scrollY, main.querySelector("header").offsetHeight));
  }
}

new MutationObserver(react).observe(document.getElementById("game"), {
  subtree: true,
  childList: true,
  attributes: true,
  attributeFilter: ["class", "data-pane"],
});
