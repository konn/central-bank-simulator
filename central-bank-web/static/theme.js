// Light or dark colours. The page loads this before the styles, so that it never flashes
// in the wrong ones.
//
// The player's wish is "light", "dark" or "auto", which follows the device. The game
// (CentralBank.Web.App) reads and changes it here. style.css only looks at the outcome, the
// data-theme attribute of <html>, which is always "light" or "dark".

globalThis.centralBankTheme = (() => {
  const KEY = "central-bank-simulator/theme";
  const device = matchMedia("(prefers-color-scheme: dark)");
  const page = document.documentElement;
  let wish = "auto";
  try {
    wish = localStorage.getItem(KEY) ?? "auto";
  } catch {
    // No storage: the wish lasts until the page is closed.
  }

  function apply() {
    const dark = wish === "dark" || (wish !== "light" && device.matches);
    // Text changes at once, so a background that fades would leave it unreadable.
    page.dataset.repainting = "";
    page.dataset.theme = dark ? "dark" : "light";
    void page.offsetHeight; // Makes the browser settle the new colours before the fading is back.
    delete page.dataset.repainting;
  }

  apply();
  device.addEventListener("change", apply);

  return {
    current: () => wish,
    choose(wanted) {
      wish = wanted;
      apply();
      try {
        localStorage.setItem(KEY, wish);
      } catch {
        // See above.
      }
    },
  };
})();
