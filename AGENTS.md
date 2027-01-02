# AGENTS.md — Coding Agent Guide for `central-bank-simulator`

A browser game in which the player runs a central bank inside a simulated economy. Written in Haskell, targeting the GHC Wasm backend with Miso and `dunai` FRP.

`CLAUDE.md` is a symlink to this file. Edit `AGENTS.md` only.

Read [`docs/DESIGN.md`](docs/DESIGN.md) before changing the economic model, the game rules, or the architecture. It holds the model's equations and the decisions already agreed with the user (§2). Update it in the same change whenever an equation, coefficient, or decision changes.

## Status

All four stages of `docs/DESIGN.md` §9 are implemented: the simulation core, a game in the browser with modes A, B and C, a sandbox, scenarios with hidden traits, spoiler mode, and the open economy (§5.14). A country with `openness = 0` behaves exactly like a closed economy. The sibling project [`konn/slidenotes`](https://github.com/konn/slidenotes) (locally `../slidenotes`) is the reference for the Miso + `dunai` + Wasm setup.

## Haskell workflow

- Use the `/haskell` skill for all Haskell work: coding, testing, and review. Its completion gate must pass before a task is called done.
- **Format Haskell sources with `tilia`, not `fourmolu`.** This overrides the formatter choice in `/haskell` and `/haskell-format`. Settings are in `tilia.toml`.
  - Format everything: `tilia inplace`. Format one component: `tilia inplace central-bank-simulator:lib:central-bank-simulator`. It takes cabal components, not file paths.
  - Check: `tilia check`
- Format `.cabal` and `cabal.project*` files with `cabal-gild --io <file>`. Run it after adding or removing a module, so that the `-- cabal-gild: discover` lists stay correct.
- Build with cabal, one package at a time: `cabal build central-bank-simulator`, `cabal test central-bank-simulator`. Do not use stack or call `ghc` directly.
- `cabal.project` is for native GHC and HLS, `cabal-wasm.project` for the browser build. Both import `cabal-common.project`.
- Build the game with `ci/scripts/build-web.sh` (`--fast` skips `wasm-opt`), then serve `_site/` with `node ci/scripts/serve-web.mjs` and open http://localhost:8000/. Every push to `main` publishes the game to GitHub Pages (`.github/workflows/pages.yml`). Miso draws on animation frames, so a hidden tab runs slowly; measure speed only in a visible one.
- Prefer `(<>)` to `(++)`, including for lists and strings.

## Code map

Package `central-bank-simulator`, the pure core, under `src/CentralBank`:

- `Economy.State`, `Economy.Params`, `Economy.Dynamics`: the state vector and integrator, the coefficients (including `Doctrine`, how far people follow standard economics) and calibration, and the behavioural equations
- `Economy`: the economy as an `MSF`, and the defeat conditions
- `Fiscal`: who decides fiscal policy. Independent governments grant relief at random and can lose elections to other parties; a consolidated government obeys the player. `PersuadableGovernment` only listens to requests, `BargainingGovernment` makes demands as well
- `Council`: what governments demand from the governor in mode B, what they owe each other, promises, the reputation of independence, and the `Rumour`: how people argue whether the governor is flexible or obedient (`docs/DESIGN.md` §5.19). `Game` keeps the `Relations`; the economy only learns the reputation
- `Habits`: how the player's years in office change the nature of the country, by up to a quarter (`docs/DESIGN.md` §5.20). `Economy.Dynamics.shaped` applies it to the coefficients
- `Bubble`: fads, some of which grow into bubbles in quiet times and burst at an unknown moment. Unlike other incidents they depend on the player. The public must not learn which fad is the seed of a bubble (`Craze` is public, `Turn` is not)
- `Wages`: waves of wage demands, which spread while prices rise and workers are scarce (`docs/DESIGN.md` §5.21). They depend on the player, too, and only the later stages prompt meetings. The true momentum belongs into spoiler mode
- `Markets`: the prices of shares and land, which mirror the economy and never affect it
- `Foresight`: three forecasters with different beliefs, and how people divide their attention among them. They must never see future events
- `Disturbance`, `Random`: supply shocks, fluctuations, incidents, and seeded random streams, with `random` and `mwc-random`. Which numbers come out is not part of the specification. Kept games go on all the same (§8.9)
- `Simulation`: closes the loop between all of the above and the player's actions
- `Scenarios`: the focal situations of §6 as controlled experiments
- `Countries`: the same situations as countries to govern in the sandbox
- `Assignments`: the scenarios, whose countries get hidden traits from the seed, and may be in a crisis that a predecessor caused
- `Report`: the published statistics and the news, which are all that the UI may show
- `Survey`: how late and how wrongly the statistics are published, and their revisions
- `Assessment`: separate grades for prices, jobs, finance and fairness
- `Replay`: a game as the list of its decisions, and back. The names of the settings are in the players' browsers: keep the old ones
- `Keep`: values that can be kept as data, with the fields by name, and read back even if some are missing
- `Revival`: what is kept of a country, and how to go on with it in a later version (`docs/DESIGN.md` §8.9). The names of the kept fields are in the players' browsers, and `test/golden/kept-names.txt` lists them. A new field of `Game.Memory` needs its value for older games in `guessed`, and a new line in that list. After renaming a field or changing its meaning, add a step to `migrations`, which also raises the version. Never refuse a game because the model has changed
- `Estimate`: the likely state of a country according to its published statistics only, for games without a state
- `Glimpse`: the true values behind statistics that are still to be revised
- `Hindsight`: the true course of a game and its replays under other policies. The UI may use it only in spoiler mode
- `Game`: meetings, approvals, terms of office and the passage of time, including the years before the player takes office

Package `central-bank-web`, the browser UI, under `src/CentralBank/Web`:

- `Model`: the UI state and its pure reaction to messages. Put logic here and test it on native GHC
- `Choice`: what the player picks before a game. A new field needs a default in `usual`, and a line in `Archive`
- `Pace`: how fast the time runs and which meetings the player attends. The browser remembers it for all games, apart from the archive
- `Archive`: the JSON of kept games (`docs/DESIGN.md` §8.8). `reopen` chooses between the state, the decisions and the statistics. Before publishing a version with other rules, add some of its unfinished games to `test/saves/`, which every later version must be able to resume. Add things with a default for games that lack them; a new figure of `Report` belongs into `blank` and `columns`, as a `Maybe` that is `Nothing` in `blank`, or games that lack it do not count as the same game. Raise `format` only if old games cannot be read at all
- `Dial`, `Statistic`: the instruments and the published figures that the UI talks about
- `Briefing`: the staff's textbook judgement, from published statistics only
- `Press`: what is on the front page: fresh news, a crisis that goes on, or a light story
- `Tab`: how the charts and the detailed figures are divided, and which tabs hide something alarming
- `Traits`: the hidden nature of a country, told by how it differs from the world whose people follow standard economics to the letter (the baseline with `leaning 1`, introduced as 人々が標準的な経済学の通りに動く世界 and then called 標準の世界). Never present MMT as the norm. Only `View.Backstage` may show it. Its figures come from the equations, so update it after changing one
- `Influence`: what each instrument generally does in an ordinary country that trades, for the guide, both under standard economics and under MMT. The tests compare it with the simulation, so update it after changing an equation
- `Theme`: light or dark colours. `static/theme.js` applies and remembers them; `style.css` must look at the `data-theme` of `<html>`, never at `prefers-color-scheme`
- `App`: the Miso component, with the clock, the archive and the theme as its only effects
- `View`, `View.Chart`, `View.Axis`: screens and charts
- `View.Backstage`: spoiler mode, the only screen that may show hidden values
- `Texts`: reads `texts/ja.yaml`, which holds the names, news and stories. Put such texts there, not into the program. `ci/scripts/build-texts.sh` checks the file and puts it into `_site/`, without a new Wasm build
- `View.Words`, `View.Glossary`: labels of controls and figures, numbers in words, and the explanations of terms
- `static/`: page, styles, the Wasm loader, `theme.js`, which runs before the first paint, `sound.mjs`, which turns the `data-*` attributes of `<main>` into sounds, `scroll.mjs`, which shows new screens and panes from their beginning, and `archive.mjs`, which keeps games and the pace in the local storage and carries games to other browsers in files and on the clipboard. `ci/scripts/assemble-web.sh` puts all of it, except the page, into a folder of `_site/` named after the contents, so that browsers never mix the cached files of two versions
- `card/`: the picture that other sites show for a link to the game. `ci/scripts/draw-card.sh` draws it from `card.html` and the title in `texts/ja.yaml`; run it after changing either, and commit the picture. The description is in `static/index.html`

`cabal run central-bank-simulator -- assignments|difficulty|council|situations|incidents|levers|parties|governance|survival|waves|powers|doctrine|revival` reproduces the numbers in `docs/DESIGN.md` §6. `waves` measures mode A and `powers` mode C, both without and with waves of wage demands, like `council` for mode B. `doctrine` measures how hard the sandbox is by how far people follow standard economics. `revival` measures how well the statistics alone bring back a country (§8.9). `assignments`, `difficulty`, `council`, `waves`, `powers`, `doctrine` and `revival` accept names of countries, such as `difficulty Ordinary CurrencyCrisis`, so that several can run at the same time. After changing an equation or coefficient, run it and update the tables.

## Architecture rules

- Miso is the only owner of UI and application state. `dunai` `MSF`s are used only for the simulation core.
- The simulation core is pure and independent of the browser. It must build and be tested on native GHC.
- The economic model does not know which authority mode (A, B, or C) is active. Modes differ only in the signal that supplies the fiscal inputs.
- Integrate with a fixed time step that is independent of the frame rate. The same seed and the same player actions must reproduce the same run.
- Keep true state (`Snapshot`) and published statistics (`Report`) as separate types, so that the UI cannot show hidden values outside spoiler mode.

## Model invariants to test

Check these as properties over arbitrary valid coefficients and policy sequences, not only for the default scenario:

- The bank balance sheet holds although it is never imposed: reserves + loans + bank-held bonds = deposits + bank equity.
- The government deficit, including bank recapitalisation, equals the sum of private net lending.
- Both identities also hold across a bank resolution event, which is a discrete state update between integration steps.
- Sensible governance may end in defeat, but never in divergence. This is not an educational game, so there is no promise that sensible play never loses. The goal for the difficulty is that somebody who plays a few times wins more often than not: with a suitable policy, two full terms are more likely than not in every scenario (`difficulty` measures this).
- An economy that the player has wrecked may diverge, but this must surface as a `Collapsed` outcome (`docs/DESIGN.md` §5.10). No non-finite value may leave `economy`.
- With no shocks and unchanged policy, the calibrated initial state stays on its balanced growth path, whatever the `Doctrine`.
- `leaning 0` is the MMT-like model of `docs/DESIGN.md` §5.1 to §5.14, exactly. New ideas from standard economics must vanish there.

The scenario results in `docs/DESIGN.md` §6 are regression targets for qualitative behaviour. Do not pin their exact digits.

## Math notation in documents

- Write time derivatives as `\frac{dX}{dt}` (or `\frac{\partial X}{\partial t}`), never with a dot (`\dot X`).
- Use superscripts only for powers. Put labels such as "demand" or "expected" in upright subscripts, for example `C_{\mathrm{dem}}` and `\pi_{\mathrm{exp}}`.
