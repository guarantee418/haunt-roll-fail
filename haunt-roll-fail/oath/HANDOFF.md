# Oath handoff notes

Session 1, 2026-12-04: starting from nothing. The owner mentioned a previous session
may have made progress on this, but it isn't in this repository (no `oath/` branch,
commit or directory anywhere in `guarantee418/haunt-roll-fail`'s history as of this
session) and isn't in session history either — whatever was done wasn't pushed, or
was in a different checkout. Treat this as the first session.

`RULES.md` has the rules as best remembered (Cole Wehrle, Leder Games, 2021), with
every specific flagged **needs verification**: there is no rulebook PDF, TTS mod or
BGG file for this one in hand yet, unlike Northgard (owner's Dropbox PDF) and Pincer
(the designer's draft). Read `RULES.md` first.

## State

- Nothing is built: no `.scala` files, no card/site data, no art. This folder isn't
  in `common.sbt` yet, so nothing here is compiled — `.scala` files can be added
  and iterated on before the game is wired into the build at all, exactly as
  `brass/` sits today (see `brass/HANDOFF.md` for that same parked pattern).
- Names picked for when there is code: meta `oath`, URL `/play/oath`, package
  `oath`, folder `haunt-roll-fail/oath/`, images in `webp2/oath/images/`.
- Architecture decision made now, before any code: `Faction` should be generic
  player seats (like `coup`'s Jovian moons — Amalthea, Thebe, ...), not Root- or
  Northgard-style pre-chosen factions. Oath's Chancellor / Exile / Citizen are
  roles a seat holds during a game, which can change mid-game (an Exile swearing
  Citizenship) and are assigned by play (the Chancellor is whoever drew that role
  at setup), not a setup pick. Trying to model them as `Faction`s the way Root
  models the Marquise and the Eyrie would fight the engine everywhere a Faction is
  used as a stable identity (scoring, `FactionState`, the setup screen's faction
  picker grid). A `coup`-style seat identity plus a `role : Seat => Role` lookup
  in `Game` state is the better fit; revisit only if this turns out wrong once
  `game.scala` is actually being written.

## What is missing (needed before building)

In order of value, same shape as `brass/HANDOFF.md`'s list:

1. **A rulebook source.** Oath's rulebook isn't a free public download the way
   Roxley's Brass one is. Ask the owner: does he own a physical or digital copy,
   or know of a TTS/Tabletopia mod with the cards and board scanned (the way
   Northgard's and Pincer's art and rules-gaps were filled from TTS mods and
   Discord)? Nothing past the "shape of the game" section of `RULES.md` should be
   built without this — the risk is building confidently wrong rules that later
   sessions trust as settled, the way `RULES.md` elsewhere in this repo records a
   rulebook check with a date and page count.
2. **The map**: Region names and count, the Sites in each, how they connect
   (paths/roads, which are "advanced" or otherwise restricted), which Sites are
   the Chancellor's starting Capital/Hearth, where the World Deck's face-down
   Sites go at setup.
3. **The World Deck**: every Denizen, Vision, and Edifice card — name, suit, Favor
   cost/gain, ability text, count in the deck. This is the single biggest piece of
   missing data, same role Northgard's `cards.scala` and Brass's card list play.
4. **Suits**: the real six names (or however many there are) and which resources/
   abilities key off each.
5. **The exact turn sequence and endgame**: the Major/minor action list in the
   rulebook's own words, what a Campaign resolves (I recall force plus suited
   bonuses, roll-free unlike Root's dice, but am not confident), what triggers a
   Vision check and the game's end, and how Citizenship is offered and accepted.
6. **Art.** Leder Games' own print files, a TTS/Tabletopia module, or photos/scans,
   the way Northgard's came from a Tabletopia export and two TTS mods.
7. **The Chronicle Tracker's fields**, if we end up supporting multi-game
   Chronicles rather than only stand-alone games (see `RULES.md`); lower priority
   than a working single game.

## Plan

Follow Brass's plan (`brass/HANDOFF.md`) and Northgard's file layout
(`nort/HANDOFF.md`'s "What exists" table) once there's a rulebook to build from:

- `board.scala`: Regions, Sites, connections, starting Capital; a `Check` the data
  is consistent (every path joins two Sites, no orphan Site), as Brass's plan asks
  for its board.
- `cards.scala`: the World Deck — Denizens, Visions, Edifices, their suits, costs
  and effects.
- `game.scala`: `Seat` (not `Faction`, see Architecture above), roles (Chancellor /
  Exile / Citizen) as mutable state, Favor and Secrets, warbands, relics, banners,
  the turn loop (Major actions, reactions), Campaign resolution, the Vision check
  and endgame.
- `bot.scala`: start with an Easy/random bot, as every other game here did.
- `host.scala` (JVM only): `oath.Host`, headless bot games, mirroring every other
  game's.
- `ui.scala`, `meta.scala`, `styles.scala`, `serialize.scala`, `package.scala`.
- `tools/oath-art.py`: once there's art to cut up, following the other games'
  `tools/*-art.py` scripts.

Then add `oath` to `common.sbt` and `oath.Meta -> oath.UI` to `HRF.metaUIs` in
`hrf.scala` — not `HRF.menuMetas`, and set `Meta.underConstruction = true`
(`hrf.scala` around line 1483 shows how it's used: a warning note under the game's
name and a disclaimer at the top of its menu) until there's at least a legal setup
and one full turn working end to end, the way a half-finished game shouldn't be
reachable from the main menu's game list.

## Next step

Ask the owner for a rulebook source (see What is missing, #1) before writing
`cards.scala` or `board.scala` from memory. Everything else in this file can
proceed without it (the directory, `common.sbt` entry held back, the architecture
note above), but the actual rules can't be trusted past that point without one.
