# Oath handoff notes

Notes for the next agent on Oath: Chronicles of Empire and Exile (package `oath`). Read this,
then `RULES.md` (rules summary, open questions, status), then `CARDS.md` (the card names).

Started 2026-12-04. The owner thought an earlier session had begun Oath, but nothing of it is
in this repository (no `oath` folder, branch or commit in `guarantee418/haunt-roll-fail` then),
so that session is the first.

## Sources

- **Rules**: RulesPal's summary (https://rulespal.com/oath/rulebook), in `RULES.md`. RulesPal also
  hosts Leder's two PDFs, the **Law of Oath** (`https://www.rulespal.com/rulebooks/oath.pdf`,
  3.7 MB, the technical rules) and the **Playbook** (`oath--2.pdf`, 18.6 MB, teaching and
  walkthroughs); Leder's own 2020 link to the Law returns 404, and ledergames.com refuses scripted
  requests (HTTP 429). Not read yet. An errata/clarifications PDF (March 2021) exists too.
- **Components, card names, art, FAQ**: Leder's official Tabletop Simulator mod, "Oath Official
  Scripted" (Steam Workshop **1982113586**, updated 2021-07-01, ~47k subscribers). Download it
  without Steam as `tools/tts-cards.py`'s header says (the save is BSON). In it:
  - card names by bag, made into `CARDS.md` by `tools/tts-cards.py`;
  - each card's FAQ (Q and A) in its TTS `Description`;
  - the art at `http://tts.ledergames.com/Oath/<kind>/3_2_0/...`: card sheets `cards.jpg`,
    `cards2.jpg` ... `cards10.jpg` (5x4), `lands.jpg`, `lands2.jpg`, `lands3.jpg` (2x4, sites),
    `visions.jpg` and `edificeFront.jpg` (3x2), `relics.jpg` (5x5); `map/map_1..3.jpg`;
    `players/player_board_<color>_exile.jpg` and `player_board_chancellor.jpg`;
    `misc/oath_reference_front_1/2.jpg` (the reference cards), `reliquary.jpg`,
    `oathkeeperFront.jpg`, `peoplesFavorFront.jpg`, `darkestSecretFront.jpg`, the four
    `oath_token_<goal>.png`; `dice/attack_die.png`, `defense_die.png`; the Clockwork Prince in
    `bot/` (rules cards, board, tokens, mind map);
  - a 366 KB Lua script that places and moves components; it refers to cards by TTS id, not by
    name, so it has no card data table (only the six suit names, for the favor banks).

Leave the downloads out of the repository except for what the site serves (images, cut and
converted by a `tools/oath-art.py` when there is one), like the other games.

## State

- No code. `oath/` isn't in `common.sbt`, so `.scala` files can be added here before the game is
  wired in, as `brass/` is.
- Names for when there is code: meta `oath`, URL `/play/oath`, package `oath`, images in
  `webp2/oath/images/`.
- Architecture, decided before any code: `Faction` should be generic seats (like `coup`'s
  moons), not Root- or Northgard-style picked factions. Chancellor, Exile and Citizen are roles a
  seat holds and changes during a game (Citizenship offered and accepted, a Citizen exiled or
  self-exiled), and the next game's Chancellor is the last winner. Keep the role in `Game` state
  (`role(seat)`), with the player's color (purple for the Chancellor and Citizens' warbands, the
  Exile board's color otherwise) separate from the seat.

## What is missing (needed before building)

1. **The Law of Oath read**, to answer `RULES.md`'s Open questions (Conspiracy, Campaign dice and
   force, Supply track, Travel and Search costs, ruling, first-game setup). Ask the owner before
   downloading the PDFs (`rulespal.com/rulebooks/oath.pdf`).
2. **Card data**: every card's suit, costs and power, transcribed from the card sheets (the
   names are in `CARDS.md`; which name sits at which sheet position comes from each TTS card's
   `CardID`, sheet = id / 100, position = id % 100). 23 sites, 54 starting denizens, 144 Archive
   denizens, 20 relics and the Grand Scepter, 6 edifices, 5 Visions.
3. **The map's geometry**: site slot positions on `map_1..3.jpg` (three map pieces), for drawing.
4. **The Clockwork Prince**: its rules from the bot's two rules cards, if solo play is wanted.

## Plan

Follow Cyclades' and Brass's layout (`cyclades/HANDOFF.md`, `brass/HANDOFF.md`):

- `cards.scala`: sites, denizens, relics, edifices, Visions as data, with suits and costs; powers
  as effects, one card at a time (Northgard's `cards.scala` and `effects.scala` are the model).
- `board.scala`: the three regions, their site slots, discard piles and favor banks.
- `game.scala`: seats and roles, Supply, favor and secrets, warbands, the Wake/Act/Rest turn, the
  six major and the minor actions, Campaign, Citizenship, the four wins.
- A single stand-alone game first (the Law's first-game setup), the Chronicle later: the next
  game's setup comes from the last one's end (the winner's Oath, the rebuilt World Deck, the
  sites), which on this site could be an option to start a game from a finished one.
- `bot.scala` (Easy, random), `host.scala` (`oath.Host`), `ui.scala`, `meta.scala`,
  `styles.scala`, `serialize.scala`, `package.scala`, `tools/oath-art.py`.

Then add `oath` to `common.sbt` and `oath.Meta -> oath.UI` to `HRF.metaUIs` in `hrf.scala`, with
`Meta.underConstruction = true` (an "under construction" note on the game list and a disclaimer
on its menu, `hrf.scala`), and only add it to `HRF.menuMetas` once a game can be played through.
