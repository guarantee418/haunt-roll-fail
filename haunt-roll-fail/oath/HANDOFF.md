# Oath handoff notes

Notes for the next agent on **Oath with the New Foundations expansion** (package `oath`). Read this,
then `RULES.md` (rules summary with the official rule numbers, open questions, status), then
`CARDS.md` (the card list; the data is `cards.json`).

Started 2026-12-04. The owner thought an earlier session had begun Oath, but nothing of it was in
this repository (no `oath` folder, branch or commit in `guarantee418/haunt-roll-fail`), so that
session is the first. Its first pass used the 2021 first edition (Leder's official TTS mod,
Workshop 1982113586, and RulesPal's summary of the first-edition Law of Oath); the owner then asked
for **New Foundations**, so everything here was redone from the New Foundations sources below. The
first-edition notes are only in git history; don't mix the editions.

## Sources

- **Rules**: https://rules.buriedgiant.com/?product=oathnf, Buried Giant's official rules library
  ("First Printing, Updated Nov 30, 2026", with errata). The page is an app whose rules are a data
  literal inside one of its script chunks (`oathnf:{"en-US":{p1:{rules:[...`, nested sections with
  `name`, `pretext`, `children`); the errata are a separate `oathnf:{"en-US":[...]}` list in the same
  chunk. It can be read without running the app's code by parsing that literal. Don't commit the
  rules text (this repository is public); `RULES.md` summarizes it with its rule numbers.
- **Cards**: https://cards.buriedgiant.com, data at `https://cardcdn.buriedgiant.com/cards.json`
  (`faq.json`, `errata.json` beside it). `tools/nf-cards.py` makes `cards.json` (here) and
  `CARDS.md`: the 462 core New Foundations cards and the optional 60-card **Denizen Deck**
  (`"addon": true`). Card images: each card's `image`, `cardcdn.buriedgiant.com/cards/oath/en-US/<name>.webp`.
  The first edition's "Base Game Only" cards and the Clockwork Adversaries are left out.
- **Boards and pieces**: the community TTS mod "Oath: New Foundations" (Workshop **3352571392**,
  updated 2026-02-14, linked from the publisher's New Foundations backer updates). Its save is BSON
  (download without Steam as in `nort/HANDOFF.md`: `ISteamRemoteStorage/GetPublishedFileDetails`
  gives `file_url`). Art on Dropbox: the map, `Foundation-Board.jpg`, `foundation-tiles2.jpg`,
  `player.jpg`/`player2.jpg` (boards), `Player-Reference.jpg`, `setup.jpg`, `Start.jpg`, `legacy.jpg`,
  the sites one image each (`OathSite*.jpg`), and the pieces. Only its 24 sites carry names; its
  other cards are unnamed, so use the card database for card data.

## State

- No code. `oath/` isn't in `common.sbt`, so `.scala` files can be added before the game is wired
  in, as `brass/` is.
- Data: `cards.json` (text, suit, action tag, battle plan flag, edifice sides with `flipSide`,
  sites' `meta.cardcapacity` and `meta.defense`, image URL).
- Names for when there is code: meta `oath`, URL `/play/oath`, package `oath`, images in
  `webp2/oath/images/`.
- Architecture, decided before any code: `Faction` should be generic seats (like `coup`'s moons),
  not picked factions. In New Foundations a seat is a **lineage** (a color) and its **role**
  (Exile, Citizen, Chancellor) changes during and between games; the first game has no Chancellor at
  all. Keep the role in `Game` state, with the lineage's color separate from the purple Imperial
  warbands it uses as an Imperial.

## What is missing (needed before building)

1. **The campaign's shape on this site.** Decided 2026-12-04 (the owner left it to this session):
   build the **first game** (rule 3, no Empire) as a complete game on its own first. Carrying a
   finished game into the next (the Atlas box, world deck, Dispossessed, legacies, starting
   advisers, Reliquary, lineage points, eras) comes later, so keep everything a game starts from
   (sites and their cards, the decks, each seat's legacies and advisers, the Foundations' sides)
   in one setup state the game is created from, never hard-coded: a later "continue the Chronicle"
   then only has to build that state from a finished game.
2. **The first game's sites**: answered from the TTS mod's Atlas Box script (see `RULES.md`, Open
   questions): all 24 shuffled, a random edifice of its suit with each Homeland, the first eight on
   the map. The Welcome to New Foundations booklet itself hasn't been seen; check it if it turns up
   (the backer updates link Dropbox folders and a "Learn to Play" PDF).
3. **Map geometry** for drawing: site slot positions on the TTS map image.
4. Clockwork Servant (solo) and Queen of Shadows (co-op) rules and cards, if wanted later (rules in
   the same rules library; cards tagged Clockwork in the card database).

## Plan

Follow Cyclades' and Brass's layout (`cyclades/HANDOFF.md`, `brass/HANDOFF.md`):

- `cards.scala`: generated from `cards.json` (a `tools/` script, as Northgard's tile data is): the
  sites, denizens, relics, edifices, Visions, legacies, Foundations; powers as effects, a card at a
  time (Northgard's `cards.scala` and `effects.scala` are the model).
- `board.scala`: the three regions and eight slots, Hinterward order, discard piles, favor banks.
- `game.scala`: seats, lineages and roles; Supply, favor, secrets, warbands, bandits; Wake/Act/Rest;
  the eight major actions (with Explore for Wide Horizons) and the minor ones; Campaign with the
  real dice faces; the Oathkeeper and Usurper Limiter; the wins with and without the Empire;
  Citizenship.
- First the **first game** (3, no Empire), then later-game setup with Foundations, then the
  Chronicle Phase and carrying a game into the next.
- `bot.scala` (Easy, random), `host.scala` (`oath.Host`), `ui.scala`, `meta.scala`, `styles.scala`,
  `serialize.scala`, `package.scala`, `tools/oath-art.py` (card images from the card database,
  boards from the TTS mod).

Then add `oath` to `common.sbt` and `oath.Meta -> oath.UI` to `HRF.metaUIs` in `hrf.scala`, with
`Meta.underConstruction = true`, and only add it to `HRF.menuMetas` once a game can be played through.
