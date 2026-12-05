# Oath: Chronicles of Empire and Exile — rules notes

Working notes for the HRF adaptation (package `oath`), from memory (Cole Wehrle,
Leder Games, 2021) — **no rulebook PDF or TTS mod has been found for this one yet**
(see `HANDOFF.md`, What is missing). Nothing here should be trusted as exact; treat
every noun below (site names, suit names, card counts) as a placeholder until checked
against the real rulebook, the way Northgard's and Pincer's RULES.md were checked
against theirs. Card text is always right once we have the cards.

## The shape of the game (fairly confident)

- Roles, not pre-picked factions: one player is the **Chancellor** (controls the
  Capital/Hearth, benefits from the empire's stability); every other player is an
  **Exile**, each pursuing a face-down **Vision** card (a win condition) that was
  dealt to the Chancellor at the start of the Chronicle. An Exile may **swear an
  Oath** to the Chancellor's empire and become a **Citizen**: a Citizen shares the
  Chancellor's fortunes (and the Chancellor's Vision) instead of their own, in
  exchange for benefits (use of the Chancellor's resources, a say that Exiles don't
  get) — the title of the game. This is architecturally the opposite of Root's and
  Northgard's fixed factions: `Faction` here should be generic player seats (as
  `coup`'s moons are), with Chancellor / Exile / Citizen tracked as mutable game
  state, not a setup pick. (**Needs verification**: the exact benefits and costs of
  Citizenship, and whether the Chancellor picks who may swear or an Exile can
  unilaterally.)
- **The Chronicle**: Oath is meant to be played as a connected series of games (an
  "Age"), each one's outcome (who holds which Sites, which relics and banners are
  where, the Vision that resolved, the World Deck's shuffled-back composition)
  carried into the next by hand on a paper Chronicle Tracker, not just a single
  isolated game. A single stand-alone game ("First Game" setup) is also supported.
  For this site, a single stand-alone game is the realistic first target; the
  multi-game Chronicle bookkeeping is a stretch goal once the single-game rules
  work (parallel to how Northgard shipped the base game before its expansions).
- **The board**: Sites connected by paths/roads, grouped into a small number of
  named Regions (believed to be three, one of them the Chancellor's home region
  around "the Cradle" — **names need verification**), each Site holding a double-
  sided Site card (its resources/terrain) and any Denizens (face-up World Deck
  cards) occupying it. A ruined Site becomes an **Edifice** (flipped to a worse,
  partly-ruined version) rather than being removed from the map.
- **Resources**: two currencies, **Favor** (suited — six suits, believed to be
  Discord, Order, Arcana, Hearth, Beast and Nomad, **names need verification**) and
  **Secrets** (unsuited). Denizens and Site abilities generate both.
- **Pieces**: cube **warbands** (military presence/control markers) per player, and
  special pieces — **Relics** (powerful unique items sitting at Sites or carried by
  a player) and **Banners** (suit-linked, held by a player, giving an edge tied to
  that suit's Favor).
- **Turn structure** (believed, low-to-medium confidence on specifics): the active
  player takes one Major Action from **Travel**, **Muster** (place/grow warbands at
  a Site they control), **Trade** (convert a Site's production into Favor/Secrets)
  or **Campaign** (attack a Site, resolved with each side's force plus suited
  bonuses); other players may react to it by spending a card's printed ability.
  **Needs verification**: the exact list and order of minor actions (Recover a
  Relic/Banner is believed to be one), whether a turn always gets exactly one
  Major Action, and what ends a round/triggers the endgame's Vision check.
- **Denizens** (World Deck cards) sit at Sites face up once revealed (by Travel,
  Campaign or a specific effect) and give their suited ability to whoever controls
  that Site, usually once per their turn.

## Status

| Part | State |
|---|---|
| Everything | not started: no code, no card/site data, no art. This file and `HANDOFF.md` only |

## What this file is not

A card list, a site list, an exact action-by-action turn sequence, or the
Chronicle Tracker's actual bookkeeping fields — those need the real rulebook (see
`HANDOFF.md`, What is missing) and shouldn't be invented from memory the way the
section above already has been for the broad shape. Nort and Pincer's RULES.md
were written against a rulebook in hand; this one so far is written against
nothing, which is the gap to close before trusting any of the details above enough
to build `game.scala` from them.
