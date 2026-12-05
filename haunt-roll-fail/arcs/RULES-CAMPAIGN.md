# Arcs: The Blighted Reach campaign, Acts II and III

The site had Act I of the eight first Fates (Steward, Founder, Magnate, Advocate, Caretaker, Partisan, Admiral,
Believer) and left their later acts unwritten: a Fate that went on to Act II or III logged "not initialized" and
played on with no objective. Since 2026-12-05 every one of those Fates plays its Act II and Act III: the setup
card, the objective (Act III's grand ambitions, `CheckGrandAmbitionsAction`), the edicts, laws and court cards it
adds, and the resolution at the Intermission. Each Fate's acts are in its own `fate-<name>.scala`, after Act I.
The card text isn't in this repository.

## Where the code is

- `fate-steward.scala`: `Policies` (the Govern the Imperial Reach and Govern with Authority edicts), Imperial
  Quorum, Navy Reprisal, Council Insiders, Imperial Sponsor.
- `fate-founder.scala`: `Commonwealth` (its members, privileged Free cities, the Commonwealth ambition marker,
  Disgrace), Call for Armistice and Mass Call for Armistice.
- `fate-magnate.scala`: `Monopolies` (holder, Closed and Open Economy), Gain Monopolies, War Profiteering,
  Prospectors, Extortion.
- `fate-advocate.scala`: Advocate's Demand, Guild Fair, the Guildmasters, Guild Loyalty, Guild Supremacy
  (`scoringIcons` in `game.scala`).
- `fate-caretaker.scala`: the Librarians, Golem Worship, Golems Sate Their Appetite (`GolemsOf`).
- `fate-partisan.scala`: People's Hero (`Partisans.heroic`), Guilds Decry Terror, Terror Strike, Sower of Division.
- `fate-admiral.scala`: Command Chaos, Mass Uprising, Martial Law (`Navy.commands`, used by `ruleValue` and
  `rulesAOE` in `game.scala`; trophies and captives counted by `Navy.trophy` and `Navy.captive`).
- `fate-believer.scala`: the Doctrine and Ideals (`Ideals`; `game.doctrine` and `game.doctrineMarkers`, shared with
  the Lost Vaults' Last Testament), Set Doctrine and Set Lay Doctrine, Doctrinal, Repressed and Dominant Faith,
  Breaking the Faith (`Ideals.broken`, from `DealHitsAction`).

## Readings and simplifications

- The summit actions some laws name (Guild Negotiations, Knowledge Set Free, Monopoly Consent) are shown as laws
  but not played.
- The Commonwealth's catapult privilege isn't played. Disgrace comes with any harm in a system with a Free city.
- Sower of Division doesn't spend the agent.
- Martial Law: a Regent other than the Admiral without Imperial Officers or Rogue Admirals neither controls Empire
  systems nor commands the Imperial fleet; the catapult rule isn't played.
- The Admiral's Act II objective counts Outlaw trophies and Regent captives taken while a Regent, and at the end of
  each chapter the planets the Empire controls.
- Believer: a Faithful card counts for the turn it is played face up (`f.displayed`). Ideals are placed only when
  declaring with the card led; declarations from other effects (Lesser Regent, Galactic Bards) don't check them.
  Set Lay Doctrine reveals each player's highest Faithful card in hand. With Act II failed, no more Ideals are
  placed. In Act III the Doctrine starts on the Ideal with more markers (Wisdom on a tie), and Guide the Flock counts
  the ambition markers on ambitions with Ideals.

## Testing

`ARCS_FULL=1 ARCS_GAMES=16 sbt "runMain arcs.Host"` (the host setup of `RULES-REACH.md`) plays whole campaigns,
three acts, with the bots; `game-error-*.txt` files are left for the games that stopped. Games stopped at about
4000 actions with "Cannot throw exception because null" reached the length cap; they aren't rule bugs.
