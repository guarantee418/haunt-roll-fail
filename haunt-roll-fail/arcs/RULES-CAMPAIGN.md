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

## The new campaign kit's updated core cards

Campaign setups have a "Campaign cards" choice: Updated (the default, the new kit's) or Original (every campaign
made before it, which replay unchanged). `UpdatedCampaignCards` turns on `game.updated` and
`UpdatedCampaignExpansion` in `game-campaign-updated.scala`, first among the campaign expansions:

- Titles: the Outlaw title placed on a card when declaring (the player becomes an Outlaw at the end of the round,
  losing Senior Regent), Regent Probate (a Summit action, with the First Regent's consent; returning one of their
  Favors forces it; no Imperial trophies), flipped to Imperial Regent at the start of the next act, and the Probate and
  Outlaw choices for a failed Govern the Imperial Reach demand (`Titles.unpaid`).
- The Imperial Council: becoming First Regent is a choice; agents captured there by a Regent go back to their owner
  and Regents can't ransack it (`Titles.returns`, `Titles.noRansack`); the steal is capped at the chapter.
- The edicts: Guild Envoys Convene (every player count) and the three Govern the Imperial Reach policies' new bonuses
  (`PeaceBonusAction`, `UpdatedEscalationAction`, `WarBonusAction` in `game-blight.scala`, with `game.demandPaid`).
- The five new Vox cards, `ucc01` to `ucc05`, in place of the base court's last five.

Art: `tools/campaign-kit-art.py` cuts the kit's TTS sheets; the updated empire aids keep the original names in the
asset lists, conditioned on the option, and `hrf.scala`'s `sources` takes the asset whose condition holds.

The kit's Fate tweaks, also only with the updated cards (their pictures in `fate-updated/`, listed last in
`meta.scala` so they replace the originals):

- Steward I: a Senior Regent; the objective also advances by the chapter when the First Regent resolves Govern the
  Imperial Reach (`Policies.consolidate`). Imperial Quorum: the First Regent breaks the ties (`quorumTake`,
  `quorumChange`).
- Admiral I: a Senior Regent, objective 20, Requisition Ships in place of Use Imperial Foundries; advances for every
  Imperial ship placed (`Navy.placed`) and, winning an ambition as a Regent, for each cluster with an Empire-controlled
  system. Rogue Admirals has no prelude any more and a crisis, burying a guild card held (`RogueAdmiralsCrisis`).
- Magnate II: objective 11; the Monopolies rule in place of Monopoly Consent, its crisis returning the held Monopoly
  with the fewest resources in the supply, the player with initiative breaking ties (`MonopoliesCrisis`).
- Stone-Speakers: declaring, roll the event die: Crises are resolved, Edicts steal an Awake Golem from a Rival.
- Spreading the Faith teaches with a Loyal city or a city in a system the Believer controls, and scraps no Faithful
  card. This engine has no discard pile (played cards go back to the deck), so the card scrapped is picked as before.
- Hegemon II: objective 18, 16 or 14 by the number of players. Happy Hosts' Pacify is a Secure action.
- Pirate III: three False Rumors, each Rumor on its own planet.
- Peace Dividends: then the Peacekeeper places a ship at the gate of each cluster at Peace.
- Judge's Chosen: tied for first, the Chosen takes first and the other tied Rivals second; it still counts as a tie
  for the Judge.
- Uncovering Clues and Well of Empathy play as before (the right-hand player placing the Clue only hides the
  Portal at the table).

Readings: Become a Regent is offered only to the Summit's caller; Free States Revolt secured gives one resource of a
freed city's system for each city freed; Guild Conspiracy secured puts the top guild card of the discard on top of the
court deck. Guild Envoys Depart (two players) isn't played: Convene is used at every count.

## The new campaign kit's new Fates

The kit's seven new Fates are dealt with the updated cards only (`Fates.kit1` to `kit3` in `game-blight.scala`, by
the act they start in; `Fates.forAct`). Their Fate cards are cut into `fate/fate-co.webp` ... `fate-ma.webp`.

- Councilor (Acts I to III, `fate-councilor.scala`; cards `co/`): its Council Seats flip to Policy Agreements, which
  hold the Imperial Policy (no Switch, no Quorum change) and keep their holder from becoming First Regent until the
  next Summit is called (`Council.summitStarts`). Its Summit actions (Shape Policy, Administer, forgiving a Probate,
  Honor) are negotiation items given by the player whose consent they need (`Council.negotiationItems`, `execute`).
  The laws Imperial Protection (no harm in a Truce), Imperial Surveillance (captured agents go back, no ransacking),
  Imperial Celebration (a Regent second scores the city bonus when a Regent wins) and the Prime Council come from
  Institute Policy Regime and the Imperial actions of Govern the Imperial Reach (`Council.imperialAction`). The
  Inquisitor, Supplicants, Whisperers and the two Auditors are the Reach court's cards (`ReachCourtExpansion` is on
  in every updated campaign). Readings: a new First Regent is noticed by comparing with the chapter's start
  (`Council.watch`); Act II replaces a seat only if one is held; Honor doesn't check who became Regent at that Summit.

## Testing

`ARCS_FULL=1 ARCS_GAMES=16 sbt "runMain arcs.Host"` (the host setup of `RULES-REACH.md`) plays whole campaigns,
three acts, with the bots, on the updated cards (`ARCS_ORIGINAL=1` for the original ones); `game-error-*.txt` files are left for the games that stopped. Games stopped at about
4000 actions with "Cannot throw exception because null" reached the length cap; they aren't rule bugs.
