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
- Radical (Acts I to III, `fate-radical.scala`; cards `ra/`, Cadre tokens `figure/cadre-*`): Cadres are Free pieces
  (`Figure(Free, Cadre, n)`, n the place of their suit in `Resources.all`), harmed like buildings and Tough, as the
  Survivalist's Bunkers are; a destroyed Cadre goes back to the Free supply, no Trophy. Arm, Strike and Rally are the
  Repair, Battle and Influence alternatives (`Radicals.repairAlt` ...). Readings: a Strike rolls skirmish dice at ships
  only, 1 plus the planet's suit icons, at most 6; Solidarity attaches a Revolt after an ambition win at the chapter's
  cleanup; Revolt and the Freestate Congress are tucked back once secured, and attached to the Imperial Council their
  crises come first, in lane 0 (`CourtCrisesAction`); Growing Discontent is found by watching the supply
  (`Radicals.watch`), taxing or raiding a Free city draws on it once the supply is out, and it goes back at Act III;
  Council Sympathizer's Psionic goes straight to the player; under Freestate Ambitions each box's tokens compete as a
  player with no seat. Not played: the Smugglers' shuffle when stolen and the Ace Pilots' steal restriction.
- Boss (Acts II and III, `fate-boss.scala`; cards `bo/`): Clash is a Battle alternative against Rival agents beside
  yours on a court card; Mob Captain clashes before a plain Secure (one with no effect) of a card holding the Boss's
  agents, and the securer fails, paying, if no longer the most agents. Violent Rhetoric's crisis lets the initiative
  player declare Warlord or Tyrant, or skip, so it can't stop the game. Underworld Goons, Mercenary Outfit and Data
  Eater are the Reach court's cards.
- Spymaster (Acts II and III, `fate-spymaster.scala`; cards `sp/`): a spy is an agent in its owner's `SpyPost`, with
  `game.spies` naming its card; a spy goes home once its card leaves the Rival who held it (`Spymasters.watch`), so a
  card with a spy can still be discarded, and the spy is lost to it. Infiltrate is a Prelude action
  (`Spymasters.prelude`), Expose a seize option (`Reach.onSeize`). The Spies crisis comes after the round's other
  crises (`ResolveCrisesAction`); a Secret War crisis first exposes every spy, each to its card's holder. Comms
  Jamming is offered when its holder passes the initiative with the chapter going on; the crisis it brings is rolled
  at the end of that round, cluster and symbol. Finder takes the court deck's last Guild card without the Secure's
  agents. Info Dealer: when its holder calls a Summit, each spy on a Rival's card may become a Favor of that Rival
  (the Rival's agent from its supply), and the unused ones go back to spies when the Summit ends. Whisperers is the
  Reach court's card (3 keys; the kit's has 2). Cards with a spy have no suit only for the Spymaster's objectives.
  Comms Jamming keeps the jammed round's players from influencing or securing the Imperial Council (lane 0) and from
  playing event cards; a player holding only event cards then can't follow.
- Socialite (Acts II and III, not dealt with two players, `fate-socialite.scala`; cards `so/`): the Grand Ball's two
  cards are in `GrandBallCards`, tucked at the chapter's first round (`BallTuckAction`), and go back to the deck at
  cleanup; once in play it stays in play, the Summit caller consenting after the Socialite fails. Its swap and Dance
  Partners' token are Summit items (`KitNegotiationItem`, `Socialites.negotiationItems`), offered by the player whose
  consent they need. The extra Event card is the campaign's fourth, if no Fate took it. Dance Caller gives the
  initiative as a pass does, and the zero marker goes on the card that player leads. An Invitation lists the cards in
  the deck and in Rivals' hands; the discard pile is the deck's cards that came back since the Grand Ball's tuck, its
  bottom card the first of them. Nectar Dealer is a Prelude action after a Mobilization or Administration card. The
  Dance Partners pass their cards one after the other, each unseen. Spotlight tokens: the leader takes one when it plays
  (six at most); a Rival not the Current Partner scores 2 Power each at cleanup. Highborn and the Auditors are the Reach
  court's cards.
- Herald (Act III, `fate-herald.scala`; cards `he/`): its edicts have priority "95h", after the Radical's Call the
  Congress. The Herald picks the guild and, among tied players, who gets it. The Monarch influences every court card but
  the Decided Imperial Council; it and the Warrior's ships are offered only when there are enough agents or ships for every card or starport. A player holding a
  Herald's Guild must declare its ambition (or one of the same number) when leading, if able (lores that forbid an
  ambition count). The objective counts each ambition's winner at cleanup, before the guilds go back.
- Machine (Act III, `fate-machine.scala`; cards `ma/`, the four Machine action cards as `action/<suit>-8`): the
  Machine cards are `ActionCard(suit, 8, 2)`, in `MachineStack` until drawn. Not played: the Introspection 0 card (a
  suit of its own) and the stack's Event card. Expand the Machine Mind is a Build alternative; the different items are
  one resource of each kind, one Captive of each player and one Trophy of each color. A Rival with a Machine card in
  play gives the Machine one matching action before its own (`MainTurnAction`), free. Must Declare applies when
  declaring with the initiative and an ambition isn't forbidden; Must Surpass makes Copy, Pivot and Mirror unavailable
  while a card could surpass. Its objective counts the power of a marked ambition as its markers' first-place values
  (no bonus for an empty board); the objective card says 3 for each Expand, the ability card 2: 3 is played.

## Testing

`ARCS_FULL=1 ARCS_GAMES=16 sbt "runMain arcs.Host"` (the host setup of `RULES-REACH.md`) plays whole campaigns,
three acts, with the bots, on the updated cards (`ARCS_ORIGINAL=1` for the original ones); `game-error-*.txt` files are left for the games that stopped. Games stopped at about
4000 actions with "Cannot throw exception because null" reached the length cap; they aren't rule bugs.
