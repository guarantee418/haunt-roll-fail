# Oath: New Foundations — rules notes

Working notes for the HRF adaptation (package `oath`): **Oath with the New Foundations expansion**
(Cole Wehrle; Leder Games / Buried Giant Studios), the edition the owner asked for on 2026-12-04.
Not the 2021 first edition: New Foundations changes setup, the turn, the actions, the card pool and
the Chronicle, and its cards replace the first edition's ("Base Game Only" cards are left out).

## Sources

- **The rulebook**: Buried Giant's official online rules, https://rules.buriedgiant.com/?product=oathnf
  ("First Printing, Updated Nov 30, 2026", with errata). Read on 2026-12-04. Rule numbers below
  (`7.3.4`) are its numbers; it is the authority, this file only summarizes it. It also has the
  Clockwork Servant (solo bot) and Queen of Shadows (co-op) rules, left for later.
- **The cards**: Buried Giant's official card database (https://cards.buriedgiant.com, linked from
  rule 9), every card's text, suit, action tag, image, and sites' capacity and defense. Made into
  `cards.json` and `CARDS.md` by `tools/nf-cards.py`.
- **Art**: the card images in the card database (`cardcdn.buriedgiant.com/cards/oath/en-US/...webp`);
  the board, Foundation board and tiles, player boards and pieces in the community TTS mod
  "Oath: New Foundations" (Steam Workshop 3352571392, updated 2026-02-14), which the publisher's own
  New Foundations backer updates link.

Card text is always right (rule 15.1 ranks rules text the same way).

## Components (rule 1)

Map (three regions, eight site slots, world deck and relic deck slots, six favor banks, Round and
Visions Drawn tracks); 7 two-sided player boards (Exile / Citizen) and the Chancellor board; 8 pawns;
warbands, 14 in each of seven colors and 24 purple (Imperial), plus 24 bandit warbands; 10 attack and
6 defense dice and the end die; 36 favor and 20 secrets; two banners, the People's Favor
(Mob / Grand Council) and the Darkest Secret (Wandering Flame / Festival); the Oathkeeper title
(Oathkeeper / Usurper) and 4 Oathkeeper goals; the Grand Scepter; the first player marker and the
Usurper Limiter; **24 sites, 195 denizens, 5 Visions, 47 relics, 30 two-sided edifices, 36 legacies,
11 setup cards (6 two-sided Foundations), 5 Chronicle task cards**; the Festival marker, the era
scorepad, and the Atlas box (where sites are stored between games, Recent and Forgotten sides).

Six suits: Arcane, Beast, Discord, Hearth, Nomad, Order.

## The campaign (rule 2)

- Each player plays a **lineage** (a color) across games. Goals met at the end of a game earn
  **legacies**, which change later games' setup and rules.
- Games form an **era**; the winner of each game scores **lineage points** (3, plus legacies), and
  the era ends where the group decided (default 20 points).
- The **first game** has no Empire: everyone is an Exile. Its winner becomes the **Chancellor** of
  the next game, which may then have Citizens.

## Setup

**First game (3)**: map and banners (People's Favor on Mob with 1 favor, Darkest Secret on Wandering
Flame with 1 secret), Oath of Supremacy goal. Eight sites from the Atlas box, each with its starting
favor/secrets, relics facedown in its relic slots, bandits equal to its capacity, and (a Homeland)
its edifice on the ruined side. 10 denizens of each suit shuffled into 60: 2 facedown to each
region's discard pile, 3 to each player, then a stack of 10 with 2 Visions over a stack of 15 with
3 Visions over the rest, as the world deck. 3 favor per bank (4 with 5+ players, +1 for each edifice
of that suit on the map). Round marker on space 1, the Usurper Limiter on space 4, Visions Drawn on 0.
Each player: Exile side, 1 favor, 1 secret, 3 warbands on the board, Supply marker leftmost, 2
legacies drawn. In order from a random first player: place the pawn on any site, keep 1 legacy
facedown, keep 1 of the 3 denizens as an adviser and discard 2.

**Discarding goes one region on (7.1.4)**: a player in the Cradle discards to the Provinces pile,
in the Provinces to the Hinterland pile, in the Hinterland to the Cradle pile.

**Later games (4)**: the Empire's sites come back from the Atlas box (one Imperial warband each,
edifices intact); with no Chancellor, the no-Empire setup instead (ruined edifices, bandits, all
relic slots filled). Then the six **Foundations** in order, each on its normal or altered side
(legacies flip them): I Imperial Maps / Wide Horizons (the Chancellor fills the empty site slots,
or the slots stay empty and players **Explore** the Hinterland), II Powerful Tribes / Movers and
Shakers (favor in the banks, or 5 more per player), III Quiet Ambitions / Public Ambitions
(private or public legacies), IV Ties of Fellowship / Teeming World (starting advisers), V Mob's
Favor / Grand Council, VI Wandering Flame / Festival. Then the world deck (2 Visions in 10
denizens over 3 in 15, or everything shuffled if fewer than 25 denizens), pawns (Exiles at the
Hintermost Imperial site or any bandit site; Imperials at an Imperial site), starting advisers.

## Key concepts (5)

- **Map**: the Cradle (2 sites), the Provinces (3), the Hinterland (3). "Hinterward" order is
  top to bottom in the Cradle, then the Provinces, then the Hinterland.
- **Board**: Supply track (spent to the right), any number of favor, secrets and warbands.
- **Denizens** have a suit and a power; up to **3 advisers** (faceup or facedown) per player;
  a site holds denizens up to its **capacity**.
- **Ruling**: you rule a site with any of your warbands on it; one color per site; a site left
  with no warbands at once gets bandits equal to its capacity.
- **Relics and banners**: any number held; they can be stolen by raids.
- **Access** (5.6, 9.1): cards at your pawn's site, at sites you rule, and in your play area;
  costs are paid by placing favor or secrets on an empty card (battle plans excepted).
- **Oathkeeper** (5.7): one of four goals per game (first game: Supremacy). Supremacy: rule
  more sites than each other player; Protection: most relics; The People: hold the People's Favor;
  Devotion: hold the Darkest Secret. The title moves as soon as someone else meets the goal; a
  tie keeps it with the holder.
- **Visions** (5.8): four true Visions mirror the goals (Conquest, Sanctuary, Rebellion, Faith) and
  need at least three Visions drawn; the fifth, the **Conspiracy**, is a one-use power: when played,
  take a relic or banner from a player at your site, then remove it (9.9). Imperials may play it.

## A round (6)

Each player in turn (the Chancellor first, else the first player), Wake, Act, Rest.

- **Wake**: an Exile with the title flips it to Usurper (not while the Usurper Limiter is on the
  track), or wins if it was already the Usurper; an Exile with a revealed Vision whose goal they
  meet wins; Wake powers, including **Take Wealth** (a favor or secret from your site if no enemy
  pawn is there).
- **Act**: any actions, any order, repeats allowed.
- **Rest**: Rest powers; favor on denizens back to the matching banks, secrets on denizens and
  relics back to your board, facedown secrets faceup; Supply refreshes to the space showing the
  warbands in your warband bank, one more space left per Supply not spent.
- **End of round, no Empire** (6.4): the Usurper Limiter comes off after round 3. After round 8,
  War Exhaustion (Usurper, then Visionary); else the Oathkeeper wins; else a random player.
- **End of round, with the Empire** (6.5): at the end of rounds 5, 6, 7, if an Imperial is
  Oathkeeper, the end die gives the Chancellor the win on 6 / 5–6 / 3–6 (Stable Regime). After round
  8, War Exhaustion: Imperial Oathkeeper → Chancellor; an Exile Usurper; an Exile meeting a
  revealed Vision (ties: Conquest, Rebellion, Sanctuary, Faith); else the Chancellor. A Citizen who
  meets the **Successor** goal takes a win the Chancellor would get (Supremacy: more relics than
  each other Imperial; The People: hold the Darkest Secret; Protection: hold the People's Favor;
  Devotion: hold the Grand Scepter).

## Major actions (7)

- **Search** (Supply on the Visions Drawn track from the world deck, 2 from your region's discard
  pile): draw 3 one at a time, stopping at a Vision from the world deck (advance Visions Drawn);
  discard all but one (one region on); play it to your site (take 1 favor from its suit's bank;
  not to a full site, except a Homeland of its suit, which may discard one first), to your advisers
  (faceup or facedown), as an Exile's revealed Vision, or discard it. Tree icon: site only; person:
  advisers only.
- **Travel** (7.2): Cradle → other Cradle 1, → Provinces 2, → Hinterland 4; Provinces → anywhere 2;
  Hinterland → other Hinterland 3, → Provinces 2, → Cradle 4. Site powers: **Coast** (to a Coast or
  Island for 1, ignoring other modifiers), **Island** (also a Coast; +2 unless from a Coast or
  Island), **Mountain** (+1), **Pass** (from outside its region, no travel to or campaign against
  the region's other sites without its ruler's consent; bandits never consent), **River** (Wake:
  move to another River, not Travel).
- **Campaign** (2; 7.3): **conquest** your site's ruler (bandits too), targeting your site and any
  others they rule, or **raid** a pawn at your site, targeting it and any faceup relics and
  banners. Attack dice = warbands on your board (your force); defense dice = those on the targets
  (2 for a pawn). Battle plans, attacker then defender (bandits use free ones they rule; removing an
  attack die from an empty pool adds a defense die). **Attack die**: hollow sword ×3 (two = 1),
  sword ×2 (1), skull with two swords ×1 (2, but kills one of your warbands, or counts nothing if you
  have none); you may sacrifice warbands for +1 each. **Defense die**: blank ×2, shield ×2, two
  shields ×1, doubler ×1 (doubles all shields, doublers multiply); plus 1 per defending warband in
  the force. Attack must be higher. The loser kills half their force, rounded down (beaten bandits:
  all of them). Conquest won: move any of your force onto the targeted sites. Raid won: take the
  targeted relics and banners (banners adjust by their right ribbon), the defender discards facedown
  advisers and facedown relics, burns half their favor, and you put their pawn on any other site.
  Then "At End" / victorious / defeated battle plans.
- **Muster** (1): a favor on an empty denizen at your site; gain 1 warband + 1 per matching faceup
  adviser.
- **Trade** (1): a secret on an empty denizen for 1 favor + 1 per matching adviser (from its bank);
  or a favor on it and 1 favor burned for 1 secret per matching adviser.
- **Forge** (1; new): at a site you rule with a Forge icon and 3 empty denizens, put the cost shown
  on them one each; draw a relic facedown.
- **Recover** (1): roll 2 defense dice, adding 2 more for 1 Supply each as often as you like; shields
  (with doublers) at least the site's Recover difficulty take one relic there, facedown.
- **Challenge** (1; new): take a banner from the bank or from a player at your site, having more
  favor (People's Favor) or faceup secrets (Darkest Secret) than are on it; adjust it by its left
  ribbon, then put more than it had on it.

## Minor actions (8)

Play or discard a facedown adviser as if searched; use an Action power; peek at relics at your
site and reveal your facedown relics; move warbands from your site to your board (not the last) or,
ruling it, from your board to it; **Negotiate** with pawns at your site (give favor and relics,
show hidden information; not banners or secrets).

## Cards (9–11)

Powers: Wake, Action, When Played, Rest, Setup / When Explored, When Negotiating; Major Action
Modifiers (an action icon: used at the start of that action); Battle Plans (crowned: need rule,
once per Campaign even on a full card; red attacker, blue defender, gradient either); Persistent
Powers (black braid: affect everyone, their ruler may waive them, bandits always enforce).
Restrictions: tree (site only), person (advisers only), chain (locked). Costs paid outside your
turn go straight to the bank (favor) or facedown on your board (secrets). Edifices: intact side
locked, never advisers. The Grand Scepter can't be discarded or buried. Banner powers: Mob (discard
a denizen at a site before playing to it), Grand Council (play to any Imperial site), Wandering
Flame (move to a site with a secret; place a secret on your site), Festival (in your Rest, put the
marker at your site: enemies can't use or pay onto its cards).

## Legacies (12) and the Empire (13)

A kept legacy is dormant until its goal is met at the Chronicle (hold the Grand Scepter, most sites,
the Darkest Secret, the People's Favor, most cards of a suit, the most valuable relic); three active
at most; Exiles lose ones they no longer meet; some flip Foundations. Becoming a Citizen (offered by
the Grand Scepter's holder in a Negotiate): Citizen side, purple warbands, the revealed Vision
discarded, a Usurper title back to Oathkeeper, the Act Phase ends, Supply to leftmost. Exiled (self:
1 favor per Imperial warband on the board, at least 3, to the Chancellor; or the Grand Scepter's
battle plan): Exile side, own warbands back. Imperial Laws: Imperials rule Imperial sites on their
own turns, the Chancellor on Exiles' turns (and defends them); purple warbands; Citizens refresh
Supply to the Chancellor's; moving Imperial warbands needs the Chancellor's consent; shared battle
plans with consent; Imperials may raid each other.

## Chronicle Phase (14)

Five task cards in order. **The Sun**: resolve legacies; crown the winner Chancellor (an Exile
winning breaks the Empire); give the Throne, World and Beacon tasks out. **The Throne**: offer
Citizenship, shape the Empire (discard denizens not ruled), build edifices, stock the Reliquary (5
at most), scatter relics, score lineage points, swear the next Oath. **The World**: Visions aside,
gather discards and advisers, 9 picked out into three stacks, one protected (a starting adviser,
the rest to the world deck), six to the Dispossessed. **The Beacon**: six newcomers by suit (3, 2,
1), one kept as a starting adviser, a Foundation may flip back. **The Stars**: name a
constellation, archive the sites not ruled by the winner in the Atlas box, clean up, store the
Empire, players, world deck.

## Open questions for this site

- **The campaign across games.** The Atlas box, world deck, legacies, starting advisers, lineage
  points and eras carry from one game to the next. How a finished game on this site starts the
  next one (a "Continue Chronicle" from a finished game's state?), and who plays which lineage,
  is a design question for the owner before the Chronicle Phase is built.
- **The first game's Atlas box.** The first-game setup takes "the Recent Sites side of the Atlas
  box", set up by the Welcome to New Foundations booklet, which these sources don't have. The TTS
  mod's "create the world" setup (its Atlas Box script) shuffles all 24 sites into the Atlas box,
  gives each of the six Homelands a random edifice of its suit, makes the Dispossessed from two
  denizens of each suit, and deals the first eight sites to the map: so the first game is **eight
  random sites**. Going by that until the booklet says otherwise. The sites' relic slots, Homeland
  suits and Enduring come from the same mod (`cards.json`, `meta`), as the card database lacks them.
- **Setup and Foundation cards' exact text** are in `cards.json` (kind `Setup`) and should be
  checked against rule 4.5 when built.
- The Clockwork Servant (solo) and Queen of Shadows (co-op): later.

## As played here (2026-12-05)

The first game (rule 3) is played with the core rules and the cards' powers.

**Played**: the setup of rule 3 from data (`setup.scala`: `Atlas`, `FirstGame`, `World`; the Dispossessed are two denizens of
each suit from those not picked), and each edifice's Setup power at the end of setup; Wake (Usurper flip and win, Visionary win,
Take Wealth, the River power, Wake powers), Act, Rest (Rest powers, then the Supply refresh); Search (world deck or your region's
discard pile, stopping at a Vision, Visions Drawn, the powers that change where and how much), playing to your site (Homeland
and Mob discards, the site-only restriction), to your advisers faceup or facedown (the adviser-only and locked restrictions,
the adviser limit), revealing a Vision, the Conspiracy; Travel with the region costs, Coast, Island, Mountain and the Pass, and
the powers that change its cost or destination; Campaign (conquest and raid, the real dice, skulls, sacrifices, doublers, the
defending force, the Oathkeeper title's defense dice, **battle plans** of both sides, killing half, conquest placement and
bandits, raid spoils, the pawn moved); Muster, Trade (both ways), Forge, Recover (rolling more), Challenge; the minor actions;
**card powers**: every Action, Wake, Rest and When Played power, the lasting powers the first game can reach, the relics and
the edifices (`powers.scala`, battle plans in `battle.scala`), with their costs read off the card art (`card-costs.tsv`);
**Negotiate** (with a player at your site, giving and asking for favor and revealed relics, the other player consenting or
refusing; a refused request isn't asked again that turn); the Oathkeeper of Supremacy after every action; the Usurper Limiter;
War Exhaustion after round 8.

**Not played**: powers that only matter with the Empire, Citizens, legacies or a later game of the Chronicle (Bewitch,
Long-Lost Heir, Royal Ambitions, Ancient Pact, Naysayers, False Prophet, Council Seat, Grand Mask, Bandit Forest, Hall of
Bandits, Hiding Place, Amber Doors, Ruined Baths, and the like); and a few first-game ones still to do: Acting Troupe, Master of
Disguise, Jinx, Silver Charm, New Growth, Bracken, Cracked Horn, Ring of Devotion, Spiteful Mirror, Sneak Attack, Land Warden,
Deed Writer, Festival District, Wild Pastures, Desecrated Ground. The Empire, Citizens, Foundations and the Chronicle Phase.

**Readings** (where the rules leave room or the data is missing):

- **Search cost** by Visions Drawn: 2, 2, 3, 3, 4, 4 for 0 to 5 drawn (the track's numbers aren't in these sources).
- **Supply refresh**: 6 with 9 or more warbands in your warband bank, 5 with 4 to 8, 4 with 3 or fewer, plus 1 for each Supply
  left unspent, 7 at most (read off the player board picture in the TTS mod).
- **Edifices** at Homelands sit at the site like a denizen (they fill a space and have a suit) and are never discarded.
- **Visions**: "the most sites" and "the most relics" mean more than each other player; the Oathkeeper keeps the title on a
  tie (5.7), and when several tie without the holder, the first of them in seat order takes it (the holder's choice).
- **Losses**: a defeated conquest defender loses its warbands from the targeted sites with the most first. The Wandering
  Flame's challenge places its secrets on the sites with the fewest favor and secrets, the first in slot order on a tie.
- **Burned favor and secrets** leave the game's counts (the shared bank isn't limited).
- **Sunken Isles** (capacity 0) can't be played to or conquested.
- **Consent** is always asked of the other player (the Pass, Negotiate); the bots never consent.
- **Costs** paid out of your turn go to the favor banks of the card's suit, or are secrets turned facedown.
- **The end die** (rounds 5 to 7 in the first game's tracks) is rolled as a six-sided die.
- **Herald** takes its favor from the fullest bank.
- Powers a player may repeat ("any number of times") are offered again after each use, with Done to stop.

## Status

| Part | State |
|---|---|
| Rules | read (official online rules, 2026-12-04); summarized here |
| Cards | done as data: `cards.json` (462 core cards and the 60-card Denizen Deck add-on, with text), `CARDS.md` |
| Art | the card art, cut from the TTS sheets (`tools/oath-art.py`, `webp2/oath/images/card/`); legacies and banners as text |
| Code | the first game playable with the card powers, battle plans and negotiation (2026-12-05), Easy bot; see above |
