# Arcs: Beyond the Reach, as played here

Beyond the Reach is Leder Games' set of kits for the Arcs base game. The cards here are cut from the kit's art by
`tools/lvfl-art.py`. The setup screen has three parts:

- "Beyond the Reach":
  - Second Court Deck (`ReachCourtDeck`)
  - Reach Leaders (`ReachLeaders`, which adds leaders 17 to 26 to the Leaders and Lore draft)
  - Lost Vaults Setup (`LostVaultsSetup`, not with Leaders and Lore)
- "Reach Politics": None, Random, or one of the six cards
  - Each card scraps random cards from the Court deck played and shuffles in a set from "the other Court deck", as printed, so it goes
    with either deck: the second deck's set with the base Court, the base game's with Second Court Deck (`Politics.otherDeck`). The
    heading's ? and each card's ? say so, and an LFG post adds a "Court:" line (`LfgSetup.arcsCourtLine`; 2026-12-08).
- "Reach Feature": None, Random, or one of the four cards

None of it is offered with the campaign.

## Where the code is

| File | What it holds |
|---|---|
| `game-reach-court.scala` | The second Court deck: 25 Guild cards (lv01 to lv25) and 6 Vox cards (lv26 to lv31). Its hooks are in `object Reach`. |
| `game-leaders.scala` | Leaders 17 to 26. |
| `game-reach-vaults.scala` | The 11 artifacts and the Last Testament, the Lost Vaults setup, Search the Archives, the Fated Leaders' setups and the Unearth action. |
| `game-reach-politics.scala` | The Reach Politics and the Reach Features. |

The shared code calls them from:
- the `...Alt` menus in `game.scala`
- the Prelude, ambition, seize, follow and scoring code in `game-common.scala`

## Fifth player

- Pink is the fifth color; since 2026-12-07 (the owner's ask) it may play in a game of any size, like the other four.
- The five-player setup cards are available.
- The five-player ambition markers have a third place, and ties go down a place.
- Each player has a Mandate card. It has 1 pip and strength 0. Leading with it picks its suit and lets you declare any
  ambition. Any card may surpass it.
- On Mix Up 2, player 5 has no port.

## Two players

The base game takes two players (2026-12-06), as hrf.im plays it. The campaign stays 3 or 4.

- The four 2-player setup cards: Frontiers, Mix Up 1, Homelands (the default) and Mix Up 2 (`Board2*` in `game-base.scala`).
  Each player's C is a gate and a planet, with two ships in each.
- Homelands and Mix Up 2 match hrf.im. Frontiers and Mix Up 1 aren't on hrf.im, so they are read off the card art. The
  clusters run clockwise from the lower left (5, 6, 1, 2, 3, 4), and a cluster's planets run clockwise Arrow, Crescent, Hex,
  as the other two cards show.
- On Frontiers and Mix Up 1 neither cluster 3 nor 4 is out of play, so the ambition track is cluster 3's panel scaled into the
  out-of-play cluster 6, 2 or 5 (`ambitionPanel` in `ui.scala`); only five players and the campaign use the side pane.
- Three more cards are read off their art the same way, as hrf.im doesn't have them either (2026-12-06): 3 Players - Homelands
  (`Board3Homelands`, clusters 1 to 4) and 4 Players - Frontiers and Mix Up 3 (`Board4Frontiers`, cluster 5 out of play;
  `Board4MixUp3`, cluster 6 out). None leaves cluster 3 or 4 out, so their ambitions are drawn scaled in cluster 6 or 5 too.
- At setup, the resources of the out-of-play planets go on the ambitions (`AmbitionResources`, `TwoPlayers` in `game.scala`):
  - material and fuel on Tycoon
  - weapons on Warlord
  - relics on Keeper
  - psionics on Empath
- When an ambition is scored, the resources on it compete as a rival would. If they lead, nobody takes first place. Tied
  with them, the player takes second. They stay there all game.
- At each chapter, after the deal, the player without initiative may put their hand at the bottom of the deck, draw 6 and
  shuffle the deck (`MulliganAskAction`, hrf.im's "Two-Player Mulligans").
- The deck leaves out the 1s and 7s, as with three players, and the power goal is 33.

## Readings

These are the cases where the cards leave room for interpretation.

### Artifacts

- Artifacts cost 3 keys; the Last Testament costs 1.
- Emperor's Writ: the lowest-power ambition marker is the lowest of all the markers in the game. City bonuses are left out for
  the ambitions it scores.
- Herald's Trumpet: it declares one more ambition, then scores and cleans up every declared ambition. In chapter 4 or 5 the game
  ends if one player alone has the most power.
- A scoring by Voice of Triumph or Herald's Trumpet cleans up only the ambitions it scores. Tyrant returns the captives and
  Warlord returns the trophies.

### Leaders

- Scavenger's Scrappy fires after every attack.
- Brainbox's Efficient makes each card 2 pips.
- Imperator's Expansionist counts starports, not cities, for the board's resource slots and the city power bonus. Building
  placement is otherwise as usual.
- Lightbringer's Faithful cards are led and pivoted only on the Doctrine's side, unless the player holds the Last Testament.
  Leading on the other side with it flips the Doctrine. Faithful cards declare only the ambitions whose Doctrine marker shows the
  card's side.

### Court cards

- Labor Boss's pivot means seizing the initiative and spending 0 pips.
- Parade-Masters is always used when its holder wins an ambition that has a second place to score.

### Politics and Features

- Corrupt Politics' secure works once per turn.
- The Void is one hub system. Its controller is the player who rules the first covered planet.
- Lost Vaults:
  - A Vault is a Free city, which players can tax when they rule its system.
  - A Vault can be the defender: a player with ships in its system can battle it, like a Free city in the campaign (raiding it takes one resource of the system). Destroying it provokes Outrage, as destroying any city does, and it goes back to the Free supply, not to the attacker's trophies.
  - When a player who controls a Vault's system is battled there, the Vault is one of the defender's pieces: the defender can assign building hits to it.

- Tax Riots, Starport Strikes and Sweeping Protests revealed in the opening market (Second Court Deck) act before anyone has set up, so
  they do nothing then. Until 2026-12-08 their reveal ended with a resource adjustment that marked every player as set up
  (`FactionState.adjust`), so no player placed their starting pieces (Gate against Keeper: Lost Vaults then put a Vault in every system).
  New games have the hidden `SetupAfterVoxReveal` (`Meta.mandatoryFor`), which skips that adjustment before setup; a running game is
  repaired by putting `SetupAfterVoxRevealAction(<the step after the reveal>)` in its log, which gives back the setup of each player with
  no pieces on the map.

### Art

- The map shows the Psionic Storm, The Void's covered systems and The Current. A Lost Vault is drawn as its own figure (`vault-city`, a darker one once unearthed) in place of the Free city it is, as it showed a Free city with a Vault token beside it until 2026-12-08 (`arcs/tools/vault-figure.py`).

- Lightbringer's Faithful cards use the kit's FL1 to FL6 art.
- The campaign keeps its own Faithful cards.

## Testing

Run bot games headless:

```
sbt "runMain arcs.BaseGameHost"
```

Set these environment variables:

| Variable | Use |
|---|---|
| `ARCS_PLAYERS` | the number of players |
| `ARCS_COLORS` | the colors by their letters instead, e.g. `RWBP` (also for `arcs.Host`) |
| `ARCS_GAMES` | the number of games |
| `ARCS_OPTIONS` | the options by their saved names, e.g. `LostVaultsSetup,RandomReachPolitics,RandomReachFeature,ReachCourtDeck` |
| `ARCS_ECHO=1` | prints the log |

Every action is written and parsed back as the games run.
