# Arcs: Beyond the Reach, as played here

Beyond the Reach is Leder Games' set of kits for the Arcs base game. The cards here are cut from the kit's art by
`tools/lvfl-art.py`. The setup screen has three parts:

- "Beyond the Reach":
  - Second Court Deck (`ReachCourtDeck`)
  - Reach Leaders (`ReachLeaders`, which adds leaders 17 to 26 to the Leaders and Lore draft)
  - Lost Vaults Setup (`LostVaultsSetup`, not with Leaders and Lore)
- "Reach Politics": None, Random, or one of the six cards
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

- Pink is the fifth player, and plays only in five-player games.
- The five-player setup cards are available.
- The five-player ambition markers have a third place, and ties go down a place.
- Each player has a Mandate card. It has 1 pip and strength 0. Leading with it picks its suit and lets you declare any
  ambition. Any card may surpass it.
- On Mix Up 2, player 5 has no port.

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

### Art

- The map shows the Psionic Storm, The Void's covered systems, a marker on each Lost Vault and The Current.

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
| `ARCS_GAMES` | the number of games |
| `ARCS_OPTIONS` | the options by their saved names, e.g. `LostVaultsSetup,RandomReachPolitics,RandomReachFeature,ReachCourtDeck` |
| `ARCS_ECHO=1` | prints the log |

Every action is written and parsed back as the games run.
