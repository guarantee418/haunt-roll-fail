# Cyclades: Legendary Edition — the rules as played here

Cyclades: Legendary Edition (Bruno Cathala and Ludovic Maublanc, The Crowdfunding Agency / Matagot, 2023), for **3 to 5 players,
each on their own**, or **teams of two** (4 or 6 colours; 2 players play a 4-colour team game). The rulebook is the English one (15 pages); it isn't in the repository. This file lists the rules as the site
plays them, and every choice made where the rulebook leaves room (marked **Reading**). The base game is a separate module
(`cyclades/`), with its own rules.

## Setup

- The board: the archipelago tiles as the Tabletopia room lays them out for 3 players (6 tiles), 4 (8) and 5 (10)
  (`boards.scala`). Land areas that touch make an island. The board prints no names, so islands are named after the Cyclades and
  their areas by where they lie (Tinos Northwest ...); sea areas are numbered.
- Each player has 5 GP, kept behind a screen: a player panel shows only your own and your teammates', everyone's once the game is
  over (spectators see none); offerings, payments and income are in the log, as they are public at the table (2026-12-17).
- Each player starts with 5 GP. The Creature deck (18), the Hero deck (9), the god tiles (5) and the Metropolis bonuses (3 of each of 5)
  are shuffled, and the turn order is drawn.
- **Placement, round 1:** in turn order, each player claims two empty land areas on two different islands, drawing a Priestess for
  a Priestess icon, and places a Fleet in an empty sea area next to each.
- **Placement, round 2:** in reverse order, each claims a third land area (any island) with a Fleet next to it, then places 3
  Troops over its three land areas. Areas without Troops keep a Control token.

## A cycle

1. **Initialization.** The empty Hero track slots (2) are filled. From cycle 2: the first god tile goes to the back of the row (face
   down); the Creature on the 2 GP slot is discarded and the others slide down; the empty slots are filled from the deck (the
   discard pile is shuffled in when it runs out). 3 players see 2 gods face up, 4 players 3, 5 players 4; Apollo is always there.
2. **Income.** 1 GP for each prosperity icon and Prosperity token in the land and sea areas a player controls (Cerberus takes a
   land's income for its owner; the Hydra doubles an area's).
3. **Offerings.** In turn order, each player offers to a god more than its current offering, on the offering track: 1, 2, 3, 5, 7,
   10, 15 or 25 GP (`OfferingTrack`, every game since 2026-12-14; older games take any amount from 1 up); a player outbid at once offers to
   another god (not the one it lost). Apollo is free. Each Priestess takes 1 GP off the payment.
   **Reading:** any number of players may choose Apollo, and each gets his full effect. **Reading:** an offering can't be more than
   the player could pay (GP plus Priestesses), so there is no fine for overbidding.
4. **Maintenance.** Each Creature miniature on the board costs its owner a Priestess, or it leaves the board (its card to the
   discard pile). A kept miniature may move to a neighbouring area it may stand on (the Minotaur only to its owner's land).
5. **Actions,** in the gods' order, Apollo last:
   - **The free building** of the god (Zeus a Temple, Athena a University, Poseidon a Port, Ares a Fortress, Hera one of the
     four types the player has none of) on a free site of the player's land. With no free site the player may replace one of its
     own basic buildings with it, or forgo it.
   - **The free unit:** Zeus a Priestess, Athena a Philosopher, Poseidon a Fleet, Ares a Troop, Hera a mercenary.
   - **Paid units:** Zeus a Priestess (4 GP), Athena a Philosopher (4 GP), Poseidon Fleets (1, 2, 3 GP), Ares Troops (2, 3, 4 GP),
     Hera mercenaries (1, 3, 5 GP), and Hera one Hero (4 GP) from the Hero track, placed on the player's land.
   - **Zeus** may look at the top Creature of the deck once and play it for 1 GP, or put it back.
   - **Poseidon:** Sea Moves, 1 GP each: some or all Fleets of a sea area to the next one (attacking an enemy Fleet there).
   - **Ares:** Land Moves, 1 GP each: Troops, mercenaries and Heroes from one land area to a neighbouring land area of its island,
     or to another island along a chain of the player's Fleets. **Reading:** strictly along Fleet chains.
   - **Creatures** (all gods but Apollo): from the track at 2, 3, 4 or 5 GP, each Temple (or Metropolis) taking 1 GP off once a
     cycle.
   - **Heroic Moves** (all gods but Ares and Apollo): a Hero moves as a Land Move, alone or with units, for 1 GP, then 2, 3 ...
     for that Hero this turn. Jason may use anyone's Fleets.
   - **Sacrifices** (all gods but Apollo): a Hero recruited before this turn may be sacrificed for its power.
   - **Apollo:** 2 GP, and a Prosperity token on a land area and one on a sea area the player controls.
6. **End.** A player with 3 Metropolises at the end of a cycle wins; with several, the most Metropolises, then the most GP. A
   player that loses its last land area also ends the game at the end of the cycle.

## Battles

- Each side rolls a die (0, 1, 1, 2, 2, 3) and adds its strength: units (Troops, mercenaries 1, Heroes 1, Ajax 2, the Minotaur 2),
  and the defender's Fortresses on land, or each side's Ports touching the sea area. A Metropolis counts as every basic building.
- The lower total loses a unit of its choice; a tie loses one on each side (Penthesilea's side wins ties). Then the defender may
  retreat, then the attacker; otherwise another round.
- A player's last land area can only be attacked by a player it would bring to 3 Metropolises.
- **Reading:** if both sides lose their last units on land, the defender keeps the area with a Control token.
- Hero military powers: Hector destroys one invading Troop before the battle (**Reading:** a basic Troop first); Pandora's
  enemy mercenaries come over to her side; Helen's die always shows 2; Croesus re-rolls for 1 GP, as often as the player likes;
  Odysseus ignores the Fortresses; Perseus lets a Troop that would be destroyed retreat instead (**Reading:** a retreat to an
  empty land area claims it, without drawing a Priestess).

## Metropolises

A Metropolis is built on a free site of the player's land (or in place of one of its basic buildings when none is free) from:
4 Philosophers; one basic building of each type (those four are removed); or a Hero's sacrifice (Ajax: 7 land areas; Odysseus: 3
of one type, destroyed; Croesus: 15 GP; Jason: all 8 Fleets on the board; Helen: 2 and 2 of two types, destroyed). Each
Metropolis token gives its bonus (two Troops, 3 GP, a Prosperity token, two Fleets, a Priestess), and gives it again to a player
that loses the land it stands on. **Reading:** Penthesilea is offered when a Metropolis is placed: it goes on her card (she is
sacrificed) and can't be attacked. Hector's sacrifice turns 2 Priestesses into a Philosopher as often as the player likes.
Pandora's sacrifice uses the power of a Hero on the Hero track.

## Creatures

Harpy, Griffin, Giant, Dryad, Cyclops, Charon, the Graeae, Pegasus, Satyr, Sphinx, Sylph and Chimera act once; Cerberus, the Hydra,
the Kraken, Polyphemus, Medusa and the Minotaur stay on the board as miniatures (see Maintenance). The texts are in
`game.scala`. **Reading:** the Minotaur is placed and moves only on its owner's land. **Reading:** a Hero Charon brings in doesn't
count as freshly recruited.

## Team play and 2 players

The **Team play** option, for 4 or 6 colours (6 colours always play in teams). **2 players** play a 4-colour team game, each
playing both colours of one team; online, each colour has its own link, so one person opens both.

- **Teams:** the colours sit apart, as the rulebook seats them: with 4, the 1st and 3rd colours against the 2nd and 4th; with
  6, 1st and 4th, 2nd and 5th, 3rd and 6th (the setup screen shows the teams).
- **6 colours:** the 10-tile board; all five god tiles are face up every cycle. The sixth colour, Purple, uses Blue's pieces
  recoloured (the Tabletopia room has five colours).
- **Gold:** teammates share one purse of 10 GP to start; income and payments go to and from it.
- **Offerings:** teammates can't bid for the same god, and a player's bid can't use the GP its teammate has already
  committed. **Reading:** a teammate's Priestesses still only take 1 GP each off its own payment.
- **Moves:** a player never attacks its teammate. Fleets may move through the teammate's sea areas and Troops through the
  teammate's land areas (not one with Medusa), paying 1 GP for each area passed through on top of the move; a chain of
  Fleets for a Land Move may use the teammate's Fleets. **Reading:** a move can't end in a teammate's area.
- **Creatures:** the Griffin, Dryad, Satyr and Giant only target opponents.
- **Metropolises:** a team with one basic building of each type between its two players builds a Metropolis (the player
  whose action completed the set places it on its land); the four buildings removed are the player's own first, then the
  teammate's.
- **End:** a team wins with 3 Metropolises between its players at the end of a cycle (4 with the **4 Metropolises** option);
  ties go to the most GP.
