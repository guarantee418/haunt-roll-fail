package root
//
//
//
//
import hrf.colmat._
import hrf.logger._
//
//
//
//

import hrf.elem._
import root.elem._

case class StartAction(version : String) extends StartGameAction with GameVersion with JumpTo {
    def desc(l : $[Action]) = "Once upon a time...".hl
}

// The options in any order: a game is made with them in the order of `Meta.options` (`OptionsState` in the browser), which
// changed when the setup cleanup of 2026-10-31 moved options around, and the recorded games have the old order
case class OptionsAction(players : $[Player], setup : $[Faction], options : $[Meta.O]) extends ForcedAction {
    override def equals(o : Any) = o match {
        case OptionsAction(p, s, l) => p == players && s == setup && l.toSet == options.toSet
        case _ => false
    }

    override def hashCode = (players, setup, options.toSet).##
}
case object SetupMapAction extends ForcedAction
case object DraftFactionsAction extends ForcedAction with Soft with OutOfTurn
case class FloodedAction(random : Clearing, then : ForcedAction) extends RandomAction[Clearing]
case class MarshFloodedAction(random : Clearing, then : ForcedAction) extends RandomAction[Clearing]
case class MarshUnsuitedAction(random : Clearing, then : ForcedAction) extends RandomAction[Clearing]
case class MarshLandmarksAction(shuffled : $[Clearing]) extends ShuffledAction[Clearing]
case class BlizzardAction(a : Clearing, b : Clearing, then : ForcedAction) extends RandomAction[(Clearing, Clearing)] { def random = (a, b) }
case class SaveMappingAction(shuffled : $[Clearing]) extends ShuffledAction[Clearing]
case class ThreeFourFiveMappingAction(shuffled : $[Clearing]) extends ShuffledAction[Clearing]
case class ThreeFourFiveSuitMappingAction(shuffled : $[BaseSuit], clearings : $[Clearing]) extends ShuffledAction[BaseSuit]

case object ReportMappingAction extends ForcedAction
case object MappingDoneAction extends ForcedAction
case object DraftCardsAction extends ForcedAction
case object DraftCardsDoneAction extends ForcedAction

case class DraftLimitAction(f : Faction, n : Int, then : ForcedAction) extends ForcedAction
case class DraftLimitDiscardAction(f : Faction, l : $[DeckCard], then : ForcedAction) extends ForcedAction with Retry
case class ShuffleDeckAction(shuffled : $[DeckCard], then : ForcedAction) extends ShuffledAction[DeckCard]
// Frankendeck: the pool of persistent effects shuffled, the recipe takes its cards, the rest leave the game (`Deck.frankenPick`)
case class FrankenDeckAction(shuffled : $[DeckCard], then : ForcedAction) extends ShuffledAction[DeckCard]

case object SetupLandmarksAction extends ForcedAction
case class SuitedLandmarkAtTowerAction(random : Landmark) extends RandomAction[Landmark]
case object SetupNextLandmarkAction extends ForcedAction
case class SetupLandmarkAction(self : Player, l : Landmark, more : Boolean) extends BaseAction(self, "sets up")(l) with Soft
case class SetupLandmarkClearingAction(self : Player, l : Landmark, c : Clearing) extends BaseAction("Place", l, "in")(c)

case object SetupHirelingsAction extends ForcedAction
case class ShuffleHirelingsAction(shuffled : $[Hireling]) extends ShuffledAction[Hireling]
case object SetupNextHirelingAction extends ForcedAction
case class SetupHirelingAction(self : Player, h : Hireling) extends BaseAction(self, "sets up")(h)

case object SetupFactionsAction extends ForcedAction
case class SetupNextFactionAction(indices : $[Int], remaining : $[Faction]) extends ForcedAction
case class SetupFactionIndexAction(f : Faction, n : Int) extends ForcedAction
case class SetupRandomFactionIndexAction(random : Faction, n : Int) extends RandomAction[Faction]
case class SetupFactionRandomIndexAction(f : Faction, random : Int) extends RandomAction[Int]

case class AddRuinItemsAction(then : ForcedAction) extends ForcedAction
case class ShuffleRuinItemsAction(shuffled : $[Item], then : ForcedAction) extends ShuffledAction[Item]

case class SelectFactionAction(self : Player, n : Int, f : PlayChoice) extends ForcedAction
// case class SelectPreferredFactionAction(self : Player, n : Int, f : PlayChoice) extends ForcedAction

case class CreatePlayerAction(f : Faction) extends ForcedAction
case class FactionInitAction(f : Faction) extends ForcedAction
case class FactionSetupAction(f : Faction) extends ForcedAction
case class StartingCornerAction(f : Faction) extends ForcedAction
case class ChooseCornerAction(self : Faction, r : Clearing) extends BaseAction(self, "starts in")(r)
case class StartingRegionAction(f : Faction) extends ForcedAction
case class StartingClearingAction(f : Faction, r : Clearing) extends ForcedAction
case class StartingForestAction(self : Faction, r : Forest) extends BaseAction(self, "starts in")(implicit g => board.forestName(r))


case class PlacePieceAction(self : Faction, r : Region, p : Piece, then : ForcedAction) extends BaseAction(self, "places", p.of(self), p.img(self), "in")(r)
case class PlacePiecesAction(self : Faction, r : Region, l : $[Piece], then : ForcedAction) extends BaseAction(self, "places", l./(_.img(self)), "in")(r)
case class PlacePieceClearingsAction(self : Faction, l : $[Clearing], p : Piece, then : ForcedAction) extends BaseAction(self, "places", l.num.times(p.img(self)), "in")(l.comma)


case class AfterSetupAction(f : Faction, then : ForcedAction) extends ForcedAction
case object SetupDoneAction extends ForcedAction
case object InitDoneAction extends ForcedAction


trait PlayChoice extends Record with Elementary {
    def faction : Faction
    def desc(implicit game : Game) : Elem
}

case class FactionChoice(faction : Faction) extends PlayChoice {
    def elem = faction.elem
    def desc(implicit game : Game) = game.desc(
        Image(faction.style + "-title")(styles.chartitle),
        Break,
        Image(faction.style + "-char")(styles.quest)(charstyles.get(faction)).div(styles.charblock) ~ faction.advertising,
        Break,
        faction.motto
    ) ~ game.draftCaptains.get(faction)./(l => Break ~ Break ~ "Captain cards".styled(faction) ~ Break ~ l./(k =>
        (Image("kd-captain-" + k.name.toLowerCase)(styles.captainpick) ~ Break ~ k.elem ~ Break ~ k.items./(_.img).merge).div(styles.captainblock)
    ).merge.div(styles.captainrow))
}

case class FactionCharacterChoice(faction : Hero, c : Character) extends PlayChoice {
    def elem = faction.elem ~ " " ~ c.name
    def desc(implicit game : Game) = game.desc(
        Image(c.title)(styles.chartitle),
        Break,
        Image(c.img)(styles.quest)((c == Ranger).?(styles.ranger))((c == Adventurer).?(styles.adventurer)).div(styles.charblock) ~
            c.starting(options)./(_.img).merge,
        Break,
        c.special./(_.of(faction))
    )
}

object PlayChoice {
    implicit def convertPlayChoice(f : PlayChoice)(implicit game : Game) = f.desc
}

case class PlayChoiceDescAction(obj : PlayChoice, remaining : $[Faction]) extends BaseInfo(Break ~ "Factions")(implicit g => obj.desc) with ViewObject[PlayChoice] with Selectable {
    val self = Neutral
    def selected = remaining.has(obj.faction).not
}


object AdvancedSetup {
    // the militant factions of Advanced Setup, as the draw counts them (DraftFactionsAction); the Homeland Lilypad Diaspora too (2026-11-04)
    def militant(f : Faction) : Boolean = f match {
        case _ : Feline | _ : Aviary | _ : Underground | _ : Horde | _ : Expedition | _ : InvasiveEEE => true
        case _ => false
    }

    // the Doomed Expansion's factions and Re-Imaginings, offered in the Advanced Setup pool (2026-11-17), and the Outsiders Expansion's
    val doomed = $[Faction](WW, DU, WG, EE, DM, DV, NW, BP, WM, OF, TW, OMT, NX, UDC, AA)

    // a drawn set of factions holding two that can't play together (the standard setup's rules), or one that needs more players
    def clash(t : $[Faction], players : Int) : Boolean =
        (t.has(WG) && players < 5) ||
        (t.has(DV) && (players < 4 || t.of[Hero].num > 1)) ||
        (t.of[Knaves].any && t.of[Hero].any) ||
        (t.has(EE) && t.but(EE).of[Aviary].any) ||
        (t.has(DM) && t.of[Feline].any) ||
        (t.has(NW) && t.but(NW).of[Knaves].any)
}

object SetupExpansion extends MandatoryExpansion {
    def homelandPlaced(l : Landmark)(implicit game : Game) = l @@ {
        case MouseholdLandmark => game.mousehold.any
        case FoxburrowLandmark => game.foxburrow.any
        case RabbittownLandmark => game.rabbittown.any
        case _ => false
    }

    // Homeland landmarks add their suit to the clearing (a clearing without a suit gets just that one)
    def placeHomelandLandmark(l : Landmark, c : Clearing)(implicit game : Game) {
        val s = l @@ {
            case MouseholdLandmark => game.mousehold :+= c; Mouse
            case FoxburrowLandmark => game.foxburrow :+= c; Fox
            case RabbittownLandmark => game.rabbittown :+= c; Rabbit
        }

        game.original += c -> (game.original.get(c).|($) :+ s).distinct
        game.mapping += c -> (game.mapping.get(c).|($) :+ s).distinct
    }

    def perform(action : Action, soft : Void)(implicit game : Game) = action @@ {
        // INIT
        case StartAction(version) =>
            log("HRF".hl, "version", gaming.version.hlb)
            log(Header(1, "Log", $(ExternalStyle("screen-reader"))) ~ "Root: A Game of Woodland Might and Right".hlb)

            if (version != gaming.version)
                log("Saved game version", version.hlb)

            Milestone(OptionsAction(game.players, game.candidates, game.recorded))

        case OptionsAction(players, candidates, options) =>
            if (players.of[Faction].any)
                log("Factions", players.of[Faction]./(_.elem).comma)

            // only the options picked on the setup screen; the hidden ones (rules fixes, the rules version) aren't listed
            options.diff(Meta.unlisted).foreach { o =>
                log(o.group, o.valueOn)
            }

            if (options.has(SeatingGiven))
                Force(SeatingOrderAction(players))
            else
                Shuffle(players, SeatingOrderAction)

        case SeatingOrderAction(t) =>
            game.seating = t

            log("Seating", game.seating./(_.elem).comma)

            Milestone(SetupMapAction)

        case SetupMapAction if options.has(FrankenDeck) && game.frankenDealt.not =>
            Shuffle[DeckCard](Deck.frankenPool(options.has(DuskDeckFixes)), FrankenDeckAction(_, SetupMapAction))

        case FrankenDeckAction(l, then) =>
            game.frankenDealt = true

            val picked = Deck.frankenPick(l)

            pile --> l.diff(picked) --> game.outOfGameCards

            log("Frankendeck".hl, "took", picked.num.hlb, "persistent effects from the other decks")

            then

        case SetupMapAction if board == TidalBoard && game.flooded.none =>
            Random[Clearing](board.inner, c => FloodedAction(c, SetupMapAction))

        // Homeland Marsh: one of each colored pair is flooded with 1-4 players, or left without a suit with 5+
        case SetupMapAction if board == MarshBoard && game.flooded.num + game.unsuited.num < board.floodPairs.num =>
            val (a, b) = board.floodPairs(game.flooded.num + game.unsuited.num)

            if (game.players.num <= 4)
                Random[Clearing]($(a, b), c => MarshFloodedAction(c, SetupMapAction))
            else
                Random[Clearing]($(a, b), c => MarshUnsuitedAction(c, SetupMapAction))

        case MarshFloodedAction(c, then) =>
            game.flooded :+= c

            log(c.name.styled(ED), "was", "flooded".hl ~ ",", board.floodPaths(c)./{ case (a, b) => a.name.hl ~ " and " ~ b.name.hl }.comma, "became adjacent")

            then

        case MarshUnsuitedAction(c, then) =>
            game.unsuited :+= c

            log(c.name.hl, "had no suit")

            then

        case FloodedAction(c, then) =>
            log(c.name.styled(ED), "was", "flooded".hl ~ ",", "water connected", board.connected(c).dropRight(1)./(_.name.hl).comma, "and", board.connected(c).last.name.hl)

            game.flooded :+= c

            then

        case SetupMapAction if options.has(DefaultClearings) && board == AutumnBoard =>
            game.original = AutumnBoard.defaultMapping
            game.mapping = game.original

            game.ruins = board.ruinsIn(clearings)./(_ -> Ruins($)).toMap

            MappingDoneAction

        case SetupMapAction if options.has(AllRandomClearings) =>
            Shuffle[Clearing](game.suited, SaveMappingAction(_))

        case SetupMapAction if options.has(NoClustersClearings) =>
            ShuffleUntil[Clearing](game.suited, l => {
                val mapping = l.zip($(Fox, Fox, Fox, Fox, Rabbit, Rabbit, Rabbit, Rabbit, Mouse, Mouse, Mouse, Mouse)).toMap

                def z(c : Clearing) = game.connected(c).%(mapping(_) == mapping(c)).num

                game.suited./(z).max == 0
            }, SaveMappingAction(_))

        case SetupMapAction if options.has(SuitPairsClearings) =>
            ShuffleUntil[Clearing](game.suited, l => {
                val mapping = l.zip($(Fox, Fox, Fox, Fox, Rabbit, Rabbit, Rabbit, Rabbit, Mouse, Mouse, Mouse, Mouse)).toMap

                def z(c : Clearing) = game.connected(c).%(mapping(_) == mapping(c)).num

                game.suited./(z).%(_ != 1).none
            }, SaveMappingAction(_))

        case SetupMapAction if options.has(ConnectedClearings) =>
            ShuffleUntil[Clearing](game.suited, l => {
                val mapping = l.zip($(Fox, Fox, Fox, Fox, Rabbit, Rabbit, Rabbit, Rabbit, Mouse, Mouse, Mouse, Mouse)).toMap

                def z(c : Clearing) = game.connected(c).%(mapping(_) == mapping(c)).num

                game.suited./(z).min > 0 && FoxRabbitMouse.%(s => game.suited.%(mapping(_) == s)./(z).max < 2).none
            }, SaveMappingAction(_))

        case SetupMapAction if options.has(ThreeFourFiveClearings) =>
            Shuffle[Clearing](game.suited, ThreeFourFiveMappingAction(_))

        case ThreeFourFiveMappingAction(l) =>
            Shuffle[BaseSuit](FoxRabbitMouse, ThreeFourFiveSuitMappingAction(_, l))

        case ThreeFourFiveSuitMappingAction(s, l) =>
            game.original = l.sortBy(c => c.capacity * 2 - board.ruinsIn(clearings).has(c).??(1)).zip(5.times($(s(0))) ++ 4.times($(s(1))) ++ 3.times($(s(2)))).toMap[Suitable, $[BaseSuit]] ++ game.unsuited./(c => (c : Suitable) -> $[BaseSuit]())
            game.mapping = game.original

            ReportMappingAction

        case SaveMappingAction(l) =>
            game.original = l.zip($(Fox, Fox, Fox, Fox, Rabbit, Rabbit, Rabbit, Rabbit, Mouse, Mouse, Mouse, Mouse)./($)).toMap[Suitable, $[BaseSuit]] ++ game.unsuited./(c => (c : Suitable) -> $[BaseSuit]())
            game.mapping = game.original

            ReportMappingAction

        case ReportMappingAction =>
            game.suited.foreach { c =>
                log(c, "was", game.mapping(c))
            }

            game.ruins = board.ruinsIn(clearings)./(_ -> Ruins($)).toMap

            MappingDoneAction

        case MappingDoneAction if board == TundraBoard && game.blizzard.none =>
            Random[(Clearing, Clearing)](board.blizzard, ab => BlizzardAction(ab._1, ab._2, MappingDoneAction))

        case BlizzardAction(a, b, then) =>
            log("Path between", a, "and", b, "was blocked by", "blizzard".hl)

            game.blizzard = $((a, b))

            then

        case MappingDoneAction =>
            SetupLandmarksAction

        // Marsh with 5+ players: the Homeland landmarks go in the clearings without a suit
        case SetupLandmarksAction if game.unsuited.any && game.mousehold.none && game.foxburrow.none && game.rabbittown.none =>
            Shuffle[Clearing](game.unsuited, MarshLandmarksAction(_))

        case MarshLandmarksAction(l) =>
            $(MouseholdLandmark, FoxburrowLandmark, RabbittownLandmark).lazyZip(l).foreach { (m, c) =>
                placeHomelandLandmark(m, c)

                log(m, "was placed in", c)
            }

            SetupLandmarksAction

        // Mountain with MountainSuitedLandmark: a suited landmark goes in the Tower clearing instead (older games, without
        // SuitedLandmarkAnySuit, leave out the landmarks of that clearing's own suit)
        case SetupLandmarksAction if options.has(MountainSuitedLandmark) && board.tower.any && game.lostCity.none && game.mousehold.none && game.foxburrow.none && game.rabbittown.none =>
            val c = board.tower.head
            val own = options.has(SuitedLandmarkAnySuit).?($[BaseSuit]()).|(game.mapping.get(c).|($))

            Random[Landmark]($(LostCityLandmark, MouseholdLandmark, FoxburrowLandmark, RabbittownLandmark).%{
                case MouseholdLandmark => own.has(Mouse).not
                case FoxburrowLandmark => own.has(Fox).not
                case RabbittownLandmark => own.has(Rabbit).not
                case _ => true
            }, SuitedLandmarkAtTowerAction(_))

        case SuitedLandmarkAtTowerAction(l) =>
            val c = board.tower.head

            if (l == LostCityLandmark) {
                game.lostCity :+= c
                game.mapping += c -> FoxRabbitMouse
                game.original = game.mapping
            }
            else
                placeHomelandLandmark(l, c)

            log(l, "was placed in", c, "instead of the", TowerLandmark)

            SetupLandmarksAction

        // MountainBirdsongTower: the map's own landmarks, but on the Mountain the Birdsong Tower in the Tower's clearing instead of the
        // Tower (set before the Simple Landmarks, so a Birdsong Tower toggle finds it placed)
        case SetupLandmarksAction if options.has(MountainBirdsongTower) && game.landmarkDefaultsSet.not =>
            game.landmarkDefaultsSet = true

            game.ferry = board.ferry

            board.tower.foreach { c =>
                game.birdsongTower :+= c

                log(BirdsongTowerLandmark, "was placed in", c, "instead of the", TowerLandmark)
            }

            SetupLandmarksAction

        // Simple Landmarks go with any Landmarks choice: the map's own landmarks are set first, so they keep away from them
        case SetupLandmarksAction if options.of[SimpleLandmark].any && game.landmarkDefaultsSet.not =>
            game.landmarkDefaultsSet = true

            if (options.has(MapDefaultLandmarks)) {
                game.ferry = board.ferry
                game.tower = board.tower
            }

            if (options.has(MountainSuitedLandmark)) {
                game.ferry = board.ferry

                if (game.lostCity.none && game.mousehold.none && game.foxburrow.none && game.rabbittown.none)
                    game.tower = board.tower
            }

            // the Birdsong Tower on the Mountain takes the Tower's place in its clearing when no landmark is there; with the Tower
            // (Map Default) it is placed later, in another clearing, apart from the landmarks
            if (options.has(BirdsongTowerAtTower) && options.has(BirdsongTowerLandmark) && board == MountainBoard && board.tower.any) {
                val c = board.tower.head

                if (game.landmarks.has(c).not) {
                    game.birdsongTower :+= c

                    log(BirdsongTowerLandmark, "was placed in", c)
                }
            }

            SetupLandmarksAction

        case SetupLandmarksAction =>
            if (options.of[Landmark].%!(l => homelandPlaced(l)).any)
                SetupNextLandmarkAction
            else
            {
                if (options.has(MapDefaultLandmarks)) {
                    game.ferry = board.ferry
                    game.tower = board.tower
                }

                if (options.has(MountainSuitedLandmark)) {
                    game.ferry = board.ferry

                    if (game.lostCity.none && game.mousehold.none && game.foxburrow.none && game.rabbittown.none)
                        game.tower = board.tower
                }

                SetupHirelingsAction
            }

        case SetupNextLandmarkAction =>
            val landmarks = options.of[Landmark]
            val done = landmarks.%{
                case FerryLandmark => game.ferry.any
                case LostCityLandmark => game.lostCity.any
                case TowerLandmark => game.tower.any
                case l : SimpleLandmark => SimpleLandmarksExpansion.placed(l)
                case l => homelandPlaced(l)
            }

            val remaining = landmarks.diff(done)

            if (remaining.any) {
                val f = landmarks./~(_ => game.seating.reverse).drop(done.num)(0)

                Ask(f)
                    .each(landmarks)(l => SetupLandmarkAction(f, l, remaining.num > 1).!(done.has(l)))
                    .needOk
            }
            else
                SetupHirelingsAction

        case SetupLandmarkAction(f, FerryLandmark, more) =>
            val l = game.riverside.diff(game.landmarks)

            Ask(f).each(l.diff(game.landmarks./~(game.connected)).some.|(l).some.|(clearings.diff(game.landmarks)))(c => SetupLandmarkClearingAction(f, FerryLandmark, c)).cancelIf(more)

        case SetupLandmarkClearingAction(f, FerryLandmark, c) =>
            game.ferry :+= c

            log(f, "placed", FerryLandmark, "in", c)

            SetupNextLandmarkAction

        case SetupLandmarkAction(f, TowerLandmark, more) =>
            // with the Simple Landmarks taking clearings first, a wider choice when nothing fits (it was never empty before them)
            Ask(f).each(game.ruins.keys.$.diff(game.landmarks).some.|(clearings.diff(game.landmarks)))(c => SetupLandmarkClearingAction(f, TowerLandmark, c)).cancelIf(more)

        case SetupLandmarkClearingAction(f, TowerLandmark, c) =>
            game.tower :+= c

            log(f, "placed", TowerLandmark, "in", c)

            SetupNextLandmarkAction

        case SetupLandmarkAction(f, LostCityLandmark, more) =>
            // with the Simple Landmarks taking clearings first, a wider choice when nothing fits (it was never empty before them)
            val free = game.riverside.diff(game.landmarks)
            Ask(f).each(free.diff(game.landmarks./~(board.connected)).some.|(free).some.|(clearings.diff(game.landmarks)))(c => SetupLandmarkClearingAction(f, LostCityLandmark, c)).cancelIf(more)

        case SetupLandmarkClearingAction(f, LostCityLandmark, c) =>
            game.lostCity :+= c

            game.mapping += c -> FoxRabbitMouse
            game.original = game.mapping

            log(f, "placed", LostCityLandmark, "in", c)

            SetupNextLandmarkAction

        case SetupLandmarkAction(f, l @ (MouseholdLandmark | FoxburrowLandmark | RabbittownLandmark), more) =>
            val s = l @@ {
                case MouseholdLandmark => Mouse
                case FoxburrowLandmark => Fox
                case _ => Rabbit
            }

            val free = clearings.diff(game.landmarks).diff(game.landmarks./~(game.connected))
            val l1 = free.%(c => game.mapping.get(c).?(_.has(s)))

            Ask(f).each(l1.some.|(free).some.|(clearings.diff(game.landmarks)))(c => SetupLandmarkClearingAction(f, l, c)).cancelIf(more)

        case SetupLandmarkClearingAction(f, l @ (MouseholdLandmark | FoxburrowLandmark | RabbittownLandmark), c) =>
            placeHomelandLandmark(l, c)

            log(f, "placed", l, "in", c)

            SetupNextLandmarkAction

        case SetupHirelingsAction =>
            if (options.has(NoHirelings))
                DraftCardsAction
            else
                Shuffle[Hireling](options.of[IncludeHireling]./(_.hireling).%(TurnlingsExpansion.drawable(_, options)), ShuffleHirelingsAction(_))

        case ShuffleHirelingsAction(l) =>
            val (normal, demoted, total) = options.of[HirelingsOption].only @@ {
                case ThreeDemotedHirelings => (0, 3, 3)
                case TwoDemotedOneNormalHirelings => (1, 2, 3)
                case OneDemotedTwoNormalHirelings => (2, 1, 3)
                case ThreeNormalHirelings => (3, 0, 3)
                case ThreeRandomHirelings => (3, 3, 3)
                case SelectedHirelings => (999, 999, 999)
            }

            l.foreach { h =>
                if (game.unhired.num < total) {
                    if ((h.demoted && game.unhired.%(_.demoted).num < demoted) || (h.demoted.not && game.unhired.%(_.demoted.not).num < normal)) {
                        if (options.has(HirelingHirelingClash) || options.has(FactionHirelingClash) || game.unhired./(_.clashKey).has(h.clashKey).not) {
                            if (options.has(FactionHirelingClash) || game.candidates.%(_.clashKey == h.clashKey).none || game.candidates.%(_.clashKey.in(h.clashKey, game.unhired./(_.clashKey)).not).num > players.num) {
                                game.unhired :+= h
                            }
                        }
                    }
                }
            }

            if (game.unhired.any)
                log("Hirelings drawn", game.unhired./(_.elem).comma)
            else
                log("No Hirelings drawn")

            game.thresholds = 1.to(game.unhired.num)./(_ * 4)

            if (game.unhired.any)
                log("Thresholds for hire", game.thresholds./(_.vp).comma)

            SetupNextHirelingAction

        case SetupNextHirelingAction =>
            val l = game.unhired.%(h => game.states.contains(h).not)

            if (l.any) {
                val f = game.unhired./~(_ => game.seating).reverse.drop(game.unhired.num - l.num)(0)

                if (l.%(_.setup).any)
                    Ask(f).each(l.%(_.setup))(SetupHirelingAction(f, _)).needOk
                else
                    Force(SetupHirelingAction(f, l(0)))
            }
            else
                DraftCardsAction

        case DraftCardsAction if options.has(CardDraftFive) =>
            // bots in Advanced Setup (Law of Rootbotics 3.4): with one or two humans the dominance cards leave the deck before the draft
            if (players.of[Clockwork].any && (game.drafters.num <= 2 || Clockwork.coop) && deck.$.of[Dominance].any) {
                deck --> deck.$.of[Dominance] --> game.outOfGameCards

                log("The dominance cards were set aside, as bots play")

                DraftCardsAction
            }
            else
            if (deck.num < game.drafters.num * 5 && pile.any)
                Shuffle[DeckCard](pile, ShufflePileAction(_, DraftCardsAction))
            else {
                val pp = game.drafters.%(p => game.predrafts(p).none)

                if (pp.any) {
                    val p = pp(0)

                    val l = deck.get.take(5)

                    deck --> l --> game.predrafts(p)

                    log(p, "drew", 5.of("card"))

                    p.notify(l./(d => ViewCardInfoAction(p, p.elem ~ " drew " ~ 5.cards, d)))

                    DraftCardsAction
                }
                else
                    DraftCardsDoneAction
            }

        case DraftCardsAction =>
            DraftCardsDoneAction

        case DraftCardsDoneAction =>
            DraftFactionsAction

        case DraftFactionsAction =>
            val players = game.drafters

            // a faction whose bot plays (AdsetBotOption) isn't drawn: the bot replaces it (Law of Rootbotics 3.2)
            val botKeys = game.players.of[Clockwork]./(_.clashKey)

            val factions =
                (if (options.has(FactionHirelingClash))
                    game.candidates
                else
                    game.candidates.%(_.clashKey.in(game.unhired./(_.clashKey)).not)).%!(f => f.clashKey.in(botKeys) && f.is[Hero].not)

            val militant = factions.of[Feline] ++ factions.of[Aviary] ++ factions.of[Underground] ++ factions.of[Horde] ++ factions.of[Expedition] ++ factions.of[InvasiveEEE]

            val all =
                if (factions.num == players.num)
                    $(game.players.of[Clockwork].any.?(factions).|(game.candidates))
                else
                if (militant.any)
                    militant./~(m => factions.but(m)./~(l => factions.but(m).but(l).combinations(players.num - 1)./(c => m +: (c :+ l))))
                else
                    factions.combinations(players.num + 1).$

            // with a Doomed Expansion faction in the pool, no draw that could seat factions that can't play together
            // (pools without one draw as before, so older games replay the same)
            val combinations = factions.intersect(AdvancedSetup.doomed).any.?(all.%(t => AdvancedSetup.clash(t, game.players.num).not).some.|(all)).|(all)

            Random[$[Faction]](combinations, t => FactionsCombinationAction(t))

        case FactionsCombinationAction(t) =>
            game.drawn = t

            if (options.has(RandomCharacter))
                Shuffle[Character](HeroExpansion.characters(options), t => CharactersCombinationAction(t))
            else
                DraftCaptainsAction

        case CharactersCombinationAction(t) =>
            game.drawn.of[Hero].lazyZip(t).foreach((h, c) => game.chars += h -> c)

            log("Drawn factions", game.playChoices./(_.elem).comma)

            DraftCaptainsAction

        // the Knaves' four Captain cards are dealt with the drawn factions, so the draft shows them
        case DraftCaptainsAction if options.has(KnavesCaptainsInDraft) && game.drawn.of[Knaves].exists(f => game.draftCaptains.contains(f).not) =>
            val f = game.drawn.of[Knaves].%(f => game.draftCaptains.contains(f).not).first

            Shuffle[KnaveCaptain](Knaves.captainsFor(options), l => DraftCaptainsDealtAction(f, l))

        case DraftCaptainsDealtAction(f, l) =>
            game.draftCaptains += f -> l.take(4)

            log(f, "drew", game.draftCaptains(f)./(_.elem).comma, "as Captain cards")

            DraftCaptainsAction

        case DraftCaptainsAction =>
            Milestone(SetupFactionsAction)

        case SetupFactionsAction =>
            SetupNextFactionAction(0.until(players.num).%!(game.ordering.contains).$, game.candidates.%!(game.states.contains))

        case SetupNextFactionAction(Nil, _) =>
            game.factions = 0.until(players.num)./(game.ordering)

            SetupDoneAction

        case SetupNextFactionAction(indices, remaining) if options.has(FactionSeatingGiven) && options.has(SetupOrderPriority) =>
            val f = remaining.minBy(_.priority)
            val n = game.candidates.indexOf(f)

            SetupFactionIndexAction(f, n)

        case SetupNextFactionAction(indices, remaining) if options.has(FactionSeatingGiven) && options.has(SetupOrderReverse) =>
            val n = indices.max
            val f = game.candidates(n)

            SetupFactionIndexAction(f, n)

        // a Clockwork bot seated in Advanced Setup (AdsetBotOption) sets up in its seat's turn, picking nothing
        case SetupNextFactionAction(indices, remaining) if options.has(FactionSeatingRandom) && options.has(SetupOrderReverse) && game.seating(indices.max).is[Clockwork] =>
            val f = game.seating(indices.max).asInstanceOf[Clockwork]

            SetupFactionIndexAction(f, indices.max)

        // setting up by priority, the bots first
        case SetupNextFactionAction(indices, remaining) if options.has(FactionSeatingRandom) && options.has(SetupOrderPriority) && indices.exists(n => game.seating(n).is[Clockwork]) =>
            val n = indices.%(n => game.seating(n).is[Clockwork]).first

            SetupFactionIndexAction(game.seating(n).asInstanceOf[Clockwork], n)

        case SetupNextFactionAction(indices, remaining) if options.has(FactionSeatingRandom) && options.has(SetupOrderPriority) =>
            val f = remaining.minBy(_.priority)

            Random(indices, SetupFactionRandomIndexAction(f, _))

        case SetupNextFactionAction(indices, remaining) if options.has(FactionSeatingRandom) && options.has(SetupOrderReverse) =>
            val n = indices.max

            val l = game.drawn./(f => f.as[Hero]./(h => FactionCharacterChoice(h, game.chars(h))).|(FactionChoice(f)))

            // InsurgentLockOn: the last faction drawn, if insurgent, can't be picked until a militant faction has been
            val locked = options.has(InsurgentLockOn).??(game.drawn.drop(game.drafters.num).any.??(game.drawn.lastOption.%(f => AdvancedSetup.militant(f).not).$.%(_ => game.drawn.diff(remaining).exists(AdvancedSetup.militant).not)))

            YYSelectObjectsAction(game.seating(n), l)
                .withGroup(locked.any.?("Choose faction" ~ " (" ~ locked./(_.elem).comma ~ " is locked until a militant faction is picked)").|("Choose faction"))
                .withRule(l => remaining.has(l.faction) && locked.has(l.faction).not)
                .withThen(f => SelectFactionAction(game.seating(n), n, f))("Play as " ~ _.elem)("~~~")

        case SetupNextFactionAction(indices, remaining) =>
            +++(indices)
            +++(remaining)
            +++(options)

            throw new Error("hmm")

        case SelectFactionAction(p, n, f) =>
            game.ftp += f.faction -> p
            game.ptf += p -> f.faction

            log(p, "played", f)

            SetupFactionIndexAction(f.faction, n)

        case SetupRandomFactionIndexAction(f, n) =>
            SetupFactionIndexAction(f, n)

        case SetupFactionRandomIndexAction(f, n) =>
            SetupFactionIndexAction(f, n)

        case SetupFactionIndexAction(f, n) =>
            game.ordering += n -> f

            Milestone(CreatePlayerAction(f))

        case InitDoneAction =>
            game.expansions = game.expansionsFor(factions)

            StartPlayerTurnAction(factions.first)

        case FactionInitAction(f) =>
            game.factions :+= f

            if (game.predrafts.get(game.ftp(f))./~(_.get).any) {
                game.predrafts(game.ftp(f)) --> f.hand

                FactionSetupAction(f)
            }
            else
                DrawCardsAction(f, 3, NotInLog(OnSetup), AddCardsAction(f, FactionSetupAction(f)))

        case StartingCornerAction(f) =>
            val cc = game.corners./~(board.opposite).diff(game.corners).some.|(board.corners.diff(game.corners))

            Ask(f).each(cc)(ChooseCornerAction(f, _)).needOk

        case ChooseCornerAction(f, r) =>
            game.corners :+= r
            StartingClearingAction(f, r)

        case AfterSetupAction(f : Hero, then) =>
            AddRuinItemsAction(then)

        case AfterSetupAction(f : Horde, then) if options.has(SeparateItemsInRuins) =>
            AddRuinItemsAction(then)

        case AfterSetupAction(f : Horde, then) if factions.of[Hero].none && factions.of[Horde].starting.has(f) =>
            AddRuinItemsAction(then)

        case AfterSetupAction(f : RF.type, then) if (options.has(MixedDeck) || options.has(FrankenDeck)) && deck.$.of[CraftEffectCard].exists(_.effect == BoatBuilders) =>
            deck --> deck.$.of[CraftEffectCard].%(_.effect == BoatBuilders) --> game.outOfGameCards

            // log(BoatBuilders, "float away")

            then

        case AfterSetupAction(f : CommonInvasive, then) if (options.has(MixedDeck) || options.has(FrankenDeck)) && deck.$.of[CraftEffectCard].exists(_.effect == BoatBuilders) =>
            deck --> deck.$.of[CraftEffectCard].%(_.effect == BoatBuilders) --> game.outOfGameCards

            // log(BoatBuilders, "float away")

            then

        case AfterSetupAction(f : Mischief, then) if (options.has(MixedDeck) || options.has(FrankenDeck)) && deck.$.of[CraftEffectCard].exists(_.effect == CorvidPlanners) =>
            deck --> deck.$.of[CraftEffectCard].%(_.effect == CorvidPlanners) --> game.outOfGameCards

            // log(CorvidPlanners, "fly away")

            then

        case AfterSetupAction(f, then) =>
            then

        case AddRuinItemsAction(then) =>
            Shuffle[Item]($(Boots, Sword, Hammer, Bag), ShuffleRuinItemsAction(_, then))

        case ShuffleRuinItemsAction(l, then) =>
            game.ruins.keys.lazyZip(l).foreach { (r, i) =>
                game.ruins += r -> Ruins(game.ruins(r).items :+ i)
            }

            then

        case SetupDoneAction =>
            val n = 3

            val remaining = factions.%(_.hand.num > n)

            if (remaining.any) {
                MultiAsk(remaining./(f =>
                    XXSelectObjectsAction(f, f.hand)
                        .withGroup(f.elem ~ " keeps " ~ n.cards)
                        .withRule(_.num(n))
                        .withThen(l => DraftLimitDiscardAction(f, f.hand.diff(l), SetupDoneAction))(l => "Keep".hl ~ l./(" " ~ _.elem))
                        .withExtra($(NoHand))
                        .perform(soft)
                ))
            }
            else
                (factions ++ hirelings).foldRight(InitDoneAction : ForcedAction)((f, q) => AfterSetupAction(f, q))

        case DraftLimitDiscardAction(f, l, then) =>
            f.hand --> l --> deck

            Shuffle(deck, ShuffleDeckAction(_, then))

        case ShuffleDeckAction(l, then) =>
            deck --> l --> deck

            then

        case PlacePieceAction(f, r, p, then) =>
            f.reserve --> p --> r

            f.log("placed", p.of(f), "in", r)

            then

        case PlacePiecesAction(f, r, l, then) =>
            l.foreach(p => f.reserve --> p --> r)

            f.log("placed", l./(_.of(f)).comma, "in", r)

            then

        case PlacePieceClearingsAction(f, l, p, then) =>
            l.foreach(r => f.reserve --> p --> r)

            l.distinct.foreach(r => f.log("placed", l.count(r).times(p.of(f)).comma, "in", r))

            then

        case _ => UnknownContinue
    }

}
