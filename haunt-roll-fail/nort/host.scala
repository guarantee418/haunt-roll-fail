package nort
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

object Host extends hrf.host.BaseHost {
    val gaming = nort.gaming
    val path = "nort"

    type W = Faction

    // NORT_HARD=1: the first seat plays the Hard bot (BotHard), the others the Easy one; NORT_HARD=all: every seat Hard;
    // NORT_HARD=robotos: the first seat plays Robotos (BotRobotos, with its cheats), the others Hard
    def hard(g : G, f : F) = sys.env.get("NORT_HARD") match {
        case Some("all") | Some("robotos") => true
        case Some("1") => g.players.head == f
        case _ => false
    }

    // Adset games: the seat's clan once drafted
    def clan(g : G, p : F) : Faction = g.ptf.get(p).orNull

    def askBot(g : G, p : F, actions : $[UserAction]) = {
        val f = clan(g, p)
        val bot = (f == null || g.adset).?(new BotAdset(p, hard(g, p)) : Bot).|(g.robotos(f).?(new BotRobotos(f) : Bot).|(hard(g, p).?(new BotHard(f) : Bot).|(new BotXX(f))))
        // NORT_REASONS=1: why each seat is asked, as its Discord turn ping says (TurnReasons), and the action that asked
        if (sys.env.get("NORT_REASONS").has("1")) println("REASON " + TurnReasons.of(g, p, actions) + " <- " + (g.asker match { case a : Product => a.productPrefix ; case _ => "" }))
        val start = System.nanoTime
        val r = bot.ask(actions, 0)(g)
        val ms = (System.nanoTime - start) / 1000000
        // NORT_TTRACE=1: every choice of the bots, in short
        if (sys.env.get("NORT_TTRACE").has("1")) println((hard(g, p).?("H ").|("E ")) + p + " " + (f != null).??(g.states(f).fame.toString) + " " + r.immediate.unwrap.toString.take(150))
        // NORT_TIMING=1: the slowest decisions of the Hard bot
        if (sys.env.get("NORT_TIMING").has("1") && hard(g, p) && ms > 300)
            println("SLOW " + ms + "ms " + g.setup.num + "p year " + g.year + " " + actions.num + " actions, first " + actions.head.unwrap.toString.take(80))
        // NORT_TRACE=1: what the Hard bot chose, with its best alternatives
        if (sys.env.get("NORT_TRACE").has("1") && hard(g, p) && f != null && actions.num > 1) {
            val l = g.explode(actions, false, None).notOf[Hidden].%(_.isInstanceOf[Unavailable].not)
            val e = new HardEvaluation(f)(g)
            val scored = l./(a => a -> e.eval(a).head.weight).sortBy(-_._2)
            if (scored.exists(_._1.unwrap.isInstanceOf[PassAction]))
                println("   hand: " + g.states(f).hand./(c => c.name + "=" + e.cardValue(c).round).mkString(", ") + " pile " + g.pile.num + " explorable " + MapExpansion.explorable(f, false)(g).num + " sample " + g.pile.take(2)./(t => MapExpansion.placements(t, Some(MapExpansion.explorable(f, false)(g)), false)(g).num))
            println("Y" + g.year + " " + f + " food " + g.states(f).food + " wood " + g.states(f).wood + " lore " + g.states(f).lore + " fame " + g.states(f).fame + " units " + g.onMap(f) + " | " + scored.take(4)./{ case (a, w) => w + " " + a.unwrap.toString.take(110) }.mkString("\n      "))
        }
        r
    }

    // NORT_NEWBLOOD=1: only the New Blood clans
    // NORT_LION=1: the fan-made Lion Kingdom in every game
    // NORT_EAGLE=1: the prototype Eagle Clan in every game (NORT_DRAGON=1: the Dragon Clan, both together too); NORT_VAETTIR=1: the prototype Dark Vaettir with the Creatures module
    // NORT_CORECLANS=1: only the seven core clans
    def factions = sys.env.get("NORT_NEWBLOOD").has("1").?(NewBlood.clans).|(sys.env.get("NORT_CORECLANS").has("1").?($[Faction](Bear, Boar, Goat, Raven, Snake, Stag, Wolf)).|($(Bear, Boar, Goat, Raven, Snake, Stag, Wolf) ++ NewBlood.clans :+ Lion :+ Eagle))
    def subjects = factions

    // Random colors, game length and victory options; random teams half the time with three or more players (NORT_TEAMS=1: always)
    // NORT_AUTOMA=1: solo games, one clan against the Automa
    def batch = sys.env.get("NORT_PLAYERS")./(_.toInt)./(n => $(n, n, n, n, n).take(sys.env.get("NORT_BATCH")./(_.toInt).|(5))).|($(2, 3, 4, 5, 6))./(n => () => {
        val solo = sys.env.get("NORT_AUTOMA").has("1")
        // NORT_TRAINING=1: Training Fields duels between two core clans
        val training = sys.env.get("NORT_TRAINING").has("1")
        // NORT_CORE=1: the core game only (seven years, no modules), with NORT_PLAYERS players if set
        val core = sys.env.get("NORT_CORE").has("1")
        val l = training.?($(Bear, Boar, Goat, Raven, Snake, Stag, Wolf).shuffle.take(2)).|(solo.?(factions.shuffle.take(1) :+ Automa).|(sys.env.get("NORT_LION").has("1").?((Lion +: factions.but(Lion).shuffle.take(n - 1)).shuffle).|((sys.env.get("NORT_EAGLE").has("1") || sys.env.get("NORT_DRAGON").has("1")).?({ val forced = sys.env.get("NORT_EAGLE").has("1").$[Faction](Eagle) ++ sys.env.get("NORT_DRAGON").has("1").$[Faction](Dragon) ; (forced ++ factions.diff(forced).shuffle.take(n - forced.num)).shuffle }).|(sys.env.get("NORT_BEAR").has("1").?((Bear +: factions.but(Bear).shuffle.take(n - 1)).shuffle).|(sys.env.get("NORT_HORSE").has("1").?((Horse +: factions.but(Horse).shuffle.take(n - 1)).shuffle).|(factions.shuffle.take(n)))))))
        val colors = l.zip(PlayerColor.all.shuffle)./{ case (f, c) => ColorOption(f, c) }
        // NORT_CREATURES=1: always with the Creatures module (and the More Creatures variant half the time); NORT_WARCHIEFS=1: always with Warchiefs; NORT_WILDERNESS=1: always with Wilderness
        val creatures = sys.env.get("NORT_CREATURES").has("1") || random() < 0.5
        val wastelands = sys.env.get("NORT_WASTELANDS").has("1") || random() < 0.5
        // Teams: any split into two or more teams (two to n - 1 of them, players put in at random)
        val teamed = n >= 3 && solo.not && (sys.env.get("NORT_TEAMS").has("1") || random() < 0.5)
        val k = 2 + (random() * (n - 2)).toInt
        val split = l.indices.toList./(i => (i < 2).?(i).|((random() * k).toInt))
        val teams = teamed.??(TeamPlay +: l.zip(split.shuffle)./{ case (f, t) => TeamOption(f, t) })
        // NORT_VICTORY=1: always with Alternative victory, with random or chosen cards
        val alt = sys.env.get("NORT_VICTORY").has("1") || random() < 0.5
        val chosen = alt && random() < 0.5
        val usable = VictoryCard.all.%(c => creatures || VictoryExpansion.needsCreatures(c).not).shuffle
        // NORT_DOMINATION=1 (with NORT_PC=1): Domination victory only, as older games had it; NORT_DOMINATION=2: the Domination victory
        // beside the others (DominationVictory), which PC games get at random otherwise
        val domination = sys.env.get("NORT_PC").has("1") && sys.env.get("NORT_DOMINATION").has("1")
        val dominationToo = sys.env.get("NORT_PC").has("1") && (sys.env.get("NORT_DOMINATION").has("2") || (domination.not && random() < 0.7))
        val victory = domination.?(DominationOnly : VictoryChoice).|(alt.?(chosen.?(AltVictoryChosen : VictoryChoice).|(AltVictoryRandom)).|((random() < 0.3).?(FameOnly : VictoryChoice).|(StandardVictory))) +:
            ((alt && random() < 0.5).$(VictoryModeOption(true)) ++ chosen.??(usable.%(_.mapControl).take(1) ++ usable.%(_.mapControl.not).take(teams.any.?(3).|(2)))./(VictoryCardOption(_)))
        val options = colors ++ $(YearsOption.all.shuffle.head) ++ $(EditionChoice.all.shuffle.head) ++ victory ++ (random() < 0.3).$(FirstSeatStarts) ++ (random() < 0.8).$(ChooseCasualties) ++ (random() < 0.8).$(BuildOrUpgrade) ++ (random() < 0.8).$(GloryCollectFirst, HiddenWaysCreatures, CardRecruitsCompanions, BothRerolls) ++ (random() < 0.8).$(TakeUnrestCard) ++ (random() < 0.8).$(ClanPowerReports) ++ (random() < 0.8).$(MendFigures) ++ (random() < 0.8).$(OxPicksSpace) ++ (random() < 0.8).$(JoinedTilesOnly, NastrondWood) ++ (random() < 0.8).$(SimultaneousCurse) ++ (random() < 0.8).$(KrakenFromTerritory, DragonExtraFromTerritory, KnowledgeEachTerritory, KrakenMovesTide, ReportsDontWait, FutureSightLastYear, AchievementsAside, PrintedNewBlood, LynxBothAtSetup) ++ (random() < 0.8).$(TamerSparesHrimgandr) ++ (sys.env.get("NORT_CREATURES_FIRST").has("1")).$(CreaturesMoveFirst) ++ (random() < 0.8).$(PrintedSquirrelClan, NewBloodPrintFile) ++ (random() < 0.8).$(EndOfYearAfterGeysers) ++ (random() < 0.8).$[Meta.O](LynxesCostWinter, LynxCampRecruitsLynx, MielikkiAgainstCreatures, ChiefMoveFromHeld, ChiefMoveAfterMove, MilitaryRerollCreatures, HorseTwoGuards, FameRetreatKills, FameAltarClosed) ++ (random() < 0.8).$(PCChiefCampPays) ++ (random() < 0.8).$(GuardCasualtyAsked) ++ (random() < 0.8).$(PickLoneLoss, GuardBeforeChief, ScorchedAfterEvents) ++ (random() < 0.8).$(SailOnFromPort, ThreePlayerBeaches) ++ (random() < 0.8).$(TeamVictoryAllCards) ++ (random() < 0.8).$(PrintedVictoryCards) ++ (random() < 0.8).$(PCDominationChoice) ++ dominationToo.$(DominationVictory) ++
            creatures.$(ModuleOption(Creatures)) ++ (creatures && random() < 0.5).$(MoreCreatures) ++
            (sys.env.get("NORT_WARCHIEFS").has("1") || random() < 0.5).?(WarchiefsChoice.all.shuffle.take(1)).|((random() < 0.3).$(WarchiefCards)) ++ (random() < 0.3).$(NoDrawDevelopments) ++ (random() < 0.3).$(NoDefensiveStrategy) ++ (random() < 0.4).$(ExtraDevelopment, FewerDevelopments).shuffle.take(1) ++ (random() < 0.3).$(ExtraAchievement) ++ (random() < 0.5).$(BalancedStartTiles) ++
            // NORT_FAMEUP=1: always with the Clan Fame upgrades
            (sys.env.get("NORT_FAMEUP").has("1") || random() < 0.3).$(ModuleOption(FameUpgradesModule)) ++ (sys.env.get("NORT_FAMEUP").has("1") || random() < 0.8).$[Meta.O](FameUpgradesNewBlood, FameUpgradesEagleDragon, WartimeAnyResource) ++ (random() < 0.8).$(LionOwnDeck, LordsWhileContested, LordsInEveryFight, LionOst, LionChapelPeers, LionChapelVow, LionChapelLore, LionFaith) ++
            // NORT_HORIZONS=1: always with the Uncharted Horizons Development cards and map tiles
            (sys.env.get("NORT_HORIZONS").has("1") || random() < 0.5).$(HorizonsDevelopments) ++ (sys.env.get("NORT_HORIZONS").has("1") || random() < 0.5).$(HorizonsTiles) ++
            // Wilderness and Wastelands: the whole expansion as older games have it, or its parts (tiles, creatures) with a few bans
            (sys.env.get("NORT_WILDERNESS").has("1") || random() < 0.5).??((random() < 0.3).?($[hrf.meta.GameOption](ModuleOption(Wilderness))).|(
                (random() < 0.7).$(WildernessTiles) ++ (creatures && random() < 0.7).$(WildernessCreatures))) ++
            (random() < 0.3).??(BanEnvironment.all.shuffle.take(3) ++ BanCreature.all.shuffle.take(2)) ++
            // NORT_EVENTS=1: always with the Events module
            (sys.env.get("NORT_EVENTS").has("1") || random() < 0.5).$(ModuleOption(EventsModule)) ++
            // NORT_SEA=1: always with the Sea module
            (sys.env.get("NORT_SEA").has("1") || random() < 0.5).$(ModuleOption(Sea)) ++
            // NORT_MINERALS=1: always with the Minerals module (fan content)
            (sys.env.get("NORT_MINERALS").has("1") || random() < 0.5).$(ModuleOption(MineralsModule)) ++
            // NORT_TOWERS=1: always with the Tower PC version (fan content)
            (sys.env.get("NORT_TOWERS").has("1") || random() < 0.5).$(ModuleOption(TowersModule)) ++
            // NORT_PCCHIEFS=1: always with the Warchiefs PC version (fan content), when the warchiefs are in
            (sys.env.get("NORT_PCCHIEFS").has("1") || random() < 0.3).$(ModuleOption(WarchiefsPC)) ++
            // NORT_DRAGONVAR=1: always with Robotos's Dragon variant (fan content)
            (sys.env.get("NORT_DRAGONVAR").has("1") || random() < 0.3).$(ModuleOption(DragonVariant)) ++
            // NORT_BEARBORDER=1: always with Robotos's border Bear (fan content)
            (sys.env.get("NORT_BEARBORDER").has("1") || random() < 0.3).$(ModuleOption(BearBorder)) ++
            // NORT_AGGRESSIVE=1: always with Marzaus's Aggressive creatures (fan content), when the creatures are in
            (creatures && (sys.env.get("NORT_AGGRESSIVE").has("1") || random() < 0.3)).$(ModuleOption(AggressiveCreatures)) ++
            (creatures && (sys.env.get("NORT_VAETTIR").has("1") || random() < 0.4)).$(DarkVaettirOption) ++
            // NORT_MILITARY=1: always with the Military paths module (fan content)
            (sys.env.get("NORT_MILITARY").has("1") || random() < 0.5).$(ModuleOption(MilitaryModule)) ++
            // NORT_FAME=1: always with Alternative fame gains (fan content), when the victory isn't Alternative victory
            (alt.not && (sys.env.get("NORT_FAME").has("1") || random() < 0.4)).$(ModuleOption(FameGainsModule)) ++
            // NORT_PC=1: always the PC version (fan content), with the modules it turns on (not against the Automa)
            (sys.env.get("NORT_PC").has("1") && solo.not).??(PCVersion.needs./(ModuleOption) ++ PCVersion.tiles ++ $(ModuleOption(PCVersion)) ++ sys.env.get("NORT_PCOLD").has("1").not.??($(PCVersionUpdate, PCVedrfolnirReveal, PCVedrfolnirNoTile, PCMineChoice, PCRangersScout, PCSeenOnly, PCMinePerMine, PCOneUpgrade, PCNavalPort, PCHallShield, PCHallSafe, PCArmyCap, PCTowerPoints, PCScoutFame, PCScorchedSeen, PCJotnarCamp))) ++
            // NORT_WASTELANDS=1: always with Wastelands; a random central tile choice either way (it needs no module),
            // NORT_CENTRAL=1: never the standard tile; NORT_CENTRAL=<tile id>: always that tile
            wastelands.??((random() < 0.3).?($[hrf.meta.GameOption](ModuleOption(Wastelands))).|((random() < 0.7).$(WastelandsTiles) ++ (creatures && random() < 0.7).$(WastelandsCreatures))) ++ $(CentralChoice.all.%(c => creatures || c.tile.forall(Waste.creatureOnly.has(_).not)).%(c => c != StandardCentral || sys.env.get("NORT_CENTRAL").has("1").not)
                .%(c => sys.env.get("NORT_CENTRAL").%(_ != "1").forall(c.tile.has)).shuffle.head) ++
            teams
        val level = solo.$(AutomaLevelOption(1 + (random() * 6).toInt))
        val all = training.?(colors ++ $(TrainingFieldsOption) ++ (random() < 0.8).$(TrainingExploreSides) ++ (random() < 0.3).$(FirstSeatStarts)).|(core.?(colors).|(options ++ level ++ level.exists(_.level >= 3).$(ModuleOption(Creatures))))
        all.foreach(o => assert(Meta.parseOption(Meta.writeOption(o)) == $(o), o))
        // NORT_ADSET=1: Adset games, with seats that draft their clans (random setup choices)
        if (sys.env.get("NORT_ADSET").has("1")) {
            val lands = (n > 2).?(AdsetLands.all).|(AdsetLands.all.but(LandsSeatChooses)).shuffle.head
            // NORT_HARD=robotos: the first seat is Robotos
            val robotos = sys.env.get("NORT_HARD").has("robotos").$(RobotosSeatOption(MetaAdset.factions.head))
            // NORT_HUMAN=1: the last seat counts as a person (game.human), the others as bots
            val bots = sys.env.get("NORT_HUMAN").has("1").??(MetaAdset.factions.take(n - 1)./(BotSeatOption(_)))
            bots.foreach(o => assert(MetaAdset.parseOption(MetaAdset.writeOption(o)) == $(o), o))
            val adset = $(YearsOption.all.shuffle.head) ++ $(EditionChoice.all.shuffle.head) ++ victory ++ (random() < 0.5).$(ModuleOption(Warchiefs)) ++ (random() < 0.5).$(ModuleOption(Sea)) ++ (random() < 0.8).$(ChooseCasualties) ++ (random() < 0.8).$(BuildOrUpgrade) ++ (random() < 0.8).$(GloryCollectFirst, HiddenWaysCreatures, CardRecruitsCompanions, BothRerolls) ++ (random() < 0.8).$(TakeUnrestCard) ++ (random() < 0.8).$(ClanPowerReports) ++ (random() < 0.8).$(MendFigures) ++ (random() < 0.8).$(OxPicksSpace) ++ (random() < 0.8).$(JoinedTilesOnly, NastrondWood) ++ (random() < 0.8).$(SimultaneousCurse) ++ (random() < 0.8).$(KrakenFromTerritory, DragonExtraFromTerritory, KnowledgeEachTerritory, KrakenMovesTide, ReportsDontWait, FutureSightLastYear, AchievementsAside, PrintedNewBlood, LynxBothAtSetup) ++ (random() < 0.8).$(TamerSparesHrimgandr) ++ (sys.env.get("NORT_CREATURES_FIRST").has("1")).$(CreaturesMoveFirst) ++ (random() < 0.8).$(PrintedSquirrelClan, NewBloodPrintFile) ++ (random() < 0.8).$(EndOfYearAfterGeysers) ++ (random() < 0.8).$[Meta.O](LynxesCostWinter, LynxCampRecruitsLynx, MielikkiAgainstCreatures, ChiefMoveFromHeld, ChiefMoveAfterMove, MilitaryRerollCreatures, HorseTwoGuards, FameRetreatKills, FameAltarClosed) ++ (random() < 0.8).$(PCChiefCampPays) ++ (random() < 0.8).$(GuardCasualtyAsked) ++ (random() < 0.8).$(PickLoneLoss, GuardBeforeChief, ScorchedAfterEvents) ++ (random() < 0.8).$(SailOnFromPort, ThreePlayerBeaches) ++ (random() < 0.5).$(BalancedStartTiles) ++ (random() < 0.8).$(LionOwnDeck, LordsWhileContested, LordsInEveryFight, LionOst, LionChapelPeers, LionChapelVow, LionChapelLore, LionFaith, FameUpgradesNewBlood) ++ (random() < 0.8).$(FameUpgradesEagleDragon) ++ (random() < 0.8).$(WartimeAnyResource) ++ (random() < 0.4).$(ExtraDevelopment, FewerDevelopments).shuffle.take(1) ++ (sys.env.get("NORT_AGGRESSIVE").has("1") || random() < 0.3).$(ModuleOption(AggressiveCreatures)) ++ (victory.head.is[AltVictoryRandom.type].not && victory.head.is[AltVictoryChosen.type].not && (sys.env.get("NORT_FAME").has("1") || random() < 0.3)).$(ModuleOption(FameGainsModule)) ++ robotos ++ bots :+ lands
            MetaAdset.createGame(MetaAdset.factions.take(n), adset.distinct)
        }
        else {
            // NORT_HARD=robotos: the first seat is Robotos
            val robotos = sys.env.get("NORT_HARD").has("robotos").$(RobotosOption(l.head))
            // NORT_HUMAN=1: the last clan counts as a person (game.human), the others as bots
            val bots = sys.env.get("NORT_HUMAN").has("1").??(l.dropRight(1).but(Automa)./(BotClanOption(_)))
            bots.foreach(o => assert(Meta.parseOption(Meta.writeOption(o)) == $(o), o))
            new G(l, (all ++ robotos ++ bots).distinct)
        }
    })

    def factionName(f : F) = f match {
        case f : Faction => f.name
        case p : Seat => p.name
    }
    def nameWinner(f : W) = f.name

    Debug.stats = true

    // NORT_UPGRADES=1: clan upgrades start in the decks, to test their effects
    Debug.upgradesInDeck = sys.env.get("NORT_UPGRADES").has("1")

    // NORT_MXP=n: Military paths MXP gains times n, to reach levels 2 and 3
    Debug.mxpTimes = sys.env.get("NORT_MXP")./(_.toInt).|(1)
    // NORT_FAME_GOAL=n: Alternative fame gains wins at n fame, to test the win
    Debug.fameGoal = sys.env.get("NORT_FAME_GOAL")./(_.toInt).|(120)
    Debug.fameUpgradeDiv = sys.env.get("NORT_FAMEUP_DIV")./(_.toInt).|(1)
    // NORT_FAME_YEARS=n: with Alternative fame gains, at most n years past the last before the game is scored as usual
    Debug.fameExtraYears = sys.env.get("NORT_FAME_YEARS")./(_.toInt).|(4)

    def winners(a : Action)(implicit g : G) = a @@ {
        case GameOverWonAction(_, l, _) => l
    }

    def winnersFromFaction(f : F)(implicit g : G) = {
        // NORT_JESTS=1: the events Ratatoskr's jests would mock (nort/jests.scala)
        if (sys.env.get("NORT_JESTS").has("1") && f == g.factions.head) g.jests.foreach(j => println("JEST " + j))
        // Fame tokens with no source noted (FactionState.addFame), which the end screen's table shows as "Other"
        g.factions.foreach { c =>
            val untracked = g.states(c).fame - g.fameFrom.filter(_._1._1 == c).values.sum
            if (untracked != 0)
                println("FAME UNTRACKED " + c.name + " " + untracked)
        }

        // NORT_UNVALUED=1: after each game, the actions so far the Hard bot left to the Easy bot's valuation (by class)
        if (sys.env.get("NORT_UNVALUED").has("1"))
            println("UNVALUED " + HardEvaluation.unvalued.toList.sortBy(-_._2)./{ case (k, n) => k + " " + n }.mkString(", "))

        if (hard(g, f) && sys.env.get("NORT_HARD").has("1"))
            println("HARD WON " + factionName(f) + " in a " + g.setup.num + "-player game")
        val c = g.ptf.get(f).|(f.asInstanceOf[Faction])
        if (g.robotos(c))
            println("ROBOTOS WON " + c.name + " in a " + g.setup.num + "-player game")
        $(c)
    }

    def serializer = nort.Serialize
    def start = StartAction(version)
    def times = sys.env.get("NORT_TIMES")./(_.toInt).|(5)

    // Five- and six-player ten-year games with creatures take more than the default 4000 steps
    override val limit = 12000
}
