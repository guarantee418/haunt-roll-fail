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

// Plays bot games, records the actions the way the browser journal does, and
// checks that rebuilding the game from a prefix of them (what undo does, via
// performVoid) gives the same state as the live game at that point.
object ReplayCheck {
    var marsh = false
    // "mountain": the Mountain map (its rubble paths) with the Twilight Council, to check Clear Path in its Evening
    var mountain = false
    var lckd = false
    // "nolm": the Mountain map with No Landmarks in place of Map Default (with "birdsong", the Birdsong Tower takes the Tower's place)
    var noLandmarks = false
    var exiles = false
    var oldFrogs = false
    // "hire:Forest Patrol,Street Band" (names or short codes): every game gets those hirelings
    var hire : $[Hireling] = $
    // "oldhire": without HirelingsByTheCard, as games started before it play
    var oldHire = false
    // "squires": the Squires and Disciples deck instead of the mixed one
    var squires = false
    // "franken": the Frankendeck instead of the mixed one; "dusk": the Dawn and Dusk deck
    var franken = false
    var dark = false
    var upstartsDeck = false
    var upstartsAll = false
    var sorceryDeck = false
    var sorceryAll = false
    // "capitalists": the Capitalists and Anarchists deck
    var capitalists = false
    var capitalistsAll = false
    var kdTunnels = false
    // "laborers": Charm Offensive and the three Laborers dealt crafted at the first Evening, counting the start of Evening order (StartOfEveningOrder)
    var laborers = false
    var doomedVB = false
    // "doomedcap": the Doomed Expansion's Knave Captains, picked whenever dealt, their choices taken whenever offered
    var doomedCap = false
    // "turnover": the Turnlings rule (Turn Over Hirelings); "turn": the Turnlings' choices taken whenever offered (hire:TMM,... names them)
    var turnOver = false
    // "castles", "fifth": the Legends Scenarios' Castles & Catacombs or The Fifth Ruin; "ring:<rule>", "capture:<rule>" pick the Ring's rules
    // (by their object names); "rituals", "hunt": Dark Rituals or Hunt the Legend, "monster:<PickName>" the Dark Rituals monster;
    // "legend": the scenarios' choices taken half of the times they are offered
    var legends = $[Meta.O]()
    var legendPicks = false
    var turnPicks = false
    var effectPicks = false
    var dusk = false
    var effectsAll = false
    // "countall": count every kind of recorded action, to see which choices the bots took
    var countAll = false
    var duskAll = false
    // "action": with the Action! Deck Booster (pool "six" or "seven" for more players)
    var action = false
    // "async": Forced Async Mode; "choosehits": with Players Choose Hits too
    var async = false
    var chooseHits = false
    // "offline": the Hits and Ambushes section with Off Turn Field Hospitals, Bluff Mode off; "preset": Off Turn Hits Preset too
    // (bot games with the preset order, like "async", run out of memory, as on main before the section)
    var offline = false
    var preset = false
    // "ldrf": every menu of Riverfolk services buys a service when it can
    var buyServices = false
    // "cctc": the Corvids with the Twilight Council, and every menu offering an exposure exposes, at a Governing assembly when it can
    var exposeAll = false

    // "draft": the five-card draft (CardDraftFive), with the starting hands drawn before the factions set up
    var draft = false

    // "urban" or "legendsmap": the Doomed Expansion's Urban Legends maps, "deepwoods" or "wastelands" the Outsiders Expansion's maps,
    // with All Random clearings and the map's own landmarks
    var fanMap : |[Meta.O] = None
    // "settling" or "water": with "deepwoods" or "wastelands", the map's own rules (DeepWoodsSettling, WastelandsWater)
    var mapRules : $[Meta.O] = $
    // "adset": Advanced Setup, seats drafting from the pool (one faction more than the seats)
    var adset = false
    // "tournament": with "adset", the tournament draft (TournamentDraft): no map or deck, picked by the first seats in the game
    var tournament = false
    // "mtbirdsong": with "mountain", the Landmarks choice Map Default, or Birdsong Tower on Mountain (MountainBirdsongTower)
    var mtBirdsong = false

    def players(seating : $[Faction]) : $[Player] = adset.?(1.to(seating.num - 1).$./(n => PlayerN(n) : Player)).|(seating)

    def baseOptions(seating : $[Faction]) : $[Meta.O] = mountain.?($[Meta.O](
        MountainMap, NoClustersClearings, SetupTypeCorners, MixedDeck, AdSetBuffOn, NoHirelings,
        MapDefaultLandmarks, SeatingGiven, FactionSeatingGiven, SetupOrderPriority, CardDraftStandard,
    )).|(marsh.?($[Meta.O](
        MarshMap, AllRandomClearings, SetupTypeCorners, MixedDeck, AdSetBuffOn, NoHirelings,
        MouseholdLandmark, FoxburrowLandmark, RabbittownLandmark, SeatingGiven, FactionSeatingGiven, SetupOrderPriority, CardDraftStandard,
    )).|($[Meta.O](
        AutumnMap, DefaultClearings, SetupTypeCorners, MixedDeck, AdSetBuffOn, NoHirelings,
        FerryLandmark, LostCityLandmark, SeatingGiven, FactionSeatingGiven, SetupOrderPriority, CardDraftStandard,
    ))).map(o => (noLandmarks && o == MapDefaultLandmarks).?[Meta.O](NoLandmarks).|(o)).map(o => (mtBirdsong && o == MapDefaultLandmarks).?[Meta.O](MountainBirdsongTower).|(o)).flatMap(o => fanMap match {
        case Some(m) => o match {
            case AutumnMap => $(m)
            case DefaultClearings => $(AllRandomClearings)
            case FerryLandmark => $(MapDefaultLandmarks)
            case LostCityLandmark => $()
            case o => $(o)
        }
        case None => $(o)
    }).map(o => adset.?(o @@ {
        case SetupTypeCorners => SetupTypeHomelands
        case SeatingGiven => SeatingRandom
        case FactionSeatingGiven => FactionSeatingRandom
        case SetupOrderPriority => SetupOrderReverse
        case CardDraftStandard => CardDraftFive
        case o => o
    }).|(o)).map(o => (draft && o == CardDraftStandard).?[Meta.O](CardDraftFive).|(o)).map(o => (exiles && o == MixedDeck).?[Meta.O](ExilesDeck).|(o)).map(o => (squires && o == MixedDeck).?[Meta.O](SquiresDeck).|(o)).map(o => (franken && o == MixedDeck).?[Meta.O](FrankenDeck).|(o)).map(o => (dusk && o == MixedDeck).?[Meta.O](DuskDeck).|(o)).map(o => (dark && o == MixedDeck).?[Meta.O](DarkDeck).|(o)).map(o => (upstartsDeck && o == MixedDeck).?[Meta.O](UpstartsDeck).|(o)).map(o => (sorceryDeck && o == MixedDeck).?[Meta.O](SorceryDeck).|(o)).map(o => (capitalists && o == MixedDeck).?[Meta.O](CapitalistsDeck).|(o)) ++ sorceryAll.$(SorceryTestDeal) ++ capitalistsAll.$(CapitalistsTestDeal) ++ duskAll.$(DuskTestDeal) ++ effectsAll.$(EffectsTestDeal) ++ kdTunnels.$(KnavesTunnelsTestDeal) ++ laborers.$(LaborersTestDeal) ++ upstartsAll.$(UpstartsTestDeal).map(o => (hire.any && o == NoHirelings).?[Meta.O](SelectedHirelings).|(o)) ++ hire.any.??($(HirelingHirelingClash, FactionHirelingClash) ++ oldHire.not.$(HirelingsByTheCard) ++ hire./(IncludeHireling)) ++ exiles.$(ErrataCoffinMakers) ++ oldFrogs.not.??($[Meta.O](RulesVersion.latest, OutragePeekNeedsOk, KnavesCaptainsInDraft)) ++ (async || chooseHits).??($[Meta.O](AutoHitsAssignmentMode, AutoAmbushSkippingMode, ForcedAsyncMode)) ++ chooseHits.$(ForcedAsyncChooseHits) ++ offline.??($[Meta.O](HitsAndAmbushesSetup, OffTurnFieldHospitals)) ++ preset.$(OffTurnHitsPreset) ++ action.$(ActionBooster) ++ doomedVB.$(DoomedVagabonds, RandomCharacter) ++ doomedCap.$(DoomedCaptains) ++ turnOver.$(TurnOverHirelings) ++ legends ++ mapRules ++ adset.??($(InsurgentLockOn, RandomCharacter)) ++ seating./(IncludeFaction)

    def options(seating : $[Faction]) : $[Meta.O] = tournament.?(baseOptions(seating).notOf[MapOption].notOf[DeckOption].notOf[ClearingsOption] :+ TournamentDraft).|(baseOptions(seating))

    def privateMap(o : AnyRef, suffix : String) : Map[Any, Any] = {
        val f = o.getClass.getDeclaredFields.filter(_.getName.endsWith(suffix)).head
        f.setAccessible(true)
        f.get(o).asInstanceOf[Map[Any, Any]]
    }

    def fingerprint(g : Game) : String = {
        // empty regions are left out: the Dawn and Dusk cards' regions (game.dawn, noon, dusk) are lazy vals, registered when first
        // looked at, which a live game (its bots) does and a rebuilt one may not
        val keys : $[(Faction, Region)] = g.pieces.keys.filter(k => g.pieces.get(k).nonEmpty)
        val p = keys.map((k : (Faction, Region)) => k.toString + " = " + g.pieces.get(k)./(_.toString).sorted.mkString(",")).sorted
        val c = privateMap(g.cards, "l2e").toList./{ case (k, v) => k.toString + " = " + v.asInstanceOf[$[Any]]./(_.toString).mkString(",") }.sorted
        val v = g.states.toList./{ case (f, s) => f.toString + " vp " + s.vp }.sorted
        def fields(o : AnyRef) : $[String] = {
            var cl : Class[_] = o.getClass
            var r = $[String]()
            while (cl != null && cl.getName.startsWith("root")) {
                cl.getDeclaredFields.foreach { fd =>
                    // TraderPlayer.current is the Riverfolk's chosen currency: menu state only (it orders the payment
                    // choices), set by soft actions that replays skip; the funds each move spends are in the move itself
                    if (java.lang.reflect.Modifier.isStatic(fd.getModifiers).not && (cl.getSimpleName == "TraderPlayer" && fd.getName == "current").not) {
                        fd.setAccessible(true)
                        val x = fd.get(o)
                        x match {
                            case _ : Int | _ : Boolean | _ : Option[_] | _ : List[_] | _ : String => r :+= cl.getSimpleName + "." + fd.getName + " = " + x.toString.replaceAll("@[0-9a-f]+", "").take(300)
                            case _ =>
                        }
                    }
                }
                cl = cl.getSuperclass
            }
            r
        }
        val st = g.states.toList.sortBy(_._1.toString)./~{ case (f, s) => fields(s.asInstanceOf[AnyRef])./(f.toString + " " + _) }
        (p ++ c ++ v ++ st :+ ("repeat = " + g.repeat)).mkString("\n")
    }

    def show(c : Continue) : String = show0(c).replaceAll("Lambda[^,) ]*", "Lambda").replaceAll("@[0-9a-f]+", "")

    def show0(c : Continue) : String = c match {
        case Log(_, _, c) => show0(c)
        case DelayedContinue(_, c) => show0(c)
        // the Riverfolk's Daylight menu depends on its chosen currency (see TraderPlayer.current in fingerprint): compare
        // the fund groups and the kinds of choice offered, not the currency picked, the funds each choice would spend or
        // whether that currency can pay for it
        case Ask(f, l) if l.exists(_.unwrap.is[TraderCurrencyAction]) => "Ask(" + f + ", Riverfolk Daylight, funds " + l./(_.unwrap).of[TraderCurrencyAction]./(_.ll).mkString + ", " + l./{
            case u : Unavailable => u.action.unwrap
            case a => a.unwrap
        }./(_.getClass.getSimpleName).mkString(" | ") + ")"
        case Ask(f, l) => "Ask(" + f + ", " + l./(_.unwrap.toString).mkString(" | ") + ")"
        case MultiAsk(l, _) => "MultiAsk(" + l./(show0).mkString(" || ") + ")"
        case c => c.toString.takeWhile(_ != '(')
    }

    // Follows the continues the browser performs without recording (forced and
    // soft actions) until it reaches one whose answer gets recorded
    def settle(g : Game, start : Continue) : Continue = {
        var c = start
        while (c match {
            case Log(_, _, x) => c = x; true
            case DelayedContinue(_, x) => c = x; true
            case Force(a) => c = g.performContinue(|(g.continue), a, false).nest; true
            case Then(a) if a.isSoft => c = g.performContinue(|(g.continue), a, false).nest; true
            case Ask(_, $(a)) if a.isSoft => c = g.performContinue(|(g.continue), a, false).nest; true
            case _ => false
        }) {}
        c
    }

    def rebuild(seating : $[Faction], recorded : $[ExternalAction]) : (Game, Continue) = {
        val g = new Game(players(seating), seating, options(seating))
        g.logging = false
        recorded.dropRight(1).foreach(g.performVoid)
        val c = settle(g, g.performContinue(|(g.continue), recorded.last, false).nest)
        (g, c)
    }

    // "cctc": what goes wrong when the exposure a is made right at an enemy Council's Governing assembly, or None
    def governedProbe(seating : $[Faction], recorded : $[ExternalAction], a : UserAction) : |[String] = a.unwrap match {
        case PrepareDiscardCardsAction(f, $(d), ExposeAction(_, e, c, p, _)) =>
            val (g, _) = rebuild(seating, recorded)
            implicit val game : Game = g
            val t = factions.of[Council].single.get
            if (t == f || t.reserve.has(GoverningAssembly).not)
                return None
            t.reserve --> GoverningAssembly --> c
            e.secret += c -> p
            val vp = f.vp
            settle(g, g.performContinue(|(g.continue), a, false).nest) match {
                case _ if e.secret.get(c).has(p).not => |("plot removed in " + c)
                case _ if f.vp != vp => |("scored " + (f.vp - vp))
                case _ if f.hand.has(d).not => |("card not back in hand")
                case Ask(_, l) if l.exists(_.unwrap match { case ExposeMainAction(_, _, k, _) => k.has(c); case _ => false }) => |("offered again in " + c)
                case _ => None
            }
        case _ => None
    }

    def main(args : Array[String]) {
        val games = args.lift(0)./(_.toInt).|(6)
        marsh = args.exists(_.startsWith("marsh"))
        mountain = args.exists(_.startsWith("mountain"))
        lckd = args.contains("lckd")
        noLandmarks = args.contains("nolm")
        exiles = args.contains("exiles")
        squires = args.contains("squires")
        franken = args.contains("franken")
        dark = args.contains("dark")
        upstartsDeck = args.exists(_.startsWith("upstarts"))
        upstartsAll = args.contains("upstartsall")
        sorceryDeck = args.exists(_.startsWith("sorcery"))
        sorceryAll = args.contains("sorceryall")
        capitalists = args.exists(_.startsWith("capitalists"))
        capitalistsAll = args.contains("capitalistsall")
        // "kdtunnels": the Knaves start with Tunnels crafted (KnavesCaptainTunnels)
        kdTunnels = args.contains("kdtunnels")
        laborers = args.contains("laborers")
        doomedVB = args.contains("doomedvb")
        doomedCap = args.contains("doomedcap")
        turnOver = args.contains("turnover")
        turnPicks = args.contains("turn")
        effectPicks = args.contains("effectpicks")
        legendPicks = args.contains("legend")
        legends = args.contains("castles").$(CastlesAndCatacombs) ++ args.contains("fifth").$(TheFifthRuin) ++
            args.contains("rituals").$(DarkRituals) ++ args.contains("hunt").$(HuntTheLegend) ++
            args.find(_.startsWith("monster:"))./~(a => Meta.legendsOptions.%(_.toString == a.drop(8))) ++
            args.find(_.startsWith("ring:"))./~(a => Meta.legendsOptions.%(_.toString == a.drop(5))) ++
            args.find(_.startsWith("capture:"))./~(a => Meta.legendsOptions.%(_.toString == a.drop(8)))
        dusk = args.exists(_.startsWith("dusk"))
        duskAll = args.contains("duskall")
        effectsAll = args.contains("effectsall")
        countAll = args.contains("countall")
        action = args.contains("action")
        async = args.contains("async")
        chooseHits = args.contains("choosehits")
        offline = args.contains("offline") || args.contains("preset")
        preset = args.contains("preset")
        buyServices = args.lift(1).has("ldrf")
        exposeAll = args.lift(1).has("cctc")
        oldFrogs = args.contains("oldfrogs")
        draft = args.contains("draft")
        adset = args.contains("adset") || args.contains("tournament")
        tournament = args.contains("tournament")
        mtBirdsong = args.contains("mtbirdsong")
        fanMap = args.contains("urban").$(UrbanMap).++(args.contains("legendsmap").$(LegendsMap)).++(args.contains("deepwoods").$(DeepWoodsMap)).++(args.contains("wastelands").$(WastelandsMap)).++(args.find(_.startsWith("map:"))./~(a => Meta.options.%(_.toString == a.drop(4)))).headOption
        mapRules = args.contains("settling").$(DeepWoodsSettling) ++ args.contains("water").$(WastelandsWater)
        // "simplelm": the four Simple Landmarks (root/simple-landmarks.scala), beside the map's own landmarks
        mapRules ++= args.contains("simplelm").$(SimpleForgeLandmark, SimpleMarketLandmark, BirdsongTowerLandmark, RoyalTreeLandmark)
        // "birdsong": the Birdsong Tower alone, as the tournament games have it
        mapRules ++= (args.contains("birdsong") && args.contains("simplelm").not).$(BirdsongTowerLandmark)
        oldHire = args.contains("oldhire")
        hire = args.find(_.startsWith("hire:"))./~(_.drop(5).split(',').$./(n => (Meta.hirelings ++ Meta.turnlings).%(h => h.name == n || h.short == n || h.toString == n).single.|!("no hireling " + n)))
        val pool : $[$[Faction]] = args.lift(1)./(_ match {
            // two Vagabonds a game, for the Doomed Vagabonds ("doomedvb")
            case "vb" => $($(MC, ED, VB, NB), $(MC, WA, VB, LC), $(ED, VB, NB, UD))
            case "base" => $($(MC, ED, WA, VB), $(MC, ED, WA, LC), $(MC, ED, RF, UD))
            case "ld" => $($(MC, ED, WA, LDvE))
            // the Doomed Expansion's factions
            case "wg" => $($(MC, ED, WA, VB, WG), $(MC, ED, LC, RF, UD, WG), $(DU, WW, MC, ED, WG), $(KD, TC, LDvE, MC, WG))
            case "du" => $($(MC, ED, WA, DU), $(DU, ED, LC, VB), $(MC, DU, RF, UD), $(DU, KD, TC, LDvE))
            // the Doomed Expansion's Re-Imaginings
            case "ee" => $($(EE, MC, WA, VB), $(EE, MC, LC, RF), $(EE, DM, UD, KD))
            case "dm" => $($(DM, ED, WA, VB), $(DM, ED, LC, RF), $(DM, EE, UD, KD))
            case "dv" => $($(MC, ED, WA, DV), $(MC, ED, LC, RF, DV), $(DM, EE, UD, DV))
            case "nw" => $($(MC, ED, WA, NW), $(MC, ED, LC, NW), $(DM, EE, NW, UD))
            case "ww" => $($(MC, ED, WA, WW), $(MC, WW, LC, VB), $(ED, WW, RF, UD), $(WW, KD, TC, LDvE))
            // the Outsiders Expansion's factions
            case "bp" => $($(MC, ED, WA, BP), $(MC, BP, LC, VB), $(ED, BP, RF, UD), $(BP, KD, TC, LDvE))
            case "aa" => $($(MC, ED, WA, AA), $(MC, AA, LC, VB), $(ED, AA, RF, UD), $(AA, KD, TC, BP), $(AA, CC, KI, UDC))
            case "udc" => $($(MC, ED, WA, UDC), $(MC, UDC, LC, VB), $(ED, UDC, RF, UD), $(UDC, KD, TC, BP), $(UDC, CC, KI, NX))
            case "nx" => $($(MC, ED, WA, NX), $(MC, NX, LC, VB), $(ED, NX, RF, UD), $(NX, KD, TC, BP), $(NX, CC, KI, OMT))
            case "omt" => $($(MC, ED, WA, OMT), $(MC, OMT, LC, VB), $(ED, OMT, RF, UD), $(OMT, KD, TC, TW), $(OMT, CC, KI, BP))
            case "tw" => $($(MC, ED, WA, TW), $(MC, TW, LC, VB), $(ED, TW, RF, UD), $(TW, KD, TC, OF), $(TW, CC, KI, BP))
            case "of" => $($(MC, ED, WA, OF), $(MC, OF, LC, VB), $(ED, OF, RF, UD), $(OF, KD, TC, WM), $(OF, CC, KI, BP))
            case "wm" => $($(MC, ED, WA, WM), $(MC, WM, LC, VB), $(ED, WM, RF, UD), $(WM, KD, TC, BP), $(WM, CC, KI, VB))
            // "adset": the Doomed Expansion's factions in Advanced Setup pools
            case "doomed" => $($(MC, ED, WA, WW, DU, EE, RF), $(DM, ED, UD, DV, NW, LC), $(MC, WA, WG, DU, WW, RF, TC), $(EE, DM, NW, DV, KI, LH))
            case "dovearachnid" => $($(MC, ED, WA, UDC, AA, RF), $(UDC, AA, UD, VB, LC), $(MC, AA, KD, TC, UDC, CC))
            // "tournament": five official factions a game (no Vagabond), the flop of a four-seat tournament table
            case "official" => $($(MC, ED, WA, LC, RF), $(UD, CC, LH, KI, TC), $(KD, LDvE, MC, ED, UD), $(WA, RF, CC, KD, TC), $(LH, KI, LDvE, LC, ED))
            case "tc" => $($(MC, ED, WA, TC))
            case "kd" => $($(MC, ED, WA, KD))
            // "tckd": the Twilight Council with the Knaves, whose Captains a Banish moves last (BanishCaptainsLast)
            case "tckd" => $($(MC, ED, TC, KD), $(WA, TC, KD, LC))
            // "lckd": the Lizard Cult with the Knaves, whose Captains a Convert can't replace (CaptainsNotReplaced)
            case "lckd" => $($(MC, LC, KD, ED), $(WA, LC, KD, VB))
            case "ki" => $($(MC, KI, WA, TC))
            // "p2" ... "p8": random official factions, that many a game
            case n if n.startsWith("p") && n.drop(1).forall(_.isDigit) && n.length > 1 => 1.to(12).$./(_ => $[Faction](MC, ED, WA, VB, RF, LC, UD, CC, LH, KI, TC, KD, LDvE).shuffle.take(n.drop(1).toInt))
            case "ldkd" => $($(MC, ED, LDvE, KD), $(MC, WA, LDvE, KD))
            case "ldlc" => $($(MC, ED, LDvE, LC), $(MC, WA, LDvE, LC))
            case "ldtc" => $($(MC, ED, LDvE, TC), $(MC, WA, LDvE, TC))
            case "ldrf" => $($(MC, RF, LDvE, UD), $(MC, ED, RF, LDvE))
            case "cctc" => $($(MC, ED, CC, TC), $(MC, WA, CC, TC))
            case "six" => $($(MC, ED, WA, VB, RF, LC), $(MC, ED, WA, UD, CC, KD), $(MC, ED, WA, TC, LDvE, KI))
            case "seven" => $($(MC, ED, WA, VB, RF, LC, UD), $(MC, ED, WA, CC, KD, TC, LDvE))
            case "marsh5" => $($(MC, ED, WA, VB, LDvE), $(MC, ED, WA, KD, TC))
            case "mountain" => $($(MC, ED, WA, TC), $(MC, TC, KD, LDvE), $(ED, TC, WA, UD))
            case "marsh" => $($(MC, ED, WA, VB), $(MC, ED, WA, LDvE), $(MC, WA, KD, TC))
            // every official faction, for the Dawn and Dusk deck ("dusk")
            case "all" => $($(MC, ED, WA, VB), $(LC, RF, UD, CC), $(KI, LH, TC, KD), $(MC, LDvE, VB, ED), $(WA, RF, LH, KI), $(UD, CC, KD, LC))
        }).|($($(MC, WA, LDvE, KD), $(MC, ED, LDvE, KD), $(MC, WA, KD, TC), $(MC, WA, LDvE, TC)))
        var failures = 0
        // how often each hireling-related choice was recorded, to see that the bots used them
        var used = Map[String, Int]()
        val keys = $("SetupLandmark", "TournamentDeck", "TournamentMap", "TournamentLandmark", "ActionHammer", "ActionBag", "ActionTea", "ActionCoins", "ActionCrossbow", "ActionKey", "ActionSword", "ActionReplace", "ActionPay", "SecretScore", "CounterAmbush", "ExposeAction", "Hireling", "WarmSun", "Sunward", "CorvidSpies", "FlameBearers", "VaultKeepers", "FuriousProtector", "HighwayBandit", "PopularBand", "SunnyAdvocates", "BatMessengers", "RiverRoamers", "FrogTinkers", "Farmers", "Brigand", "ClearPath", "LizardEnvoys", "Bluebird", "FelinePhysicians", "MoleArtisians", "RatSmugglers", "ForestPatrol", "Patrol", "LastDynasty", "Uprising", "Exile", "Flotilla", "StreetBand", "BanditGangs", "Scouts", "SlyDog", "HighNoon", "BreakingDawn", "DuskAwakening", "Merchants", "Spoil", "ServiceOf", "MilitarySupplies", "Guard", "Hoarders", "NightTerrors", "Adventurers", "AnyCard", "FowlPlay", "WordsUndo", "WordsReroll", "Transmute", "Bloodlust", "DevotionHit", "Roulette", "Rapacious", "Swindle", "Infernal", "Cleansing", "Fury", "BloodGate", "Meat", "BearTrap", "BottomFeeder", "Knight", "Science", "Poison", "Dopple", "DarkMenu", "Infect", "BookOfNames", "Raging", "Inspire", "Hammertime", "Encouragement", "Grift", "Devour", "Scram", "BardMoved", "Blacksmith", "Zealot", "KnavesSwindle", "TurnOver", "Murderers", "Infected", "Spirits", "KnightTurnling", "GoldenPig", "RougeAgents", "Caravan", "Union", "Demand", "Coup", "Feeder", "Bugs", "CureAll", "Grunts", "Swine", "TurnPlace", "TurnMoveBattle", "Legends", "FifthRuin", "Rally", "Friendship", "Prince", "Merchandising", "Precious", "ReturnKing", "Schwartz", "Capture", "Filch", "Pickpockets", "TakeRuinItem", "Monster", "Roam", "Appease", "Slay", "Ritual", "Investigate", "HuntStack", "Bushblazer", "Mauler", "Wake", "Doom", "WG", "EE", "DM", "DV", "Settle", "Barren", "Water", "Surrender", "Seizure", "Menace", "DarkPassage", "Order", "TW", "OMT", "NXFire", "NXStench", "NXRoll", "NXSpill", "NXRearm", "NXRollout", "UDCRansom", "UDCBuild", "UDCCeasefire", "UDCDeclarePeace", "UDCEvacuate", "UDCRepatriate", "UDCExpedition", "UDCResupply", "UDCRescue", "AAConsume", "AAWeave", "AALay", "AACapture", "AAPhobia", "AABird", "AADiscard", "AATrap", "Prophecy", "Housing", "Boom", "Hawk", "Escort", "Medic", "Tagalong", "Coord", "Thief", "Commander", "Salt", "Peace", "Trail", "Salvage", "Baron", "Goon", "Garden", "Tower", "Hail", "Enchanted", "Mantra", "Foresight", "Misdirect", "Gifts", "Flight", "Scepter", "Visions", "Cauldron", "FireLightning", "RiverBeast", "Dispel", "Capitalists", "RoyalClaim", "StandAndDeliver", "Codebreakers", "BrutalTactics", "ConveneAll")

        0.until(games).foreach { gi =>
            val seating = pool(gi % pool.num).shuffle
            val game = new Game(players(seating), seating, options(seating))
            game.logging = false

            var recorded : $[ExternalAction] = $
            var snapshots : Map[Int, (String, String)] = Map()

            var dealtShown = false
            def record(a : Action) = a match {
                case a : ExternalAction if countAll && dealtShown.not && game.turn == 2 =>
                    dealtShown = true
                    seating.%(game.states.contains).foreach(f => +++("  dealt", f.name, game.states(f).effects./(_.toString).mkString(", ")))
                    recordAny(a)
                case a => recordAny(a)
            }
            def recordAny(a : Action) = a match {
                case a : ExternalAction =>
                    // every recorded action must write and parse back to itself, or saved games can't be loaded
                    val w = Serialize.write(a.unwrap)
                    val w2 = try { Serialize.write(Serialize.parseAction(w)) } catch { case e : Throwable => "ERROR " + e }
                    if (w2 != w) {
                        failures += 1
                        +++("  UNMATCHING WRITE/PARSE", w, "->", w2)
                    }
                    recorded :+= a
                    val n = a.unwrap.getClass.getSimpleName
                    if (keys.exists(n.contains) || countAll)
                        used += n -> (used.getOrElse(n, 0) + 1)
                    // "action": moves and battles paid with an Action! card, and ambushes cancelled with a Secret! card
                    "KnavesCommitAction[(]KD, *Knaves([A-Za-z]+), *[$A-Za-z]*[(]Teapot[)], *[$A-Za-z]*[(][)]".r.findAllMatchIn(w).map(_.group(1)).filter(_ != "Revel").foreach { a =>
                        used += ("Barkeep tea to " + a) -> (used.getOrElse("Barkeep tea to " + a, 0) + 1)
                    }
                    // the Sorcery deck's moves, by their transports and messages
                    $("TreeWalk", "FlightRiver", "SpellOfFlight", "MantraOfFrenzy", "EnchantedObjects", "GardenOfGlory").filter(w.contains).foreach { k =>
                        used += ("sorcery " + k) -> (used.getOrElse("sorcery " + k, 0) + 1)
                    }
                    if (w.contains("RedMenaceMsg"))
                        used += "Red Menace move" -> (used.getOrElse("Red Menace move", 0) + 1)
                    if (w.contains("TreatyHit"))
                        used += "treaty took a hit" -> (used.getOrElse("treaty took a hit", 0) + 1)
                    if (w.contains("ForestShortcut"))
                        used += "Forest Connections move" -> (used.getOrElse("Forest Connections move", 0) + 1)
                    if (w.contains("KnavesBardMovedAction"))
                        used += "Bard moved after Nab" -> (used.getOrElse("Bard moved after Nab", 0) + 1)
                    a.unwrap match {
                        case KnavesTakePrisonerAction(f, _, _, r, _) if game.states(f).asInstanceOf[KnavesPlayer].cagedNow.has(r) => used += "Berserker shared forest" -> (used.getOrElse("Berserker shared forest", 0) + 1)
                        case _ =>
                    }
                    if (w.contains("RagingStartAction"))
                        used += "battle with Raging" -> (used.getOrElse("battle with Raging", 0) + 1)
                    if (w.contains("ActionPayAction"))
                        used += "paid with an Action! card" -> (used.getOrElse("paid with an Action! card", 0) + 1)
                    a.unwrap match {
                        case BattleCounterAmbushAction(_, _, ActionCard(_, _, SecretCancel), _, _, _) => used += "Secret! counter-ambush" -> (used.getOrElse("Secret! counter-ambush", 0) + 1)
                        // "ldkd": the Knaves picking the order of their Nab move and the Fears it set off (NabFearsOrder)
                        case _ : KnavesNabFearsFirstAction => used += "Nab: Fears first" -> (used.getOrElse("Nab: Fears first", 0) + 1)
                        case _ : KnavesNabMoveFirstAction => used += "Nab: move first" -> (used.getOrElse("Nab: move first", 0) + 1)
                        case _ : InvasiveEEELaborersStartAction => used += "Laborers started" -> (used.getOrElse("Laborers started", 0) + 1)
                        case CharmOffensiveAction(f, _, _) if { implicit val g = game ; factions.of[InvasiveEEE].%(game.states.contains).exists(e => e.laborers.has(game.turn).not && InvasiveEEEExpansion.laborersAssets(f, e).any) } => used += "Charm Offensive before Laborers" -> (used.getOrElse("Charm Offensive before Laborers", 0) + 1)
                        case KnavesChooseCaptainAction(_, k) if doomedCap => used += ("captain " + k.name) -> (used.getOrElse("captain " + k.name, 0) + 1)
                        case CharacterRandomAction(_, c) if doomedVB => used += ("character " + c.name) -> (used.getOrElse("character " + c.name, 0) + 1)
                        case CharactersCombinationAction(t) if doomedVB => t.take(seating.of[Hero].num).foreach(c => used += ("character " + c.name) -> (used.getOrElse("character " + c.name, 0) + 1))
                        case _ =>
                    }
                case a => throw new Error("not external " + a)
            }

            var next : Action = StartAction(root.version)
            record(next)
            var steps = 0
            var over = false
            var handsChecked = false

            try {
                while (over.not && steps < 6000) {
                    steps += 1
                    val before = recorded.num
                    var c = settle(game, game.performContinue(|(game.continue), next, true).nest)
                    if (snapshots.contains(recorded.num).not)
                        snapshots += recorded.num -> (fingerprint(game), show(c))

                    var chosen : |[Action] = None
                    while (chosen.none && over.not) c match {
                        case ErrorContinue(e, m) => throw new Error("error continue " + m, e)
                        case Log(_, _, x) => c = x
                        case DelayedContinue(_, x) => c = x
                        case Force(a) => chosen = |(a)
                        case Milestone(_, a) => chosen = |(a.wrap); record(a.wrap)
                        case Then(a) => chosen = |(a); if (a.isSoft.not) record(a.wrap)
                        case Roll(d, r, _) => val a = r(d./(_.roll())); chosen = |(a); record(a)
                        case Roll2(d1, d2, r, _) => val a = r(d1./(_.roll()), d2./(_.roll())); chosen = |(a); record(a)
                        case Shuffle(l, s, _) => val a = s(l.shuffle); chosen = |(a); record(a)
                        case Shuffle2(l1, l2, s, _) => val a = s(l1.shuffle, l2.shuffle); chosen = |(a); record(a)
                        case ShuffleUntil(l, cond, s, _) => var r = l.shuffle; while (!cond(r)) r = l.shuffle; val a = s(r); chosen = |(a); record(a)
                        case ShuffleTake(l, n, s, _) => val a = s(l.shuffle.take(n)); chosen = |(a); record(a)
                        case Random(l, x, _) => val a = x(l.shuffle(0)); chosen = |(a); record(a)
                        case GameOver(_, _, _) => over = true
                        case MultiAsk(l, _) => c = l.shuffle.head
                        // "adset": a seat's draft choices, picked at random
                        case Ask(p : PlayerN, l) =>
                            // once the seat has its faction, that faction's bot; before, a random draft pick
                            val a = game.ptf.get(p)./(f => if (l.num == 1) l(0) else new BotXX(f).ask(l, 0)(game).immediate).|(l./~(x => x.unwrap match {
                                case _ : HiddenChoice => $
                                case h : HalfExplode => h.expand(None)
                                case _ if x.is[Choice] && x.is[Info].not => $(x)
                                case _ => $
                            }).shuffle.head)
                            chosen = |(a)
                            if (a.isSoft.not && a.is[DontRecord].not) record(a)
                        case Ask(f : Faction, l) =>
                            // "lckd": CaptainsNotReplaced, a Convert or Propaganda Bureau never offers a Knaves Captain (older games still
                            // do); the bots pick inside those menus themselves, so each one offered is opened on a rebuilt copy of the game
                            if (lckd) l.foreach(x => x.unwrap match {
                                case m @ (_ : FanaticConvertMainAction | _ : PropagandaBureauMainAction) =>
                                    val (g, _) = rebuild(seating, recorded)
                                    settle(g, g.performContinue(None, m, false).nest) match {
                                        case Ask(_, l2) => l2.foreach(_.unwrap match {
                                            case FanaticConvertAction(_, _, _, _, p) => val k = "Convert " + (if (p.is[KnavesCaptain]) "a Captain" else "another warrior") + " offered"; used += k -> (used.getOrElse(k, 0) + 1)
                                                if (p.is[KnavesCaptain] && KnavesExpansion.replaceable(p)(g).not) throw new Error("Convert offered a Knaves Captain")
                                            case PropagandaBureauSelectAction(_, _, _, p, _) => val k = "Propaganda Bureau " + (if (p.is[KnavesCaptain]) "a Captain" else "another warrior") + " offered"; used += k -> (used.getOrElse(k, 0) + 1)
                                                if (p.is[KnavesCaptain] && KnavesExpansion.replaceable(p)(g).not) throw new Error("Propaganda Bureau offered a Knaves Captain")
                                            case _ =>
                                        })
                                        case _ =>
                                    }
                                case _ =>
                            })
                            // a Riverfolk services payment must stay a lone button the runner takes, with no Negotiations beside it
                            if (l.exists(_.unwrap.is[PayGiveWarriorsAction]) && l.exists(_.unwrap.is[InvasiveEEENegotiateMainAction]))
                                throw new Error("Negotiations offered while paying for services")
                            if (l.exists(_.unwrap.is[PayGiveWarriorsAction]))
                                used += "PayGiveWarriors" -> (used.getOrElse("PayGiveWarriors", 0) + 1)
                            // "ldrf": a menu of Riverfolk services buys a service whenever it can, so the payment is played
                            val buy = buyServices.??(l./~(_.unwrap match {
                                case x : HalfExplode => x.expand(None)
                                case _ => $
                            }).%(_.unwrap match {
                                case BuyServicesAction(_, _, o) => o.exists(_.purchase.is[Service])
                                case _ => false
                            }).shuffle.take(1))
                            // "cctc": take an exposure whenever one is offered, preferring a Governing assembly, and pay its card
                            val expose = exposeAll.??(l.shuffle.%(_.is[Choice]).%(_.unwrap match {
                                case _ : ExposeMainAction | _ : ExposePlotAction => true
                                case _ : ExposeClearingAction => true
                                case PrepareDiscardCardsAction(_, _, _ : ExposeAction) => true
                                case _ => false
                            }).sortBy(_.unwrap match {
                                case ExposeClearingAction(e, _, c, _) => Council.governs(e, c)(game).?(0).|(1)
                                case _ => 0
                            }).take(1))
                            expose.foreach(_.unwrap match {
                                case PrepareDiscardCardsAction(_, _, ExposeAction(e, _, c, _, _)) =>
                                    used += "Exposure" -> (used.getOrElse("Exposure", 0) + 1)
                                    if (Council.governs(e, c)(game))
                                        used += "Exposure at a Governing assembly" -> (used.getOrElse("Exposure at a Governing assembly", 0) + 1)
                                    // on a rebuilt copy, put a Governing assembly there and make the guess right: the plot must stay,
                                    // nothing be scored, the card come back, and no exposure be offered there again this turn
                                    governedProbe(seating, recorded, expose(0)).foreach { m => failures += 1; +++("  GOVERNED EXPOSURE", m) }
                                    used += "Governed exposure probe" -> (used.getOrElse("Governed exposure probe", 0) + 1)
                                case _ =>
                            })
                            // "action": the Secret! cards are kept for scoring and cancelling, not spent to draw
                            def keep(l : $[UserAction]) = l.%(_.unwrap match {
                                case ActionCardMainAction(_, _, d) if action && d.secret => false
                                case _ => true
                            }).some.|(l)
                            // "action": score with a Secret! card and cancel ambushes with the other whenever offered
                            val act = action.??(l.%(_.unwrap match {
                                case _ : SecretScoreAction => true
                                case BattleCounterAmbushAction(_, _, ActionCard(_, _, SecretCancel), _, true, _) => true
                                case _ => false
                            }).take(1))
                            // "doomedvb": take a Doomed Vagabond's special action whenever it is offered, so each one is played
                            val doom = doomedVB.??(l.shuffle.%(_.is[Choice]).%(_.unwrap match {
                                case _ : RagingMainAction | _ : HammertimeMainAction | _ : EncouragementMainAction | _ : GriftMainAction | _ : DevourMainAction | _ : ScramMainAction => true
                                case _ => false
                            }).take(1))
                            val cap0 = doomedCap.??(l.shuffle.%(_.is[Choice]).%(_.unwrap match {
                                case KnavesTakePrisonerAction(f, _, _, r, _) => game.states(f).asInstanceOf[KnavesPlayer].cagedNow.has(r)
                                case KnavesItemAction(_, a, $(Teapot), $()) => a != KnavesRevel
                                case KnavesCommitAction(_, a, $(Teapot), $(), _) => a != KnavesRevel
                                case x => x.toString.contains("KnavesBardMovedAction")
                            }).take(1))
                            val cap = doomedCap.??(l.shuffle.%(_.is[Choice]).%(_.unwrap match {
                                case KnavesChooseCaptainAction(_, k) => Knaves.doomed.has(k)
                                case KnavesReadyAction(_, k) => Knaves.doomed.has(k)
                                case x : KnavesItemMainAction => game.states(x.self).asInstanceOf[KnavesPlayer].acting.exists(Knaves.doomed.has)
                                case x : KnavesItemAction => game.states(x.self).asInstanceOf[KnavesPlayer].acting.exists(Knaves.doomed.has)
                                case x : KnavesCommitAction => game.states(x.self).asInstanceOf[KnavesPlayer].acting.exists(Knaves.doomed.has)
                                case _ : KnavesSwindleAction | _ : KnavesBlacksmithAction | KnavesZealotAction(_, Some(_)) => true
                                case _ => false
                            }).take(1))
                            // "turn": a Turnling's choice, half of the times one is offered (a menu may be cancelled and offered again)
                            val turnKeys = $("Murderers", "Infected", "Spirits", "KnightTurnling", "GoldenPig", "RougeAgents", "Caravan", "Union", "Demand", "Coup", "Bugs", "CureAll", "Grunts", "Swine", "Feeder")
                            val turn = (turnPicks && scala.util.Random.nextBoolean()).??(l.shuffle.%(_.is[Choice]).%(x => turnKeys.exists(x.unwrap.getClass.getSimpleName.contains)).%(x => x.unwrap.getClass.getSimpleName.contains("Skip").not).take(1))
                            // "effectpicks": a crafted effect's own choice whenever one is offered, for the effects the bots never chose
                            // (2026-12-18, site review), with effectsall dealing them out at the start
                            val effectKeys = $("Sappers", "RoyalClaim", "StandAndDeliver", "TaxCollector", "CommandWarren", "Cobbler", "BetterBurrowBank", "ScoutingParty", "Codebreakers", "FalseOrders", "HiddenWarrens", "LeagueOfAdventurousMice", "Lookouts", "MiceInABush", "PropagandaBureau", "SilverTongue", "Tactician", "StandardBearer", "BoldLeadership", "SupplyTrain", "RaidingParty", "Informants", "BoatBuilders", "CorvidPlanners", "MasterEngravers", "MurineBrokers", "SoupKitchens")
                            val eff = effectPicks.??(l.shuffle.%(_.is[Choice]).%(_.is[Info].not).%(x => effectKeys.exists(k => x.unwrap.getClass.getSimpleName.startsWith(k) || x.unwrap.toString.take(160).contains(k))).%(x => x.unwrap.getClass.getSimpleName.contains("Skip").not && x.unwrap.getClass.getSimpleName.contains("Cancel").not && x.unwrap.getClass.getSimpleName.contains("Explode").not).take(1))
                            eff.foreach(x => used += ("effect " + effectKeys.find(k => x.unwrap.getClass.getSimpleName.startsWith(k) || x.unwrap.toString.take(160).contains(k)).get) -> (used.getOrElse("effect " + effectKeys.find(k => x.unwrap.getClass.getSimpleName.startsWith(k) || x.unwrap.toString.take(160).contains(k)).get, 0) + 1))
                            val legendKeys = $("RallyRound", "Friendship", "Prince", "Merchandising", "Precious", "ReturnKing", "Schwartz", "CaptureDeclare", "Pickpockets", "FilchMove", "Appease", "Slay", "Ritual", "Investigate", "Bushblazer", "Mauler")
                            val legend = (legendPicks && scala.util.Random.nextBoolean()).??(l.shuffle.%(_.is[Choice]).%(x => legendKeys.exists(x.unwrap.getClass.getSimpleName.contains)).take(1))
                            legend.foreach(x => used += ("offered " + x.unwrap.getClass.getSimpleName) -> (used.getOrElse("offered " + x.unwrap.getClass.getSimpleName, 0) + 1))
                            turn.foreach(x => used += ("offered " + x.unwrap.getClass.getSimpleName) -> (used.getOrElse("offered " + x.unwrap.getClass.getSimpleName, 0) + 1))
                            cap.foreach(x => used += ("offered " + x.unwrap.getClass.getSimpleName) -> (used.getOrElse("offered " + x.unwrap.getClass.getSimpleName, 0) + 1))
                            doom.foreach(x => used += ("offered " + x.unwrap.getClass.getSimpleName) -> (used.getOrElse("offered " + x.unwrap.getClass.getSimpleName, 0) + 1))
                            act.foreach(x => used += ("forced " + x.unwrap.getClass.getSimpleName) -> (used.getOrElse("forced " + x.unwrap.getClass.getSimpleName, 0) + 1))
                            // the Nab move or the Fears first (NabFearsOrder), at random; and a Knaves menu offering Nab takes it half the time
                            val nab = l.shuffle.%(_.is[Choice]).%(_.is[Info].not).%(_.unwrap match {
                                case _ : KnavesNabFearsFirstAction | _ : KnavesNabMoveFirstAction => true
                                case KnavesItemMainAction(_, KnavesNab, _) | KnavesItemAction(_, KnavesNab, _, _) => scala.util.Random.nextBoolean()
                                // "laborers": Laborers or Charm Offensive first, at random (StartOfEveningOrder)
                                case _ : InvasiveEEELaborersStartAction | _ : CharmOffensiveMainAction => laborers && l.exists(_.unwrap.is[InvasiveEEELaborersStartAction])
                                case _ => false
                            }).take(1)
                            l.foreach(x => x.unwrap match {
                                case KnavesItemMainAction(_, KnavesNab, _) | KnavesItemAction(_, KnavesNab, _, _) => used += "Nab offered" -> (used.getOrElse("Nab offered", 0) + 1)
                                case _ : KnavesNabMoveFirstAction => used += "Nab order asked" -> (used.getOrElse("Nab order asked", 0) + 1)
                                case _ =>
                            })
                            val a = if (nab.any) nab(0) else if (eff.any) eff(0) else if (act.any) act(0) else if (doom.any) doom(0) else if (cap0.any) cap0(0) else if (cap.any) cap(0) else if (turn.any) turn(0) else if (legend.any) legend(0) else if (expose.any) expose(0) else if (buy.any) buy(0) else if (l.num == 1) l(0) else new BotXX(f).ask(keep(l), 0)(game).immediate
                            chosen = |(a)
                            // KnavesCaptainTunnels: a Knaves move Tunnels made, and one that needed the Acting Captain's clearing
                            a.unwrap match {
                                case MoveListAction(k : Knaves, _, t, _, o, d, _, _) if t.has(TunnelRoads) =>
                                    used += "Knaves Tunnels move" -> (used.getOrElse("Knaves Tunnels move", 0) + 1)
                                    if ({ implicit val g : Game = game; k.at(o).has(Acclaim).not || k.at(d).has(Acclaim).not }) used += "Knaves Captain Tunnels move" -> (used.getOrElse("Knaves Captain Tunnels move", 0) + 1)
                                case _ =>
                            }
                            a match {
                                case _ if a.isSoft =>
                                case _ : DontRecord =>
                                case _ => record(a)
                            }
                        case x => throw new Error("unhandled continue " + x)
                    }

                    chosen.foreach(next = _)

                    // no starting hand may hold Lilypad Diaspora's Frog cards
                    if (handsChecked.not && oldFrogs.not && game.turn > 0) {
                        handsChecked = true
                        implicit val g : Game = game
                        game.factions.foreach { f =>
                            if (game.states.get(f).exists(_ => f.hand.exists(Deck.frogEEE.has)))
                                throw new Error(f.name + " began with a Frog card: " + f.hand.$)
                        }

                        // "draft": the Frog cards went in during the Diaspora's own setup, right after its starting clearing
                        if (draft && game.factions.of[InvasiveEEE].any) {
                            val names = recorded./(_.unwrap.getClass.getSimpleName)
                            val shuffled = names.indexOf("InvasiveEEEShuffleFrogCardsAction")
                            val placed = names.indexOf("InvasiveEEESetupClearingAction")
                            if (shuffled != placed + 1)
                                throw new Error("Frog cards shuffled in at " + shuffled + ", Diaspora set up at " + placed + ": " + names.take(shuffled + 2).drop(placed))
                        }
                    }
                }
            }
            catch {
                case e : Throwable =>
                    +++("game", gi, "live play failed:", e); e.getStackTrace.take(12).foreach(s => +++("   at", s.toString)); failures += 1
                    (recorded.num - 6).until(recorded.num).%(_ >= 0).foreach(i => +++("    recorded", i, ":", recorded(i).unwrap.toString.take(300)))
                    Option(e.getCause).foreach { c => +++("  cause:", c); c.getStackTrace.take(14).foreach(t => +++("     ", t)) }
            }

            +++("game", gi, seating./(_.name).mkString(", "), "-", recorded.num, "recorded actions", over.?("finished").|("stopped"))
            if (countAll)
                seating.%(game.states.contains).foreach(f => +++("  effects", f.name, game.states(f).effects./(_.toString).mkString(", ")))
            if (steps >= 6000)
                recorded.takeRight(30).foreach(a => +++("    last", a.unwrap))
            // "cctc": exposures a Council's Governors kept from removing a plot (GovernorsStopExposure)
            if (game.governedGuesses.any)
                used += "GovernedGuess" -> (used.getOrElse("GovernedGuess", 0) + game.governedGuesses.num)
            // the Court Crow's jests (root/jests.scala): how often each was noted, and a rebuilt game must note the same, numbered alike,
            // as every client numbers them by replaying the log
            game.jests.foreach(j => used += ("Jest " + j.split('/').head) -> (used.getOrElse("Jest " + j.split('/').head, 0) + 1))
            if (recorded.any) try {
                val (g2, _) = rebuild(seating, recorded)
                if (g2.jests != game.jests) {
                    failures += 1
                    +++("  JESTS DIFFER: live", game.jests.num, "rebuilt", g2.jests.num)
                    game.jests.zipAll(g2.jests, "-", "-").filter(x => x._1 != x._2).take(5).foreach { case (a, b) => +++("    live:", a, " rebuilt:", b) }
                }
            }
            catch { case e : Throwable => +++("  jests rebuild threw:", e) }

            var bad = 0
            val points = (if (args.lift(2).has("dense")) 1.until(math.min(recorded.num, 400)).$ else (1.until(recorded.num).by(math.max(1, recorded.num / 80)).$ :+ (recorded.num - 1))).distinct.%(snapshots.contains)
            points.foreach { k =>
                if (bad < 3) {
                    try {
                        val (g2, c2) = rebuild(seating, recorded.take(k))
                        val (fp, sc) = snapshots(k)
                        val fp2 = fingerprint(g2)
                        if (fp2 != fp || show(c2) != sc) {
                            bad += 1
                            failures += 1
                            +++("  MISMATCH after", k, "recorded actions")
                            (k - 4).until(k).%(_ >= 0).foreach(i => +++("    recorded", i, ":", recorded(i).unwrap.toString.take(300)))
                            fp.split("\n").toList.zipAll(fp2.split("\n").toList, "", "").filter(x => x._1 != x._2).take(8).foreach { case (a, b) => +++("    live:   ", a); +++("    rebuilt:", b) }
                            if (show(c2) != sc) { +++("    live continue:   ", sc.take(400)); +++("    rebuilt continue:", show(c2).take(400)) }
                        }
                    }
                    catch {
                        case e : Throwable =>
                            bad += 1
                            failures += 1
                            +++("  rebuild of first", k, "actions threw:", e)
                            e.getStackTrace.take(12).foreach(s => +++("     ", s))
                    }
                }
            }
        }

        used.toList.sortBy(_._1).foreach { case (n, k) => +++("  used", n, k) }

        +++("failures:", failures)
    }
}
