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

import hrf.canvas._
import hrf.voice._

import hrf.ui._
import hrf.ui.again._
import hrf.ui.sprites._

import hrf.elem._
import hrf.html._
import hrf.web._
import hrf.meta._
import hrf.options._

import root.elem._

import scala.collection.mutable

import org.scalajs.dom

import scalajs.js.timers.setTimeout


object UI extends BaseUI {
    // Characters with their own Vagabond meeple (vagabond-<id>.webp in faction/hero); others use the player's colored vagabond
    val vagabondMeeples = $("harrier", "ronin", "adventurer", "scoundrel", "arbiter", "vagrant", "ranger", "tinker", "thief")

    val mmeta = Meta

    def create(uir : ElementAttachmentPoint, arity : Int, options : $[mmeta.O], resources : Resources, title : String, callbacks : hrf.Callbacks) = new UI(uir, arity, options, resources, title, callbacks)
}

object UIAdset extends BaseUI {
    val mmeta = MetaAdset

    def create(uir : ElementAttachmentPoint, arity : Int, options : $[mmeta.O], resources : Resources, title : String, callbacks : hrf.Callbacks) = new UI(uir, arity, options, resources, title, callbacks)
}


class UI(val uir : ElementAttachmentPoint, seats : Int, options : $[Meta.O], val resources : Resources, title : String, callbacks : hrf.Callbacks) extends GUI {
    // the Clockwork bots seated beside the players in Advanced Setup (AdsetBotOption) get panels of their own
    val arity = seats + options.of[AdsetBotOption].num
    def factionElem(f : Player) = (currentGame != null).?(currentGame.ptf.get(f).|(f)).|(f) @@ {
        case f : Faction => f.name.styled(f).styled(styles.condensed, styles.italic)
        case PlayerN(n) => ("Player " ~ ("#" + n).hl).spn(styles.condensed)(styles.italic)
    }

    val statuses = 1.to(arity)./(i => newPane("status-" + i, Content, styles.status, styles.fstatus, ExternalStyle("hide-scrollbar")))
    val statusGame = newPane("status-game", Content, ExternalStyle("hide-scrollbar"))
    val mapSmall = newPane("map-small", Content)

    val overlayPane = newOuterPane("overlay", Content)
    overlayPane.invis()

    val replayPane = newPane("replay", Content.div(xlo.column)(xlo.fullheight), xstyles.pane.action)
    replayPane.invis()

    val replayAsker = new NewAsker(replayPane.attach.appendContainer(Content.div(xlo.flexhcenter)(xlo.fullwidth), resources), resources.images.get)

    var map = new CachedBitmap(mapSmall.attach.parent)

    mapSmall.replace(Div(Div(title, styles.title), xstyles.overlay), resources)

    // Everything worked out from the board, made again when the board changes: a tournament game (TournamentDraft) has its
    // map picked in the draft, after the page has been drawn (2026-11-20)
    val sprites = mutable.Map[String, Sprite]()

    def sprite(key : String) = sprites.getOrElseUpdate(key, {
        val image = resources.images.get(key)
        Sprite($(ImageRect(new RawImage(image), Rectangle(0, 0, image.width, image.height), 1.0)), $)
    })

    class BoardView(val board : Board) {
    lazy val mapid = board.id + ":"

    lazy val regions = new IndexedImageRegions[Region](new RawImage(resources.images.get(mapid + "map-regions")), 0, 0, game.board.clearings./(c => c -> XY(center(c)._1, center(c)._2)).toMap)

    lazy val pieces = new FitLayer[Region, Figure](regions, FitOptions(kX = 2))

    object layers {
        val background = new OrderedLayer
        background.add(sprite(mapid + "map"))(0, 0)

        val clearings = new OrderedLayer
        val rule = new OrderedLayer
    }


    lazy val scene = {
        val mp = resources.images.get(mapid + "map")

        val d = (board == AutumnBoard).?(0).|(12)

        new Scene($(layers.background, layers.clearings, layers.rule, pieces), mp.width, mp.height, Margins(d, d, d, d))
    }



    lazy val place = {
        val mplace = resources.images.get(mapid + "map-regions")
        val placeb = new Bitmap(mplace.width, mplace.height)
        placeb.context.drawImage(mplace, 0, 0)
        val placed = placeb.context.getImageData(0, 0, placeb.width, placeb.height).data
        Array.tabulate(placeb.width, placeb.height)((x, y) => placed((y * placeb.width + x) * 4) * 0x010000 + placed((y * placeb.width + x) * 4 + 1) * 0x0100 + placed((y * placeb.width + x) * 4 + 2))
    }

    lazy val findAnother = {
        val width = place.length
        val height = place(0).length

        (x : Int, y : Int) => {
            val p = place(x)(y)

            if (p == 0)
                throw new Error("0 at " + (x, y))

            var xx = 0
            var yy = 0

            do {
                xx = (width * math.random()).toInt
                yy = (height * math.random()).toInt
            }
            while (place(xx)(yy) != p)

            (xx, yy)
        }
    }

    lazy val mp = resources.images.get(mapid + "map")
    }

    var boardView : BoardView = null

    def view = {
        if (boardView == null || boardView.board != game.board) {
            boardView = new BoardView(game.board)
            deadmp = null
            oldPositions = $
            oldGates = $
            flagSpots.clear()
        }

        boardView
    }

    def mapid = view.mapid
    def regions = view.regions
    def pieces = view.pieces
    def layers = view.layers
    def scene = view.scene
    def place = view.place
    def findAnother = view.findAnother
    def mp = view.mp

    def sameRegion(x : Int, y : Int, xx : Int, yy : Int) = xx >= 0 && yy >= 0 && xx < place.length && yy < place(0).length && place(xx)(yy) == place(x)(y)

    // a region's centre on the map: the Legends Scenarios' space is in its forest
    def center(r : Region) : (Int, Int) = r match {
        case LegendSpace => game.legendForest./(f => game.board.forestLabel(f)).|((0, 0))
        case r => game.board.center(r)
    }

    // the regions pieces are drawn in
    def mapRegions : $[Region] = game.board.regions ++ game.legendForest.any.$(LegendSpace)

    case object FreeBuildingSlot extends Building
    case object Battle extends Token
    case object Placement extends Token
    case object Nuke extends Token

    case class DrawRect(key : String, x : Double, y : Double, width : Double, height : Double)

    def classicRelics = callbacks.settings.has(ClassicRelics)

    // A Ranked game's log offers no "Undo to here" past a die roll, a shuffle or a random pick (an OracleAction), nor past a
    // card drawn from the deck or a quest revealed (the deck, or the quests under the three face up, must still end with what
    // they held then; owner, 2026-11-29). Display only, so no game records change; Unranked games and games made before the
    // Ranking choice keep unlimited undo. The state after n actions is overrideGame while the log is rewound
    // A Ranked game's undo also stops at another person's move (2026-12-10); an Advanced Setup seat's moves are its faction's too
    override def undoOwnMovesOnly = currentGame.options.has(RankedGame)
    override def seatSelves(p : F) : $[Any] = $(p) ++ currentGame.ptf.get(p).$

    override def undoBlocked(n : Int, actions : $[ExternalAction]) : |[Elem] = {
        val now = currentGame

        if (now.options.has(RankedGame).not)
            None
        else
        if (actions.drop(n).exists(_.unwrap.is[OracleAction]))
            |("Ranked game: ".hl ~ "can't go back past a die roll or a shuffle")
        else
        if (overrideGame.exists(before => now.deck.$.endsWith(before.deck.$).not || now.quests.drop(3).endsWith(before.quests.drop(3)).not))
            |("Ranked game: ".hl ~ "can't go back past a card drawn or a quest revealed")
        else
            None
    }

    case class DrawItem(region : Region, faction : Faction, piece : Piece, x : Int, y : Int, scale : Double = 1.0) {
        val pr = faction.but(Neutral).?(_.style + "-")

        val forest = region.is[Forest]

        val icon : DrawRect = piece match {
            case FreeBuildingSlot => { DrawRect(mapid + "building-slot", -50, -50, 100, 100) }
            case Battle => { DrawRect("clearing-battle", -50, -50, 100, 100) }
            case Placement => { DrawRect("clearing-placement", -50, -50, 100, 100) }
            case Nuke => { DrawRect("clearing-nuke", -50, -50, 100, 100) }

            case Sawmill => { DrawRect(pr + "sawmill", -50, -50, 100, 100) }
            case Workshop => { DrawRect(pr + "workshop", -50, -50, 100, 100) }
            case Recruiter => { DrawRect(pr + "recruiter", -50, -50, 100, 100) }
            case Roost => { DrawRect(pr + "roost", -50, -50, 100, 100) }
            case Base(Fox) => { DrawRect(pr + "base-fox", -50, -50, 100, 100) }
            case Base(Rabbit) => { DrawRect(pr + "base-rabbit", -50, -50, 100, 100) }
            case Base(Mouse) => { DrawRect(pr + "base-mouse", -50, -50, 100, 100) }
            case Garden(Fox) => { DrawRect(pr + "garden-fox", -50, -50, 100, 100) }
            case Garden(Rabbit) => { DrawRect(pr + "garden-rabbit", -50, -50, 100, 100) }
            case Garden(Mouse) => { DrawRect(pr + "garden-mouse", -50, -50, 100, 100) }
            case Ruins(_) => { DrawRect("ruins", -50, -50, 100, 100) }
            case Citadel => { DrawRect(pr + "citadel", -50, -50, 100, 100) }
            case Market => { DrawRect(pr + "market", -50, -50, 100, 100) }

            case Tower => { DrawRect("tower", -49, -145, 97, 153) }
            case Ferry => { DrawRect("ferry", -74, -53, 145, 109) }
            case LostCity => { DrawRect("lost-city", -80, -101, 160, 106) }
            case Mousehold => { DrawRect("mousehold", -80, -98, 160, 102) }
            case Foxburrow => { DrawRect("foxburrow", -85, -98, 170, 102) }
            case Rabbittown => { DrawRect("rabbittown", -77, -98, 154, 102) }
            case SimpleForge => { DrawRect("simple-forge", -64, -91, 128, 91) }
            case SimpleMarket => { DrawRect("simple-market", -59, -91, 118, 91) }
            case BirdsongTower => { DrawRect(game.tower.any.?("birdsong-tower-inverted").|("tower"), -49, -145, 97, 153) }
            case RoyalTree => { DrawRect("royal-tree", -53, -100, 105, 100) }

            case Wood => { DrawRect(pr + "wood", -45, -45, 90, 90) }
            case Sympathy => { DrawRect(pr + "sympathy", -45, -45, 90, 90) }
            case TradePost(Fox) => { DrawRect(pr + "trade-post-fox", -45, -45, 90, 90) }
            case TradePost(Rabbit) => { DrawRect(pr + "trade-post-rabbit", -45, -45, 90, 90) }
            case TradePost(Mouse) => { DrawRect(pr + "trade-post-mouse", -45, -45, 90, 90) }
            case Tunnel => { DrawRect(pr + "tunnel", -45, -45, 90, 90) }
            case Catapult => { DrawRect(pr + "catapult", -45, -45, 90, 90) }

            case HiddenPlot => { DrawRect(pr + "plot", -45, -45, 90, 90) }
            case Bomb => { DrawRect(pr + "bomb", -45, -45, 90, 90) }
            case Snare => { DrawRect(pr + "snare", -45, -45, 90, 90) }
            case Extortion => { DrawRect(pr + "extortion", -45, -45, 90, 90) }
            case Raid => { DrawRect(pr + "raid", -45, -45, 90, 90) }
            case Diversion => { DrawRect(pr + "diversion", -45, -45, 90, 90) }

            case Mob => { DrawRect(pr + "mob", -45, -45, 90, 90) }
            case Stronghold => { DrawRect(pr + "stronghold", -50, -50, 100, 100) }

            case Caravan => { DrawRect(pr + "caravan", -45, -45, 90, 90) }
            case Station => { DrawRect(pr + "station", -50, -50, 100, 100) }
            // the Relics setting: the board tokens (Classic) or the high-contrast map tokens
            case OldTablet if classicRelics => { DrawRect(pr + "tablet" + forest.??("-hidden"), -45, -45, 90, 90) }
            case OldJewel if classicRelics => { DrawRect(pr + "jewel" + forest.??("-hidden"), -45, -45, 90, 90) }
            case OldIdol if classicRelics => { DrawRect(pr + "idol" + forest.??("-hidden"), -45, -45, 90, 90) }
            case Relic(r, value) if classicRelics => { DrawRect(pr + r + "-" + value.toString, -45, -45, 90, 90) }
            case HiddenRelic(r) if classicRelics => { DrawRect(pr + r + "-" + "hidden", -45, -45, 90, 90) }

            case OldTablet if forest => { DrawRect(pr + "tablet-hidden-map", -60, -60, 120, 120) }
            case OldTablet => { DrawRect(pr + "tablet-map", -60, -60, 120, 120) }
            case OldJewel if forest => { DrawRect(pr + "jewel-hidden-map", -60, -60, 120, 120) }
            case OldJewel => { DrawRect(pr + "jewel-map", -60, -60, 120, 120) }
            case OldIdol if forest => { DrawRect(pr + "idol-hidden-map", -60, -60, 120, 120) }
            case OldIdol => { DrawRect(pr + "idol-map", -60, -60, 120, 120) }

            case Relic(r, value) => { DrawRect(pr + r + "-" + value.toString + "-map", -60, -60, 120, 120) }
            case HiddenRelic(r) => { DrawRect(pr + r + "-" + "hidden-map", -60, -60, 120, 120) }

            case WayStation(a, p) => { DrawRect(pr + "waystation-" + a + "-" + p, -50, -50, 100, 100) }

            case Keep if x > 1000 => { DrawRect("castle-m", -250, -320, 1, 1) }
            case Keep => { DrawRect("castle", -250, -320, 1, 1) }

            case ScorchedEarthMarker(n) => { DrawRect("scorched-earth-" + n, -45, -45, 90, 90) }
            case BearTrap => { DrawRect("dark-trap-token", -40, -40, 80, 80) }
            case Infected => { DrawRect("ddi-infected", -39, -70, 78, 77) }
            case GoldenKnightMarker => { DrawRect("dark-knight-token", -45, -45, 90, 90) }
            case MurderHawk => { DrawRect("upstarts-hawk", -50, -50, 100, 100) }
            case HousingSlot => { DrawRect("upstarts-housing", -45, -45, 90, 90) }
            case GloryGarden => { DrawRect("sorcery-garden", -45, -45, 90, 90) }
            case WizardsTower => { DrawRect("sorcery-tower", -50, -50, 100, 100) }
            case RingMarker => { DrawRect("item-ring", -55, -55, 110, 110) }
            case MonsterPawn => { DrawRect("monster-" + game.monster./(_.id).|("demon-bear"), -60, -110, 120, 120) }
            case LegendsDie(n) => { DrawRect("die-" + n, -32, -32, 64, 64) }
            case MonsterMarker(m) => { DrawRect("marker-" + m./(_.id).|("back"), -45, -45, 90, 90) }

            case Whisperer => { DrawRect("turnling-whisperer", -45, -90, 90, 96) }
            case Cardinal => { DrawRect("turnling-cardinal", -40, -80, 80, 86) }
            case CartCaravan => { DrawRect("turnling-caravan", -45, -45, 90, 90) }
            case Doomsayer => { DrawRect("turnling-doomsayer", -40, -80, 80, 86) }
            case UnionFlame => { DrawRect("turnling-flame", -45, -100, 90, 110) }
            case CoupVulture => { DrawRect("turnling-vulture", -45, -90, 90, 96) }
            case Bug => { DrawRect("turnling-bug", -45, -90, 90, 96) }
            case Grunt => { DrawRect("turnling-grunt", -45, -90, 90, 96) }
            case Swine => { DrawRect("turnling-swine", -45, -90, 90, 96) }

            case Cat => { DrawRect(pr + "cat", -35, -82, 70, 92) }
            case Hawk => { DrawRect(pr + "hawk", -43, -80, 76, 90) }
            case EECardinal => { DrawRect(pr + "cardinal", -43, -80, 76, 90) }
            case EECaravan => { DrawRect(pr + "caravan", -45, -45, 90, 90) }
            case EECaravanDown => { DrawRect(pr + "caravandown", -45, -45, 90, 90) }
            case Marquistador => { DrawRect(pr + "marquistador", -35, -82, 70, 92) }
            case DMOutpost => { DrawRect(pr + "outpost", -50, -50, 100, 100) }
            case DMShip => { DrawRect(pr + "ship", -45, -45, 90, 90) }
            case DMWood => { DrawRect(pr + "wood", -45, -45, 90, 90) }
            case Critter => { DrawRect(pr + "critter", -42, -72, 83, 83) }
            case Otter => { DrawRect(pr + "otter", -37, -77, 74, 87) }
            case Lizard => { DrawRect(pr + "lizard", -41, -81, 80, 88) }
            case Mole => { DrawRect(pr + "mole", -54, -82, 91, 87) }
            case Raven => { DrawRect(pr + "raven", -43, -76, 74, 83) }
            case Rat => { DrawRect(pr + "rat", -45, -85, 91, 89) }
            case Warlord => { DrawRect(pr + "warlord", -44, -119, 108, 122) }
            case Badger => { DrawRect(pr + "badger", -52, -97, 91, 103) }
            case OldBadger => { DrawRect(pr + "badger", -37, -92, 86, 97) }
            case Vagabond => { DrawRect(faction.as[Hero]./~(_.character).%(c => UI.vagabondMeeples.has(c.id.toLowerCase))./("vagabond-" + _.id.toLowerCase).|(pr + "vagabond"), -46, -81, 91, 92) }
            case Squirrel => { DrawRect(pr + "squirrel", -54, -91, 92, 97) }

            case Porcupine => { DrawRect(pr + "porcupine", -51, -100, 102, 105) }
            case Bandit => { DrawRect(pr + "bandit", -51, -100, 102, 105) }
            case Weasel => { DrawRect(pr + "weasel" + StreetBand.enchanted.contains(region).??("-playing"), -70, -91, 113, 97) }
            case _ : RockStar => { DrawRect(pr + "rock-star" + PopularBand.enchanted.contains(region).??("-playing"), -70, -91, 113, 97) }
            case Deer => { DrawRect(pr + "deer", -65, -135, 130, 142) }
            case Elk => { DrawRect(pr + "elk", -65, -135, 130, 142) }

            case _ : StrayCat => { DrawRect(pr + "stray-cat", -40, -84, 80, 92) }
            case Vulture => { DrawRect(pr + "vulture", -50, -85, 82, 92) }
            case Animal => { DrawRect(pr + "animal", -34, -83, 68, 88) }
            case Bear => { DrawRect(pr + "bear", -42, -98, 82, 102) }
            case Flotilla => { DrawRect(pr + "flotilla", -92, -128, 172, 142) }
            case Chameleon => { DrawRect(pr + "chameleon", -36, -82, 79, 88) }
            case Magpie => { DrawRect(pr + "magpie", -34, -78, 88, 84) }
            case Mouldwarp => { DrawRect(pr + "mouldwarp", -46, -71, 79, 77) }
            case Foothold => { DrawRect(pr + "foothold", -45, -45, 90, 90) }
            case Varmint => { DrawRect(pr + "varmint", -46, -86, 94, 92) }
            case Vole => { DrawRect(pr + "vole", -53, -79, 87, 85) }
            case Vault => { DrawRect(pr + "vault", -50, -50, 100, 100) }
            case Advocate => { DrawRect(pr + "advocate", -34, -90, 68, 96) }
            case Roamer => { DrawRect(pr + "roamer", -42, -86, 84, 92) }
            case Lilypad => { DrawRect(pr + "lilypad", -45, -45, 90, 90) }
            case FarmerWarrior => { DrawRect(pr + "farmer", -45, -94, 91, 100) }

            case Foxy => { DrawRect(pr + "foxy", -42, -84, 81, 90) }
            case Palace => { DrawRect(pr + "palace", -50, -50, 100, 100) }
            case LivingShield => { DrawRect(pr + "living-shield", -50, -50, 100, 100) }

            case Wizard => { DrawRect(pr + "frog", -42, -105, 84, 110) }
            case School => { DrawRect(pr + "school", -50, -50, 100, 100) }
            case Statue => { DrawRect(pr + "statue", -45, -45, 90, 90) }
            case Growth => { DrawRect(pr + "growth", -45, -45, 90, 90) }

            case Mudman => { DrawRect(pr + "mudman", -73, -149, 146, 153) }

            case Hamster => { DrawRect(pr + "hamster", -41, -80, 80, 86) }
            case Pug => { DrawRect(pr + "pug", -38, -90, 76, 96) }
            case Alpha => { DrawRect(pr + "alpha", -40, -118, 79, 124) }
            case Stash => { DrawRect(pr + "stash", -50, -50, 100, 100) }
            case Bat => { DrawRect(pr + "bat", -40, -84, 80, 90) }
            case Devotee => { DrawRect(pr + "devotee", -33, -84, 65, 90) }
            case HighPriest(s) => { DrawRect(pr + "priest-" + s.name.toLowerCase, -37, -94, 75, 100) }
            case OrderAbbey(s) => { DrawRect(pr + "abbey-" + s.name.toLowerCase, -50, -50, 100, 100) }
            case OrderSoup => { DrawRect(pr + "soup", -40, -40, 80, 80) }
            case OrderCoins => { DrawRect(pr + "coins", -40, -40, 80, 80) }
            case Snake => { DrawRect(pr + "snake", -45, -86, 90, 90) }
            case Turtle => { DrawRect(pr + "turtle", -40, -86, 81, 90) }
            case Capitol => { DrawRect(pr + "capitol", -50, -50, 100, 100) }
            case Common => { DrawRect(pr + "common", -40, -40, 80, 80) }
            case HistoricalSite => { DrawRect(pr + "historical-site", -50, -50, 100, 100) }
            case Drone => { DrawRect(pr + "drone", -40, -40, 80, 80) }
            case Gear => { DrawRect(pr + "gear", -40, -40, 80, 80) }
            case RobotGear(_) => { DrawRect(pr + "gear", -24, -24, 48, 48) }
            case OldMan => { DrawRect(pr + "old-man", -40, -84, 80, 90) }
            case TinkerFactory => { DrawRect(pr + "factory", -50, -50, 100, 100) }
            case Skunk => { DrawRect(pr + "skunk", -55, -86, 110, 88) }
            case Cannon => { DrawRect(pr + "cannon" + faction.as[NoxiousBattery].?(_.damaged).??("-damaged"), -68, -88, 135, 92) }
            case Cannonball => { DrawRect(pr + "cannonball", -40, -40, 80, 80) }
            case ScentMark => { DrawRect(pr + "scent", -40, -40, 80, 80) }
            case Dove => { DrawRect(pr + "dove", -36, -88, 72, 94) }
            case DoveClinic => { DrawRect(pr + "clinic", -50, -50, 100, 100) }
            case DoveSchool => { DrawRect(pr + "school", -50, -50, 100, 100) }
            case Ceasefire => { DrawRect(pr + "ceasefire", -40, -40, 80, 80) }
            case PeaceToken => { DrawRect(pr + "peace", -40, -40, 80, 80) }
            case AdultSpider => { DrawRect(pr + "adult", -44, -90, 88, 96) }
            case Spiderling => { DrawRect(pr + "spiderling", -30, -62, 60, 66) }
            case SpiderWeb => { DrawRect(pr + "web", -40, -40, 80, 80) }
            case SpiderWebFull => { DrawRect(pr + "web-full", -40, -40, 80, 80) }
            case SpiderEgg => { DrawRect(pr + "egg", -40, -40, 80, 80) }
            case SpiderHatched => { DrawRect(pr + "hatched", -40, -40, 80, 80) }
            case b : Robot => { DrawRect(pr + b.id + faction.as[OldManTinker].?(t => t.rsi(b) == 0).??("-broken"), -48, -86, 96, 92) }
            case Infestation => { DrawRect(pr + "infestation", -50, -50, 100, 100) }
            case Cave => { DrawRect("wm-cave", -50, -50, 100, 100) }
            case Guano => { DrawRect("wm-guano", -40, -40, 80, 80) }
            case Bone(s) => { DrawRect(pr + "bone-" + s.name.toLowerCase, -40, -40, 80, 80) }
            case BuriedBone(_) => { DrawRect(pr + "bone-buried", -40, -40, 80, 80) }
            case WakeVulture => { DrawRect(pr + "wakevulture", -45, -90, 90, 96) }
            case Despair => { DrawRect(pr + "despair", -45, -45, 90, 90) }
            case UnionCat => { DrawRect(pr + "unioncat", -40, -80, 80, 86) }
            case Church => { DrawRect(pr + "church", -50, -50, 100, 100) }
            case SummoningCircle => { DrawRect(pr + "summoningcircle", -45, -45, 90, 90) }
            case GuildWhisperer => { DrawRect(pr + "guildwhisperer", -45, -90, 90, 96) }
            case WGLair => { DrawRect(pr + "wglair", -50, -50, 100, 100) }
            case HiddenInsight => { DrawRect("wg-insight", -45, -45, 90, 90) }
            case Sheriff => { DrawRect(pr + "sheriff", -41, -119, 99, 125) }
            case Farm => { DrawRect(pr + "farm", -50, -50, 100, 100) }
            case Windmill => { DrawRect(pr + "windmill", -50, -50, 100, 100) }
            case Grain => { DrawRect(pr + "Grain", -45, -45, 90, 90) }

            case _ : CommonFrogWarrior => { DrawRect(pr + "frog", -38, -83, 76, 90) }
            case _ : CommonPeaceful => { DrawRect(pr + "peaceful", -45, -45, 90, 90) }
            case _ : CommonMilitant => { DrawRect(pr + "militant", -45, -45, 90, 90) }

            case _ : CommonBatWarrior => { DrawRect(pr + "bat", -37, -99, 74, 106) }
            case AssemblyAAA => { DrawRect(pr + "assembly", -45, -45, 90, 90) }
            case ConvenedAAA => { DrawRect(pr + "convened", -45, -45, 90, 90) }
            case CommuneAAA => { DrawRect(pr + "commune", -50, -50, 100, 100) }
            case ClosedAssembly => { DrawRect(pr + "assembly", -45, -45, 90, 90) }
            case GoverningAssembly => { DrawRect(pr + "convened", -45, -45, 90, 90) }

            case SkunkAAACaptain(Birdsong) => { DrawRect(pr + "captain-birdsong", -42, -81, 85, 86) }
            case SkunkAAACaptain(Daylight) => { DrawRect(pr + "captain-daylight", -42, -81, 85, 86) }
            case SkunkAAACaptain(Evening)  => { DrawRect(pr + "captain-evening" , -42, -81, 85, 86) }
            case KnavesCaptain(i) => { DrawRect(faction.as[Knaves]./~(_.captains.lift(i))./(k => pr + "captain-" + k.name.toLowerCase).|(pr + "captain-evening"), -42, -81, 85, 86) }
            case Acclaim => { DrawRect(pr + "acclaim", -45, -45, 90, 90) }
            case _ : CommonSkunkWarrior => { DrawRect(pr + "skunk", -36, -81, 70, 86) }

            case _ =>
                println("" + region + " | " + faction + " | " + piece + " | " + x + " | " + y)
                null
        }

        val rect = {
            val i = icon
            if (i != null)
                icon.copy(x = x + (i.x * scale), y = y + (i.y * scale), width = i.width * scale, height = i.height * scale)
            else
                null
        }
    }

    var oldPositions : $[DrawItem] = $
    var oldGates : $[Region] = $

    var deadmp : Bitmap = null

    val flags = mutable.Map[Faction, Bitmap]()

    // Clearing rule flags are drawn at 60% of the asset size, standing on a spot chosen per clearing
    val flagWidth = 144
    val flagHeight = 240
    val flagSpots = mutable.Map[Region, (Int, Int)]()

    // The part of a flag standing at (x, y) that pieces should keep clear of: the cloth, the pole and the mound
    def flagRect(x : Int, y : Int) = DrawRect("", x - 22, y - 230, 94, 230)

    def overlap(a : DrawRect, b : DrawRect) : Double = {
        val w = min(a.x + a.width, b.x + b.width) - max(a.x, b.x)
        val h = min(a.y + a.height, b.y + b.height) - max(a.y, b.y)
        (w > 0 && h > 0).?(w * h).|(0)
    }

    // The spot in the clearing nearest its centre where the flag covers the fewest building slots and none of the clearing name
    def findFlagSpot(px : Int, py : Int, fixed : $[DrawItem], overlays : $[DrawRect] = $) : (Int, Int) = {
        val obstacles = fixed.%(_.piece != Keep)./(_.rect).%(_ != null) :+ DrawRect("", px - 240, py + 155, 480, 60)

        val spots = for (dx <- -200.to(200, 20); dy <- -120.to(220, 20) if sameRegion(px, py, px + dx, py + dy)) yield (px + dx, py + dy)

        (spots :+ (px, py + flagHeight / 2)).minBy { case (x, y) =>
            obstacles./(o => overlap(flagRect(x, y), o)).sum * 10 +
            overlays./(o => overlap(flagRect(x, y), o)).sum * 30 +
            sameRegion(px, py, x + 36, y - 170).not.??(50000) +
            math.sqrt((x - px) * (x - px) + (y - py - flagHeight / 2) * (y - py - flagHeight / 2))
        }
    }

    // Clearing rule flag backgrounds by faction style; factions without one get a plain cloth in their colour
    val flagBackgrounds = Map(
        "mc" -> "cats", "bk" -> "cats", "fph" -> "cats", "frp" -> "cats",
        "ed" -> "birds", "pe" -> "birds", "bbn" -> "birds", "ldn" -> "birds",
        "wa" -> "alliance", "fu" -> "alliance", "af" -> "alliance", "rsc" -> "alliance", "sup" -> "alliance",
        "vb" -> "vagabond", "nb" -> "vagabond", "mb" -> "vagabond", "bri" -> "vagabond", "exl" -> "vagabond",
        "rf" -> "otters", "wc" -> "otters", "sf" -> "otters", "odv" -> "otters", "rff" -> "otters",
        "lc" -> "lizards", "cm" -> "lizards", "len" -> "lizards", "wsp" -> "lizards",
        "ud" -> "moles", "dr" -> "moles", "mar" -> "moles", "vlk" -> "moles",
        "cc" -> "crows", "ri" -> "crows", "rsn" -> "crows", "csp" -> "crows",
        "lh" -> "rats", "lk" -> "rats", "rsm" -> "rats", "fmb" -> "rats",
        "ki" -> "badgers", "ok" -> "badgers", "bbg" -> "badgers", "swe" -> "badgers",
        "td" -> "frogs", "ld" -> "frogs", "hld" -> "frogs",
        "tc" -> "bats",
        "kd" -> "knaves",
    )

    // Clearing rule flag: the cloth filled with the faction background (or colour) and shaded, then the cloth details and the pole
    def flag(f : Faction) : |[Bitmap] = flags.get(f).orElse {
        val cloth = resources.images.get("flag-cloth")
        val detail = resources.images.get("flag-cloth-detail")
        val pole = resources.images.get("flag-pole")
        val background = flagBackgrounds.get(f.style.toLowerCase)./(b => resources.images.get("flag-bg-" + b))
        val color = scala.util.Try(styles.get(f)).toOption.flatMap(_.rules.flatMap(_.get).find(_.name == "color"))./(_.value).|("#888888")

        if ((cloth :: detail :: pole :: background.toList).forall(_.complete)) {
            val b = new Bitmap(cloth.width, cloth.height)
            val t = new Bitmap(cloth.width, cloth.height)

            background match {
                case Some(bg) =>
                    t.context.drawImage(bg, 122, 28)
                    t.context.globalCompositeOperation = "multiply"
                    t.context.drawImage(cloth, 0, 0)

                case None =>
                    t.context.drawImage(cloth, 0, 0)
                    t.context.globalCompositeOperation = "multiply"
                    t.context.fillStyle = color
                    t.context.fillRect(0, 0, t.width, t.height)
            }

            t.context.globalCompositeOperation = "destination-in"
            t.context.drawImage(cloth, 0, 0)

            b.context.drawImage(t.canvas, 0, 0)
            b.context.drawImage(detail, 0, 0)
            b.context.drawImage(pole, 0, 0)

            flags(f) = b

            |(b)
        }
        else
            None
    }

    // A count badge like the Northgard unit counts: a dark disc with a light rim and a white number
    def drawCount(g : dom.CanvasRenderingContext2D, n : Int, x : Double, y : Double) {
        g.save()
        g.globalAlpha = 1.0
        g.beginPath()
        g.arc(x, y, 25, 0, 2 * math.Pi)
        g.fillStyle = "#2b2b2b"
        g.fill()
        g.lineWidth = 4
        g.strokeStyle = "#f4f0e6"
        g.stroke()
        g.fillStyle = "#ffffff"
        g.font = "bold " + (n >= 10).?(28).|(34) + "px sans-serif"
        g.textAlign = "center"
        g.textBaseline = "middle"
        g.fillText(n.toString, x, y + 2)
        g.restore()
    }

    // A jail cell around warriors held prisoner in a forest (the Knaves' and Skunks' cages):
    // a dark cell behind the figure (front = false), iron bars and a frame in front of it (front = true)
    def drawJail(g : dom.CanvasRenderingContext2D, r : DrawRect, front : Boolean) {
        val x = r.x - 10
        val y = r.y - 8
        val w = r.width + 20
        val h = r.height + 14

        g.save()
        g.globalAlpha = 1.0

        if (front.not) {
            g.fillStyle = "rgba(20, 16, 12, 0.72)"
            g.fillRect(x, y, w, h)
            g.strokeStyle = "rgba(0, 0, 0, 0.5)"
            g.lineWidth = 2
            g.strokeRect(x, y, w, h)
        }
        else {
            val bars = max(4, (w / 22).round.toInt)
            val step = w / bars

            0.to(bars).foreach { i =>
                val bx = x + i * step
                g.fillStyle = "#1c1c1c"
                g.fillRect(bx - 4, y, 8, h)
                g.fillStyle = "#8a8a8a"
                g.fillRect(bx - 2, y, 2, h)
            }

            $(y, y + h - 10).foreach { by =>
                g.fillStyle = "#1c1c1c"
                g.fillRect(x - 5, by - 2, w + 10, 14)
                g.fillStyle = "#6e6e6e"
                g.fillRect(x - 5, by, w + 10, 3)
                g.fillStyle = "#b0b0b0"
                0.to(bars).foreach { i =>
                    g.beginPath()
                    g.arc(x + i * step, by + 5, 2.5, 0, 2 * math.Pi)
                    g.fill()
                }
            }

            // a padlock hanging from the middle of the top band
            val lx = x + w / 2
            val ly = y + h - 18
            g.strokeStyle = "#1c1c1c"
            g.lineWidth = 6
            g.beginPath()
            g.arc(lx, ly - 4, 9, math.Pi, 2 * math.Pi)
            g.stroke()
            g.strokeStyle = "#9a9a9a"
            g.lineWidth = 2
            g.beginPath()
            g.arc(lx, ly - 4, 9, math.Pi, 2 * math.Pi)
            g.stroke()
            g.fillStyle = "#1c1c1c"
            g.fillRect(lx - 13, ly - 5, 26, 22)
            g.fillStyle = "#c9a227"
            g.fillRect(lx - 11, ly - 3, 22, 18)
            g.fillStyle = "#1c1c1c"
            g.beginPath()
            g.arc(lx, ly + 4, 3, 0, 2 * math.Pi)
            g.fill()
            g.fillRect(lx - 1.5, ly + 4, 3, 7)
        }

        g.restore()
    }

    // The VP markers we have art for, by faction style; other factions are shown by their glyph
    val officialVP = Map(
        "mc" -> "vp-mc", "ed" -> "vp-ed", "wa" -> "vp-wa", "vb" -> "vp-vb", "rf" -> "vp-rf",
        "lc" -> "vp-lc", "ud" -> "vp-ud", "cc" -> "vp-cc", "lh" -> "vp-lh", "ki" -> "vp-ki",
        "bk" -> "vp-bk", "pe" -> "vp-pe", "fu" -> "vp-fu", "nb" -> "vp-nb", "cm" -> "vp-cm",
        "dr" -> "vp-dr", "ri" -> "vp-ri", "lk" -> "vp-lk",
        "TC" -> "vp-tc", "KD" -> "vp-kd", "hld" -> "vp-ld", "LD" -> "vp-ld")

    def showTrackers = callbacks.settings.has(HideBoardTrackers).not

    // A clearing name's top at ny, x - w to x + w wide: moved up to just above the score tracker if it would overlap it
    def nameOverTrack(x : Double, ny : Double, w : Double) : Double = game.board.scoreTrack.filter(_ => showTrackers).map { case (x0, y0, step) =>
        val k = step / 64.45
        val (left, top, right) = (x0 - 32.7 * k, y0 - 34 * k, x0 - 32.7 * k + 2000 * k)

        if (ny + 60 > top && x + w > left && x - w < right) math.min(ny, top - 60 - 4) else ny
    }.getOrElse(ny)

    // The dark panel behind the item tracker: x, y, width, height
    def itemPanel : |[(Double, Double, Double, Double)] = game.board.itemSlots match {
        case (_, x, y) :: (_, x1, _) :: _ =>
            val k = (x1 - x) / 87.4
            |((x - (31.5 + 14) * k, y - (31.5 + 14) * k, (500 + 28) * k, (147 + 28) * k))
        case _ => None
    }

    // The score tracker strip: x, y, width, height
    def scoreStrip : |[(Double, Double, Double, Double)] = game.board.scoreTrack./ { case (x0, y0, step) =>
        val k = step / 64.45
        (x0 - 32.7 * k, y0 - 34 * k, 2000 * k, 68 * k)
    }

    // The boxes drawn over the map: the item and score trackers (unless hidden) and the card piles (when on the map).
    // Warriors, tokens and pawns are placed off them, and the rule flags too, so the boxes never hide a piece
    // (2026-11-09: in Movement as Betrayal the items covered the pieces in Effigy)
    def overlayRects : $[DrawRect] =
        showTrackers.??(itemPanel.$ ++ scoreStrip.$)./ { case (x, y, w, h) => DrawRect("", x, y, w, h) } ++
        pilesOnMap.??(cardPilesBox.$)./ { case (x, y, w, h) => DrawRect("", x, y, w, h) }

    // The score and item trackers, unless hidden in the settings
    def drawTrackers(g : dom.CanvasRenderingContext2D) {
        if (showTrackers) {
            game.board.scoreTrack.foreach { case (x0, y0, step) =>
                val k = step / 64.45
                g.drawImage(resources.images.get("score-track"), x0 - 32.7 * k, y0 - 34 * k, 2000 * k, 68 * k)
            }

            (game.board.itemSlots, itemPanel) match {
                case ((_, x, y) :: (_, x1, _) :: _, Some((px, py, pw, ph))) =>
                    val k = (x1 - x) / 87.4

                    // a dark panel behind it, so the light slots show on snow too
                    val r = 16 * k

                    g.save()
                    g.beginPath()
                    g.moveTo(px + r, py)
                    g.arcTo(px + pw, py, px + pw, py + ph, r)
                    g.arcTo(px + pw, py + ph, px, py + ph, r)
                    g.arcTo(px, py + ph, px, py, r)
                    g.arcTo(px, py, px + pw, py, r)
                    g.closePath()
                    g.fillStyle = "rgba(40, 32, 24, 0.72)"
                    g.fill()
                    g.restore()

                    g.drawImage(resources.images.get("item-track"), x - 31.5 * k, y - 31.5 * k, 500 * k, 147 * k)
                case _ =>
            }
        }
    }

    // Faction VP markers on the score tracker.
    // Factions on the same score are stacked upwards; a faction with a dominance or in a coalition has no marker.
    def drawScoreTrack(g : dom.CanvasRenderingContext2D) {
        if (showTrackers.not)
            return

        game.board.scoreTrack.foreach { case (x0, y0, step) =>
            // 64 pixels on the Gorge and Marsh trackers
            val size = 64 * step / 74.63
            val max = game.board.scoreTrackMax

            // The hireling markers still on the track (4, 8, 12): taking one gains a hireling at the end of that turn.
            // Tapping one shows the hirelings in the game and their cards
            game.thresholds.%(_ <= max).foreach { n =>
                val key = "hireling-tab-" + n
                val w = step * 1.24
                val h = w * 120 / 181
                val x = x0 + n * step - w / 2
                val y = y0 - h / 2

                g.save()
                g.shadowColor = "rgba(0, 0, 0, 0.75)"
                g.shadowBlur = step * 0.18
                g.shadowOffsetY = step * 0.04

                if (resources.images.has(key))
                    g.drawImage(resources.images.get(key), x, y, w, h)
                else {
                    g.drawImage(resources.images.get("hireling-tab-back"), x, y, w, h)
                    g.save()
                    g.fillStyle = "#2b2b2b"
                    g.font = "bold " + (h * 0.4).round + "px serif"
                    g.textAlign = "center"
                    g.textBaseline = "top"
                    g.fillText(n.toString, x + w / 2, y + h * 0.05)
                    g.restore()
                }

                g.restore()

                pileTargets :+= ((x, y, w, h, "view-hirelings"))
            }

            val scoring = factions.%(game.states.contains).%(f => (f.dominance.none || f.demagogue) && f.coalition.none)

            scoring.groupBy(f => f.vp.clamp(0, max)).foreach { case (vp, l) =>
                val x = x0 + vp * step

                l.sortBy(factions.indexOf).indexed.foreach { (f, i) =>
                    val y = y0 - i * size * 0.7
                    val marker = officialVP.get(f.style)
                    val glyph = f.style + "-glyph"

                    if (marker.any)
                        g.drawImage(resources.images.get(marker.get), x - size / 2, y - size / 2, size, size)
                    else
                    if (resources.images.has(glyph))
                        g.drawImage(resources.images.get(glyph), x - size / 2, y - size / 2, size, size)
                    else {
                        g.save()
                        g.fillStyle = "#2b2b2b"
                        g.font = "bold 30px sans-serif"
                        g.textAlign = "center"
                        g.textBaseline = "middle"
                        g.fillText(f.short, x, y)
                        g.restore()
                    }

                    // Scores off the end of the track (or below 0) keep the real number
                    if (vp != f.vp)
                        drawCount(g, f.vp, x + size / 2 - 6, y + size / 2 - 6)
                }
            }
        }
    }

    // The forests' names (Alder, Willow, ...) at their centres, under the pieces, on the Marsh (asked for by the owner on
    // 2026-10-17) and the Autumn, Winter, Lake, Mountain and Gorge maps (the same day), and on the Tidal, Tundra and Gloom maps
    // (2026-10-30): pale with a dark outline, to read on the woods
    def forestNames = $[Board](AutumnBoard, WinterBoard, LakeBoard, MountainBoard, GorgeBoard, MarshBoard, TidalBoard, TundraBoard, GloomBoard, UrbanBoard, LegendsBoard, DeepWoodsBoard, WastelandsBoard).has(game.board)

    // Where each forest's name is drawn (drawForestNames: 46 pixel bold monospace, about 28 pixels a letter, with its outline)
    def forestNameSpot(f : Forest) : (Int, Int) = game.board.forestLabel(f).use { case (x, y) => (x, y + game.legendForest.has(f).??(200)) }

    def forestNameRects : $[DrawRect] = forestNames.??(game.board.forests./~(f => f.label./ { name =>
        val (x, y) = forestNameSpot(f)
        val w = name.length * 28 + 20
        DrawRect("", x - w / 2, y - 32, w, 64)
    }.$))

    // Where each clearing's name and suit icons are drawn (drawRule)
    def clearingNameRects : $[DrawRect] = game.clearings./ { c =>
        val (x, y) = center(c)
        val dx = c.name.length * 12 + 38
        val ny = nameOverTrack(x, y + 165, dx + 70)
        DrawRect("", x - dx - 40, ny, 2 * dx + 80, 60)
    }

    def drawForestNames(g : dom.CanvasRenderingContext2D) {
        if (forestNames.not)
            return

        g.save()
        g.globalAlpha = 1.0
        g.font = "italic bold 46px monospace"
        g.textAlign = "center"
        g.textBaseline = "middle"
        g.lineJoin = "round"
        g.lineWidth = 10
        g.strokeStyle = "rgba(24, 34, 18, 0.9)"
        g.fillStyle = "#eef3dc"

        game.board.forests.foreach { f =>
            f.label.foreach { name =>
                val (x, y) = forestNameSpot(f)
                g.strokeText(name, x, y)
                g.fillText(name, x, y)
            }
        }

        g.restore()
    }

    // The items still available to craft, on the item tracker
    def drawItemSlots(g : dom.CanvasRenderingContext2D) {
        if (showTrackers.not)
            return

        val slots = game.board.itemSlots

        // 62 pixels on the Gorge and Marsh trackers
        val size = slots match {
            case (_, x, _) :: (_, x1, _) :: _ => 62 * (x1 - x) / 88
            case _ => 62.0
        }

        slots.groupBy(_._1).foreach { case (item, slots) =>
            slots.take(game.uncrafted.count(item)).foreach { case (_, x, y) =>
                g.drawImage(resources.images.get(item.imgid), x - size / 2, y - size / 2, size, size)
            }
        }
    }

    def pilesOnMap = callbacks.settings.has(CardPilesOnMap)

    // The draw and discard piles, the Pond (with the Lilypad Diaspora) and the Lost Souls (with the Lizards),
    // shown as in the side panel: (image, label, count, what tapping it opens)
    def cardPiles : $[(String, String, Int, Any)] = {
        val diaspora = factions.of[InvasiveEEE].%(game.states.contains)
        val frogOnTop = diaspora.any && game.deck.get.headOption.exists(Deck.frogEEE.has)

        $(
            (frogOnTop.?("deck-frog-hl").|("deck"), "Deck", game.deck.num, "view-deck"),
            ("pile-" + game.pile.any.?(game.pile.last.suit).|("empty"), "Discard Pile", game.pile.num, "view-discard")
        ) ++
        diaspora./(f => (f.pond.any.?("pile-frog").|("pile-empty"), "Pond", f.pond.num, ("view-frog-deck", f))) ++
        factions.of[Fanatic].%(game.states.contains)./(f => (f.lost.any.?("pile-" + f.lost.last.suit).|("pile-empty"), "Lost Souls", f.lost.num, ("view-lost-souls", f)))
    }

    // Where the map was last drawn in the canvas: x and y offset, scale, margins, canvas width in pixels
    var mapTransform = (0.0, 0.0, 1.0, 0.0, 0.0, 1.0)

    // The player's view of the map (2026-12-08, asked for: zoom on every game's board, pinch on phones and the wheel or a
    // trackpad on computers): its zoom (a power of 1.0007, from the whole map up to four times) and how far the map is
    // moved, in map coordinates. Kept only in the page, so a reload shows the whole map again. `mapFit` is where the whole map
    // goes in the canvas (x and y offset, scale, canvas width and height), from the last drawing
    var viewZoomBase = 0.0
    var viewDX = 0.0
    var viewDY = 0.0
    var mapFit = (0.0, 0.0, 1.0, 1.0, 1.0)

    def viewZoom = math.pow(1.0007, viewZoomBase)

    // The map drawn at zoom z moved by (dx, dy): canvas x and y offsets and scale
    def viewTransform(z : Double, dx : Double, dy : Double) = {
        val (tx, ty, sc, bw, bh) = mapFit
        (z * tx + bw / 2 * (1 - z) + z * sc * dx, z * ty + bh / 2 * (1 - z) + z * sc * dy, z * sc)
    }

    // Keeps the map in view: moved at most as far as the zoom lets its edge reach the pane's edge
    def clampView() {
        viewZoomBase = viewZoomBase.clamp(0.0, mapPanZoom.zoomMax)
        val k = 1 - 1 / viewZoom
        viewDX = viewDX.clamp(-mp.width / 2 * k, mp.width / 2 * k)
        viewDY = viewDY.clamp(-mp.height / 2 * k, mp.height / 2 * k)
    }

    // The card piles drawn on the map, in map coordinates, for taps
    var pileTargets : $[(Double, Double, Double, Double, Any)] = $

    val (pileWidth, pileHeight, pilePad, dominanceWidth, dominanceStep) = (176.0, 172.0, 14.0, 120.0, 36.0)

    // The width of the stacked available dominances beside the piles
    def dominanceStackWidth = game.dominances.any.?(dominanceWidth + 20 + (game.dominances.num - 1) * dominanceStep).|(0.0)

    // The card piles' panel in the top right corner of the map: x, y, width, height
    def cardPilesBox : |[(Double, Double, Double, Double)] = {
        val pw = pilePad * 2 + cardPiles.num * pileWidth + dominanceStackWidth
        |((mp.width - 30 - pw, 24.0, pw, pilePad * 2 + pileHeight))
    }

    // The tap targets of the card piles, drawn under the pieces but tapped after them
    var cardPileTargets : $[(Double, Double, Double, Double, Any)] = $

    // In the top right corner of the map, in a dark panel like the item tracker's
    def drawCardPiles(g : dom.CanvasRenderingContext2D) {
        cardPileTargets = $

        if (pilesOnMap.not)
            return

        val piles = cardPiles

        // the available dominances, stacked: each card shows a strip of the one under it
        val dominances = game.dominances./(_.id)

        val (cw, ch, iw, ih, pad) = (pileWidth, pileHeight, 128.0, 84.0, pilePad)
        val (dw, step) = (dominanceWidth, dominanceStep)
        val stackWidth = dominanceStackWidth

        val (px, py, pw, ph) = cardPilesBox.get
        val r = 16.0

        g.save()
        g.globalAlpha = 1.0
        g.beginPath()
        g.moveTo(px + r, py)
        g.arcTo(px + pw, py, px + pw, py + ph, r)
        g.arcTo(px + pw, py + ph, px, py + ph, r)
        g.arcTo(px, py + ph, px, py, r)
        g.arcTo(px, py, px + pw, py, r)
        g.closePath()
        g.fillStyle = "rgba(40, 32, 24, 0.72)"
        g.fill()

        g.textAlign = "center"
        g.textBaseline = "alphabetic"

        var x = px + pad

        piles.foreach { case (img, name, n, target) =>
            g.drawImage(resources.images.get(img), x + (cw - iw) / 2, py + pad + 4, iw, ih)

            g.fillStyle = "#ffffff"
            g.font = "bold 46px sans-serif"
            g.fillText(n.toString, x + cw / 2, py + pad + 4 + ih + 46)

            g.fillStyle = "#e8dcc0"
            g.font = "bold 27px sans-serif"
            g.fillText(translate(name), x + cw / 2, py + pad + 4 + ih + 46 + 32)

            cardPileTargets :+= ((x, py, cw, ph, target))

            x += cw
        }

        if (dominances.any) {
            dominances.indexed.foreach { (img, i) =>
                cardImage(img).foreach { c =>
                    g.drawImage(c, x + 10 + i * step, py + pad + (ch - dw * 708 / 512) / 2, dw, dw * 708 / 512)
                }
            }

            cardPileTargets :+= ((x, py, stackWidth, ph, "view-dominances"))
        }

        g.restore()
    }

    // Card images are loaded on demand (only their sources are known up front); the map is drawn again once one has loaded
    val cardImages = mutable.Map[String, dom.html.Image]()

    def cardImage(key : String) : |[dom.html.Image] =
        if (resources.images.has(key))
            |(resources.images.get(key))
        else
        if (resources.images.hasSource(key).not)
            None
        else
            cardImages.get(key) match {
                case Some(i) => i.complete.?(i)
                case None =>
                    val i = dom.document.createElement("img").asInstanceOf[dom.html.Image]
                    cardImages(key) = i
                    i.onload = (_ : dom.Event) => drawMap()
                    resources.images.getBlobSource(key) { url => i.src = url }
                    None
            }

    def landmarkCard(p : Piece) : |[String] = p @@ {
        case Ferry => |("ferry")
        case LostCity => |("lost-city")
        case Tower => |("tower")
        case Mousehold => |("mousehold")
        case Foxburrow => |("foxburrow")
        case Rabbittown => |("rabbittown")
        case _ => None
    }

    // the Simple Landmarks have no card: tapping one shows its rules
    def simpleLandmark(p : Piece) : |[SimpleLandmark] = p @@ {
        case SimpleForge => |(SimpleForgeLandmark)
        case SimpleMarket => |(SimpleMarketLandmark)
        case BirdsongTower => |(BirdsongTowerLandmark)
        case RoyalTree => |(RoyalTreeLandmark)
        case _ => None
    }

    def translate(s : String) : String = callbacks.settings.has(FrenchLanguage).?(French.text(s)).|(s)

    // One pixel of a map image (r, g, b, alpha), drawn with its top left corner at (ix, iy) and scaled by k; empty off the image
    lazy val probe = {
        val c = dom.document.createElement("canvas").asInstanceOf[dom.html.Canvas]
        c.width = 1
        c.height = 1
        c.getContext("2d").asInstanceOf[dom.CanvasRenderingContext2D]
    }

    def pixelAt(key : String, x : Double, y : Double, ix : Double = 0, iy : Double = 0, k : Double = 1) : $[Int] =
        if (resources.images.has(key).not) $ else {
            val img = resources.images.get(key)
            val px = ((x - ix) / k).floor
            val py = ((y - iy) / k).floor

            if (img.complete.not || px < 0 || py < 0 || px >= img.naturalWidth || py >= img.naturalHeight) $ else {
                probe.clearRect(0, 0, 1, 1)
                probe.drawImage(img, px, py, 1, 1, 0, 0, 1, 1)
                val d = probe.getImageData(0, 0, 1, 1).data
                $(d(0), d(1), d(2), d(3))
            }
        }

    // What a tap at (x, y) on the map hits on water: a flooded clearing (its flood image), else the map's water mask
    // (map-water, a quarter of the map's size, made by root/tools/water-masks.py: red for the river or lake, blue for scenery)
    def waterAt(x : Double, y : Double) : Option[Any] =
        barrenAt(x, y).?("view-map-rules" : Any).orElse(game.flooded.%(c => waterFlood(c, x, y)).headOption./(c => ("view-water", c) : Any).orElse {
            pixelAt(mapid + "map-water", x, y, 0, 0, 4) match {
                case l if l.num < 4 || l(3) <= 64 => None
                case l if l(0) > 128 => Some(("view-water", "river"))
                case l if l(2) > 128 => Some(("view-water", "scenery"))
                case _ => None
            }
        })

    // Whether (x, y) is on a Wastelands barren trail, with its rules on: tapping one shows the map's rules
    def barrenAt(x : Double, y : Double) : Boolean = OutsidersMaps.water(game) && WastelandsBoard.barren.exists { case (a, b) =>
        val (ax, ay) = center(a)
        val (bx, by) = center(b)
        val dx = bx - ax
        val dy = by - ay
        val len = math.sqrt(dx * dx + dy * dy)
        val t = ((x - ax) * dx + (y - ay) * dy) / len
        val d = ((x - ax) * dy - (y - ay) * dx).abs / len
        t > 180 && t < len - 180 && d < 45
    }

    // Whether (x, y) is on the flood image drawn over a flooded clearing (drawRule)
    def waterFlood(c : Clearing, x : Double, y : Double) : Boolean = {
        val (cx, cy) = center(c)

        val p : $[Int] = c match {
            case TidalBoard.HouseBoat => pixelAt(mapid + "flood-north", x, y)
            case TidalBoard.Stilts => pixelAt(mapid + "flood-south-east", x, y)
            case TidalBoard.Wetlands => pixelAt(mapid + "flood-south-west", x, y)
            case c if game.board == MarshBoard =>
                val key = mapid + "flood-" + c.name.toLowerCase
                val w = if (resources.images.has(key)) resources.images.get(key).naturalWidth else 0
                if (w > 0) pixelAt(key, x, y, cx - 180, cy - 180, 360.0 / w) else $
            case _ => $
        }

        p.lift(3).exists(_ > 64)
    }

    def mapTap(cx : Double, cy : Double) {
        val rect = map.node.getBoundingClientRect()
        val (tx, ty, sc, dw, dh, bw) = mapTransform
        val k = bw / rect.width
        val x = ((cx - rect.left) * k - tx) / sc - dw
        val y = ((cy - rect.top) * k - ty) / sc - dh

        // Tapping a card pile, a landmark or a hireling's piece first, then a clearing, then a forest a choice is about,
        // then the water: a tap on a clearing never shows the water's info, even with no choice about it, as the river runs
        // through its clearings (2026-11-27: a river clearing tapped for an action brought up "river" instead), and a forest
        // that can be tapped is under the water's info too (2026-11-27: a Knaves move into Witchwood, by the river, couldn't be tapped)
        pileTargets.find { case (px, py, pw, ph, _) => x >= px && x < px + pw && y >= py && y < py + ph }./ { case (_, _, _, _, target) => target } match {
            case Some(target) => onClick(target)
            // with no choice about it, a clearing or a forest shows what is in it, the water before a forest (2026-11-30, asked for)
            case None => clearingAt(x, y) match {
                case Some(c) if tappable.has(c) || tapMarked.has(c) => tapClearing(c)
                case Some(c) => onClick(("view-region", c))
                case None => forestAt(x, y) match {
                    case Some(f) if tappable.has(f) || tapMarked.has(f) => tapClearing(f)
                    case f => waterAt(x, y).orElse(f./(f => ("view-region", f))).foreach(onClick)
                }
            }
        }
    }

    def mapHover(cx : Double, cy : Double) {
        val rect = map.node.getBoundingClientRect()
        val (tx, ty, sc, dw, dh, bw) = mapTransform
        val k = bw / rect.width
        val x = ((cx - rect.left) * k - tx) / sc - dw
        val y = ((cy - rect.top) * k - ty) / sc - dh

        map.node.style.cursor = clearingAt(x, y).orElse(forestAt(x, y)).exists(tappable.has).?("pointer").|("default")
    }

    // Pinch, wheel and drag on the map (PanZoom in grey.scala, the same in every game); a tap that didn't move the map
    // picks as before. Redrawn at most once a frame, as the map takes a while to draw
    var viewDrawPending = false

    object mapPanZoom extends PanZoom(map.node) {
        def zoomBase = viewZoomBase
        def zoomBase_=(z : Double) { viewZoomBase = z }
        def dX = viewDX
        def dX_=(d : Double) { viewDX = d }
        def dY = viewDY
        def dY_=(d : Double) { viewDY = d }

        def zoomMin : Double = 0
        def zoomMax : Double = math.log(4) / math.log(1.0007)

        def scene(c : XY, zoom : Double, dx : Double, dy : Double) : |[XY] = {
            val rect = node.getBoundingClientRect()
            val (_, _, _, dw, dh, bw) = mapTransform
            val (tx, ty, sc) = viewTransform(zoom, dx, dy)
            val k = bw / rect.width.max(1)
            |(XY(((c.x - rect.left) * k - tx) / sc - dw, ((c.y - rect.top) * k - ty) / sc - dh))
        }

        def redraw() {
            if (viewDrawPending.not) {
                viewDrawPending = true
                dom.window.requestAnimationFrame { (_ : Double) =>
                    viewDrawPending = false
                    drawMap()
                }
            }
        }

        def tap(c : XY) { mapTap(c.x, c.y) }
        override def hover(c : XY) { mapHover(c.x, c.y) }
    }

    mapPanZoom.attach()

    // Clearings on the map choose (asked for on 2026-11-26): a clearing a current choice is about is outlined, and tapping it
    // takes that choice, as its button would; when several choices are about it, it is marked and the next button carries on with it.
    // The buttons stay for every choice. A choice's clearings are its own fields (a clearing, or a list or option of them),
    // not those of what follows it; a clearing every choice shares (the one moved from) doesn't pick between them

    // The clearing at (x, y) on the map, within its printed circle and a little more
    def clearingAt(x : Double, y : Double) : |[Clearing] =
        game.clearings.but(LegendSpace)./(c => c -> center(c)).%{ case (_, (cx, cy)) => (cx - x) * (cx - x) + (cy - y) * (cy - y) < 230 * 230 }
            .sortBy { case (_, (cx, cy)) => (cx - x) * (cx - x) + (cy - y) * (cy - y) }.headOption./(_._1)

    // The forest at (x, y) on the map: anywhere in its woods (2026-11-30, asked for; it was only the small patch of the
    // map-regions image round its centre, the size of its name on the Marsh and the Mountain): the region of the map-regions
    // image its centre is in, else the forest whose clearings, taken in turn round its centre, enclose the point (the
    // nearest centre if several do), else, on the map's edge where the woods run past the clearings, the nearest forest
    // centre within 450 pixels
    def forestAt(x : Double, y : Double) : |[Forest] = {
        val px = x.toInt
        val py = y.toInt
        if (px < 0 || py < 0 || px >= place.length || py >= place(0).length)
            None
        else {
            val forests = game.board.forests

            def dist(f : Forest) = center(f).use { case (cx, cy) => math.hypot(x - cx, y - cy) }

            def encloses(f : Forest) : Boolean = {
                val (fx, fy) = center(f)
                val around = game.board.fromForest(f)./(center).sortBy { case (cx, cy) => math.atan2(cy - fy, cx - fx) }
                around.num >= 3 && {
                    var inside = false
                    around.indices.foreach { i =>
                        val (ax, ay) = around(i)
                        val (bx, by) = around((i + 1) % around.num)
                        if ((ay > y) != (by > y) && x < ax + (bx - ax) * (y - ay) / (by - ay + 0.0))
                            inside = !inside
                    }
                    inside
                }
            }

            forests.find { f =>
                val (cx, cy) = center(f)
                cx >= 0 && cy >= 0 && cx < place.length && cy < place(0).length && place(cx)(cy) == place(px)(py)
            }
            .orElse(forests.%(encloses).some./(_.minBy(dist)))
            .orElse(forests.some./(_.minBy(dist)).%(f => dist(f) < 450))
        }
    }

    // A choice's own clearings (and forests, which a move can go to): those it names one by one, and those in its lists
    def ownClearings(a : Any) : ($[Region], $[Region]) = a match {
        case p : Product =>
            val ff = p.productIterator.$
            (ff./~{
                case c : Clearing => $(c)
                case f : Forest => $(f)
                case Some(c : Clearing) => $(c)
                case Some(f : Forest) => $(f)
                case _ => $()
            }, ff./~{
                case l : List[_] => l.collect { case c : Clearing => c : Region; case f : Forest => f : Region }
                case _ => $()
            })
        case _ => ($, $)
    }

    // The choices that can be taken from the map: not information, not unavailable, not a number to set or several to pick
    def mapChoices : $[UserAction] = (lastThen != null).??(lastActions.%{
        case _ : Info | _ : Hidden | _ : Cancel | _ : Extra[_] | _ : HalfExplode => false
        case _ => true
    })

    // Each choice with the clearings that pick it: the ones it names, less those every choice names (how many to move from
    // one clearing to another is left to the buttons, as is a choice alone in naming a clearing, an ambush card beside Skip),
    // and the ones in its lists (a menu's "where")
    def tapKeys : $[(UserAction, $[Region], $[Region])] = {
        val l = mapChoices./{ a =>
            val (s, ll) = ownClearings(a)
            if (s.any || ll.any) (a, s, ll) else ownClearings(a.unwrap).use { case (s, ll) => (a, s, ll) }
        }
        val named = l.%(_._2.any)
        val common = (named.num > 1).??(named./(_._2).reduce(_ intersect _))
        // a list counts only for a choice that opens more choices (Move, Battle, Build): one that is taken at once (a suit,
        // a card) is not picked by a clearing that happens to be in its list
        // a choice alone on offer (Battle in Fen beside Cancel, Raze in Fen) is picked by its clearing too (2026-11-27)
        val alone = l.num == 1
        // a choice that is only its clearings (a setup pick of two starting clearings, the Keepers') counts by its list too
        val keys = l./{ case (a, s, ll) => (a, (named.num > 1 || alone).??(s.diff(common)), (a.isSoft || regionPick(a)).??(ll)) }
        keys
    }

    // Whether a choice names only its clearings (and its faction): the Keepers' "starts in Bayou, Cattail" (2026-12-09: setup
    // couldn't be picked on the map, as a list counted only for a choice that opens more choices)
    def regionPick(a : UserAction) : Boolean = a.isSoft.not && (a.unwrap match {
        case p : Product =>
            val ff = p.productIterator.$
            ff.exists { case l : List[_] => l.any && l.forall(_.isInstanceOf[Region]); case _ => false } && ff.forall {
                case _ : Faction => true
                case _ : Region => true
                case l : List[_] => l.forall(_.isInstanceOf[Region])
                case _ => false
            }
        case _ => false
    })

    def tapChoices(c : Region) : $[UserAction] = {
        val k = tapKeys
        // with a clearing marked, a tap on another picks the clearing-only choices holding both (the second starting clearing)
        val paired = tapMarked.%(_ != c)./~(m => k.%(x => regionPick(x._1) && x._3.has(m) && x._3.has(c))./(_._1))
        // a choice naming the clearing, and one opening more choices with it in its list (Move from it, beside Recruit and
        // Battle there): 2026-12-15, a Council's revealed card offered Recruit, Battle and Assemble in Marsh and no Move
        paired.some.|(k.%(x => x._2.has(c) || x._3.has(c))./(_._1))
    }

    def tappable : $[Region] = {
        val k = tapKeys
        k./~(_._2).distinct.some.|(k./~(_._3).distinct)
    }

    // After a tap took a choice that opens more choices (Move, Battle, Build), the next one about the same clearing is taken too
    var tapFollow : |[Region] = None

    // The clearing tapped when several choices are about it (Battle or Move there): marked on the map, and the button
    // pressed next carries on with it, so it isn't tapped twice. No list over the map: the buttons are the list
    var tapMarked : |[Region] = None

    // A tap takes a choice at once only where every choice asks the same question (where to move, which clearing to
    // place in); in a menu of different actions (Battle, Build Sawmill, Recruit) it only marks the clearing, so a tap
    // never spends anything by itself
    def tapClearing(c : Region) {
        val same = tapKeys.%(k => k._2.any || k._3.any)./(_._1.question(game).text).distinct.num == 1

        tapChoices(c) match {
            // a choice that only opens more choices (Battle there: which enemy) spends nothing, so a tap takes it even in a
            // menu of other actions (2026-12-09: Faithful Retainer's Battle in Cattail, beside a Delve, only marked the clearing
            // and the next tap unmarked it); so does a second tap on a marked clearing with one choice left
            case List(a) if same || a.isSoft || tapMarked.has(c) => takeFromMap(a, c)
            case Nil =>
            case _ =>
                val again = tapMarked.has(c)
                tapMarked = again.not.?(c)
                tapFollow = tapMarked
                showTapped()
                drawMap()
        }
    }

    // The action pane while a clearing is marked: only the choices about it, then "All Choices", so the next tap on the
    // pane takes one (2026-12-02: a Council's Protection Racket offered Recruit, Battle and Assemble in the clearing tapped,
    // and the tap only marked it, with every choice of the menu still listed under the map)
    def showTapped() {
        val then = lastThen

        if (then == null)
            return

        tapMarked match {
            case Some(c) =>
                val l = tapChoices(c)

                asker.zask(convertActions(lastSelf, l, then) :+ ZBasic(Empty, "All Choices".hlb, () => {
                    tapMarked = None
                    tapFollow = None
                    showTapped()
                    drawMap()
                }))(resources)

            case None =>
                asker.zask(convertActions(lastSelf, lastActions, then))(resources)
        }
    }

    // As if its button were pressed
    def takeFromMap(a : UserAction, c : Region) {
        val then = lastThen

        if (then == null || lastActions.has(a).not)
            return

        overlayPane.invis()
        overlayPane.clear()

        lastThen = null
        lastActions = $
        lastActionsOffset = 0
        lastActionsChosen = None
        lastWaiting = $

        tapFollow = a.isSoft.?(c)

        asker.clear()

        then(a)
    }

    // A failure drawing the map (seen only on iPhones, Ground and Might, 2026-10-16) must not stop the rest of the
    // update: drawMap is the last step of updateStatus, so an exception left the action pane and the menu (and its
    // Report a Bug) empty. It is logged instead, where Report a Bug collects it.
    // Once the game is under way the ruins are drawn only when someone can use them: the Vagabond, the Hundreds,
    // the Brigand hireling, or the Knaves' Adventurer (who draws a card for acclaim at a ruin; Air of Conquest, 2026-10-31)
    def ruinsHidden = (game.turn > 0) && factions.of[Hero].none && factions.of[Horde].none && game.hirelings.has(Brigand).not &&
        factions.of[Knaves].%(game.states.contains).forall(_.captains.has(KnaveAdventurer).not)

    def drawMap() {
        try {
            drawMapUnsafe()

            // the images the browser couldn't load or decode, skipped by the broken-images script in index.html
            val broken = scalajs.js.Dynamic.global.selectDynamic("hrfBrokenImages").asInstanceOf[scalajs.js.UndefOr[scalajs.js.Array[String]]].toOption./(_.toList).|(Nil)

            if (broken.any)
                mapNote($("Images that failed to load: " + broken.mkString(", ")))
        }
        catch {
            case e : Throwable =>
                val stack = e match {
                    case scalajs.js.JavaScriptException(x) => ("" + x.asInstanceOf[scalajs.js.Dynamic].stack).split("\n").$
                    case _ => e.getStackTrace.$./(_.toString)
                }

                val lines = ("Map drawing failed: " + e) +: stack.take(12)./(_.replaceAll("https?://[^ ()]*/", ""))

                dom.console.error(lines.mkString("\n"))

                mapNote(lines)
        }
    }

    // A note across the top of the map, so a screenshot shows what went wrong on a phone without a console
    def mapNote(lines : $[String]) {
        try {
            val canvas = map.node.querySelector("canvas").asInstanceOf[dom.html.Canvas]

            if (canvas != null) {
                val g = canvas.getContext("2d").asInstanceOf[dom.CanvasRenderingContext2D]
                val size = (canvas.width / 45).max(10)
                val top = size * 2

                g.setTransform(1, 0, 0, 1, 0, 0)
                g.globalAlpha = 1.0
                g.fillStyle = "rgba(0, 0, 0, 0.75)"
                g.fillRect(0, top, canvas.width, size * 1.3 * (lines.num + 1))
                g.fillStyle = "#ffffff"
                g.font = size + "px monospace"
                g.textBaseline = "top"
                lines.indexed.foreach { (l, i) => g.fillText(l, size / 2, top + size / 2 + i * size * 1.3, canvas.width - size) }
            }
        }
        catch { case _ : Throwable => }
    }

    // a tournament game before its map is picked in the draft (TournamentDraft): no map yet, just a word on it
    def drawPendingMap() {
        val width = (map.node.clientWidth * dom.window.devicePixelRatio).round.toInt.max(1)
        val height = (map.node.clientHeight * dom.window.devicePixelRatio).round.toInt.max(1)

        val b = map.get(width, height)

        b.canvas.style.width = "100%"
        b.canvas.style.height = "100%"

        val g = b.context
        g.setTransform(1, 0, 0, 1, 0, 0)
        g.clearRect(0, 0, b.width, b.height)

        val size = (b.width / 24).max(12)
        g.fillStyle = "#c0c0c0"
        g.font = size + "px sans-serif"
        g.textAlign = "center"
        g.textBaseline = "middle"
        g.fillText(translate("The map is picked in the tournament draft"), b.width / 2, b.height / 2, b.width - size)
    }

    // the most pixels the map's canvas gets (iOS Safari's limit for one canvas is 16,777,216)
    val mapCanvasPixels = 16000000.0

    def drawMapUnsafe() {
        if (game.mapPending) {
            drawPendingMap()
            return
        }

        // The map images may still be loading (slow connections, phones);
        // retry instead of leaving the map blank until the next update
        if (resources.images.get(mapid + "map").complete.not || resources.images.get(mapid + "map-regions").complete.not) {
            resources.images.incomplete = $

            setTimeout(200)(drawMap())

            return
        }

        val bitmap = {
            val width = map.node.clientWidth * dom.window.devicePixelRatio
            val height = map.node.clientHeight * dom.window.devicePixelRatio

            // twice the screen's pixels, but no more than a phone or tablet's browser gives a canvas: past that (16.7 million
            // pixels in iOS Safari) the canvas stays blank, with no error, so the map and the note of mapNote are both gone
            // (Tournament 1 Table C, 2026-11-21: a player saw a blank map once the Gorge was picked)
            val upscale = 2.0.min(math.sqrt(mapCanvasPixels / (width * height).max(1)))

            val b = map.get((width * upscale).round.toInt.max(1), (height * upscale).round.toInt.max(1))

            b.canvas.style.width = "100%"
            b.canvas.style.height = "100%"

            b
        }

        pieces.flush()

        if (false)
            if (layers.clearings.empty) {
                if (game.clearings.forall(game.mapping.contains)) {
                    game.clearings.foreach { c =>
                        val p = regions.center(c)
                        val dx = c.name.length * 12 + 38

                        val nm = c.name.replace(' ', '-') + "-" + game.mapping(c).single.|(game.mapping(c).head)

                        if (callbacks.settings.has(hrf.GameFontFace) && resources.images.has("clearing-name-luminari-" + nm))
                            layers.clearings.add(sprite("clearing-name-luminari-" + nm))(p.x - 240, p.y + 160)
                        else
                            layers.clearings.add(sprite("clearing-" + nm))(p.x - 240, p.y + 165)

                        layers.clearings.add(sprite("clearing-suit-" + game.mapping(c).head))(p.x + dx - 30, p.y + 165)
                        layers.clearings.add(sprite("clearing-suit-" + game.mapping(c).head))(p.x - dx - 30, p.y + 165)
                    }
                }
            }

        if (false)
            game.clearings.foreach { c =>
                val p = regions.center(c)

                (factions ++ game.unhired ++ DarkDeckExpansion.plague).foreach { f =>
                    if (game.states.contains(f))
                    if (f.rules(c)) {
                        f match {
                            case f : WarriorFaction =>
                                val r = DrawItem(c, f, f.warrior, p.x.~, p.y.~, 4.5).rect
                                layers.clearings.add(sprite(r.key).use(x => x.copy(images = x.images./(i => i.copy(alpha = 0.28)))))(r.x, r.y + 150)
                                layers.clearings.add(sprite(r.key).use(x => x.copy(images = x.images./(i => i.copy(alpha = 0.28)))))(r.x, r.y + 150+50)

                            case f : Hero =>

                            case _ => println("non-warrior faction rule")
                        }
                    }
                }
            }

        val g = bitmap.context
        g.setTransform(1, 0, 0, 1, 0, 0)

        g.clearRect(0, 0, bitmap.width, bitmap.height)

        val d = (game.board == AutumnBoard).?(0).|(12)
        val dw = d
        val dh = d

        if (bitmap.height < bitmap.width || true) {
            if ((dw + mp.width + dw) * bitmap.height < bitmap.width * (dh + mp.height + dh))
                mapFit = ((bitmap.width - (dw + mp.width + dw) * bitmap.height / (dh + mp.height + dh)) / 2, 0.0, 1.0 * bitmap.height / (dh + mp.height + dh), bitmap.width.toDouble, bitmap.height.toDouble)
            else
                mapFit = (0.0, (bitmap.height - (dh + mp.height + dh) * bitmap.width / (dw + mp.width + dw)) / 2, 1.0 * bitmap.width / (dw + mp.width + dw), bitmap.width.toDouble, bitmap.height.toDouble)

            // the player's zoom and pan over the whole map
            clampView()

            val (tx, ty, sc) = viewTransform(viewZoom, viewDX, viewDY)

            g.translate(tx, ty)
            g.scale(sc, sc)

            mapTransform = (tx, ty, sc, dw.toDouble, dh.toDouble, bitmap.width.toDouble)

            g.translate(dw, dh)
        }
        else {
            g.translate(bitmap.width, 0)
            g.rotate(math.Pi / 2)

            if ((dw + mp.width + dw) * bitmap.width < bitmap.height * (dh + mp.height + dh)) {
                g.translate((bitmap.height - (dw + mp.width + dw) * bitmap.width / (dh + mp.height + dh)) / 2, 0)
                g.scale(1.0 * bitmap.width / (dh + mp.height + dh), 1.0 * bitmap.width / (dh + mp.height + dh))
            }
            else {
                g.translate(0, (bitmap.width - (dh + mp.height + dh) * bitmap.height / (dw + mp.width + dw)) / 2)
                g.scale(1.0 * bitmap.height / (dw + mp.width + dw), 1.0 * bitmap.height / (dw + mp.width + dw))
            }
            g.translate(dw, dh)
        }

        if (deadmp == null && currentGame.ui.graveyard) {
            deadmp = new Bitmap(mp.width, mp.height)
            deadmp.context.drawImage(mp, 0, 0)

            val q = deadmp.context.getImageData(0, 0, deadmp.width, deadmp.height)

            var i = 0
            while (i < q.width) {
                var j = 0
                while (j < q.height) {
                    val p = (j * q.width + i) * 4

                    val r = q.data(p + 0)
                    val g = q.data(p + 1)
                    val b = q.data(p + 2)

                    q.data(p + 0) = (r * 0.30 + g * 0.59 + b * 0.11).round.toInt
                    q.data(p + 1) = (r * 0.30 + g * 0.59 + b * 0.11).round.toInt
                    q.data(p + 2) = (r * 0.30 + g * 0.59 + b * 0.11).round.toInt

                    j += 1
                }

                i += 1
            }

            deadmp.context.putImageData(q, 0, 0)
        }

        if (currentGame.ui.graveyard)
            g.drawImage(deadmp.canvas, 0, 0)
        else
            g.drawImage(mp, 0, 0)

        // the forest names are kept clear too: relics, Knaves, the Vagabond and the rest in a forest are placed off them
        // (2026-11-29: they covered the names)
        val overlays = overlayRects ++ forestNameRects

        // The Mountain map's closed paths, loaded with the map's own prefix like its other images
        game.rubble.foreach { case (from, to) =>
            val pp = $(mapid + "rubble-" + from.name + "-" + to.name, mapid + "rubble-" + to.name + "-" + from.name)
            pp.%(resources.images.has).take(1)./(p => g.drawImage(resources.images.get(p), 0, 0))
        }

        if (highlight.any) {
            def extractClearings(o : Any) : $[Clearing] = o match {
                case c : Clearing => $(c)
                case v : Option[_] => extractClearings(v.$)
                case l : List[_] => l.flatMap(extractClearings)
                case p : Product => p.productIterator.flatMap(extractClearings).$
                case _ => $()
            }

            val l = extractClearings(highlight.get)

            if (l.num == 2) {
                val pp = $(mapid + "path-" + l(0).name + "-" + l(1).name, mapid + "path-" + l(1).name + "-" + l(0).name)
                pp.%(resources.images.has).take(1).foreach(p => g.drawImage(resources.images.get(p), 20, 20))
            }

            l.foreach { c =>
                g.globalAlpha = 1.0
                val (x, y) = center(c)
                g.drawImage(resources.images.get("clearing-highlight-placement"), x - 300, y - 300)
            }
        }

        val hhh =
            if (game.over.none)
                game.highlights./~(x => $(x, x)).reverse.zip($(1.0)).reverse
            else
                game.highlights.% {
                    case MoveHighlight(_, _) => currentGame.ui.movements
                    case BattleHighlight(_) => currentGame.ui.battles
                    case NukeHighlight(_) => currentGame.ui.nukes
                    case _ => false
                }./((_, 1.0))

        hhh.foreach { h =>
            g.globalAlpha = h._2
            h._1 match {
                case PlaceHighlight(l) =>
                    l.foreach { c =>
                        val (x, y) = center(c)
                        g.drawImage(resources.images.get("clearing-highlight-placement"), x - 300, y - 300)
                    }
                case BattleHighlight(c) =>
                    val (x, y) = center(c)
                    g.drawImage(resources.images.get("clearing-highlight-battle"), x - 300, y - 300)
                case MoveHighlight(from, to) =>
                    val pp = $(mapid + "path-" + from.name + "-" + to.name, mapid + "path-" + to.name + "-" + from.name)
                    pp.%(resources.images.has).take(1)./{ p => g.drawImage(resources.images.get(p), 20, 20) }
                case _ =>
            }
        }

        def drawRule() {
            // the Deep Woods with the Settling rules: each clearing as printed while unsettled, or the tile drawn for it
            if (OutsidersMaps.settling(game))
                DeepWoodsBoard.number.foreach { case (c, n) =>
                    val (x, y) = center(c)
                    val img = resources.images.get(mapid + game.settled.get(c)./("tile-" + _).|("unsettled-" + n))

                    if (img.complete)
                        g.drawImage(img, x - 176, y - 176)
                }

            game.flooded.foreach { c =>
                c @@ {
                    case TidalBoard.HouseBoat => g.drawImage(resources.images.get(mapid + "flood-north"), 0, 0)
                    case TidalBoard.Stilts => g.drawImage(resources.images.get(mapid + "flood-south-east"), 0, 0)
                    case TidalBoard.Wetlands => g.drawImage(resources.images.get(mapid + "flood-south-west"), 0, 0)
                    case c if game.board == MarshBoard =>
                        val (x, y) = center(c)
                        g.drawImage(resources.images.get(mapid + "flood-" + c.name.toLowerCase), x - 180, y - 180, 360, 360)
                    case c =>
                        val (x, y) = center(c)
                        g.drawImage(resources.images.get(mapid + "flood"), x - 248 - 40, y - 213 + 10 - (c != TidalBoard.HouseBoat).??(30))
                }
            }

            if (game.clearings.forall(game.mapping.contains)) {
                // Homeland Lilypad Diaspora: frog clearings in the faction's color
                val hl = factions.of[InvasiveEEE].any

                game.clearings.foreach { c =>
                    val (x, y) = center(c)
                    val dx = c.name.length * 12 + 38

                    // the name (60 pixels tall) goes under the clearing, or just above the score tracker if it would cover it
                    val ny = nameOverTrack(x, y + 165, dx + 70)

                    val nmn = c.name.replace(' ', '-')
                    val nmi = resources.images.get(mapid + "clearing-name-" + nmn)
                    // the tint names list the suits in Fox, Rabbit, Mouse, Frog order (a landmark can add one before the clearing's own)
                    val stn = game.mapping(c).distinct.sortBy(s => $[BaseSuit](Fox, Rabbit, Mouse, Frog).indexOf(s))./(_.name).join("-")

                    val stk = "text-tint:" + stn + (hl && game.mapping(c).has(Frog)).??("-hl")

                    // Marsh: a clearing without a suit (until its landmark is placed) gets an untinted name,
                    // and so does a mix of suits with no tint image, rather than stopping the whole map
                    if (stn == "" || resources.images.has(stk).not) {
                        if (nmi.complete)
                            g.drawImage(nmi, x - 240, ny)
                    }
                    else {
                        val sti = resources.images.get(stk)

                        if (nmi.complete && sti.complete) {
                            val nmt = new Bitmap(nmi.width, nmi.height)
                            nmt.context.drawImage(nmi, 0, 0)

                            nmt.context.globalCompositeOperation = "multiply"
                            nmt.context.drawImage(sti, 0, 0)

                            nmt.context.globalCompositeOperation = "destination-in"
                            nmt.context.drawImage(nmi, 0, 0)

                            g.drawImage(nmt.canvas, x - 240, ny)
                        }
                    }

                    val suits = game.mapping(c)

                    suits.indexed.foreach { (s, n) =>
                        val si = resources.images.get("clearing-suit-" + s + (hl && s == Frog).??("-hl"))
                        g.drawImage(si, x - 30 + dx + 40 * n + (n > 0).??(5) + (n > 2).??(5), ny)
                        g.drawImage(si, x - 30 - dx - 40 * n - (n > 0).??(5) - (n > 2).??(5), ny)
                    }

                    val offs = game.original(c).diff(suits)

                    offs.indexed.foreach { (s, i) =>
                        val n = i + suits.num
                        g.drawImage(resources.images.get("clearing-suit-" + s + "-off"), x - 30 + dx + 40 * n + (n > 0).??(10) + (n > 2).??(5), ny)
                        g.drawImage(resources.images.get("clearing-suit-" + s + "-off"), x - 30 - dx - 40 * n - (n > 0).??(10) - (n > 2).??(5), ny)
                    }

                    val rulers = (factions ++ game.unhired ++ DarkDeckExpansion.plague).%(game.states.contains).%(_.rules(c))

                    if (callbacks.settings.has(FlagRule)) {
                        // A clearing nobody rules gets a bare pole
                        val w = flagWidth
                        val h = flagHeight
                        val (fx, fy) = flagSpots.get(c).|((x, y + h / 2))

                        if (rulers.none)
                            g.drawImage(resources.images.get("flag-pole"), fx - w / 2, fy - h, w, h)

                        rulers.indexed.foreach { (f, i) =>
                            flag(f).foreach { b =>
                                g.drawImage(b.canvas, fx - w / 2 + (i * 2 - rulers.num + 1) * w / 2, fy - h, w, h)
                            }
                        }
                    }

                    rulers.foreach { f =>
                        {
                            f match {
                                case f : WarriorFaction =>
                                    if (callbacks.settings.has(ShowRule)) {
                                        val r = DrawItem(c, f, f.warrior, x, y, 4.5).rect
                                        g.globalAlpha = 0.28
                                        g.drawImage(resources.images.get(r.key), r.x, r.y + 150, r.width, r.height)
                                        g.globalAlpha = 1.0
                                    }

                                case f : Hero =>
                                    if (callbacks.settings.has(ShowRule)) {
                                        val r = DrawItem(c, f, Vagabond, x, y, 4.5).rect
                                        g.globalAlpha = 0.28
                                        g.drawImage(resources.images.get(r.key), r.x, r.y + 150, r.width, r.height)
                                        g.globalAlpha = 1.0
                                    }

                                case _ => println("non-warrior faction rule")
                            }
                        }
                    }
                }
            }
        }

        g.globalAlpha = currentGame.ui.graveyard.?(0.5).|(1.0)

        val nowoods = (game.turn > 0) && factions.of[Hero].none && factions.of[Expedition].none && factions.of[OldExpedition].none && factions.of[CommonAbduct].none && hirelings.has(TheExile).not

        // the Marsh has no woods overlay, and the maps with forest names (drawForestNames) skip theirs, which only
        // printed the old names (or the Gorge's compass letters) and showed them twice
        if (nowoods.not && forestNames.not && resources.images.has(mapid + "map-woods"))
            g.drawImage(resources.images.get(mapid + "map-woods"), 0, 0)

        var saved = oldPositions
        oldPositions = $

        var draws : $[DrawItem] = $

        if (currentGame.states.contains(HighwayBandits)) {
            val h = HighwayBandits
            h.paths.rights.filter(r => h.present(r)).foreach { case p : PathBetween =>
                val (x, y) = game.board.mid(p.a, p.b)
                draws :+= DrawItem(p, h, Bandit, x, y + 20)
            }
        }

        if (currentGame.states.contains(XC)) {
            val h = XC
            h.growth.foreach { case (a, b) =>
                val (x, y) = game.board.mid(a, b)
                draws :+= DrawItem(PathBetween(a, b), h, Growth, x, y + 20)
            }
        }

        val noruins = ruinsHidden

        // How many warriors each stacked warrior figure stands for
        val stacks = mutable.Map[(Region, Faction, Piece), Int]()

        mapRegions.foreach { r =>
            var fixed : $[DrawItem] = $
            var tofix : $[DrawItem] = $
            var all : $[DrawItem] = $
            var sticking : $[DrawItem] = $
            var free : $[DrawItem] = $

            val (unruins, shown) = currentGame.ui.graveyard.?(game.graveyard.get(r).|(Nil)).|(game.displayRegion(r)).partition(_.piece.is[Ruins] && noruins)

            // Warriors of the same faction and kind in a region are drawn as one figure with a count,
            // unless the Separate Warriors setting is on
            val (warriors, others) = shown.partition(_.piece.is[Warrior] && callbacks.settings.has(SeparateWarriors).not)
            val kinds = warriors./(w => (w.faction, w.piece)).distinct

            kinds.foreach { case (f, p) =>
                val n = warriors.count(w => w.faction == f && w.piece == p)
                if (n > 1)
                    stacks((r, f, p)) = n
            }

            val figures = others ++ kinds./{ case (f, p) => warriors.find(w => w.faction == f && w.piece == p).get }

            var gates = OutsidersMaps.gates(r)(game).|(game.board.slots.get(r).|(Nil)).take(r.as[Clearing].?(game.slots)).drop(unruins.num)

            figures.foreach { p =>
                p.piece match {
                    case Keep =>
                        val (x, y) = center(r)
                        fixed :+= DrawItem(r, p.faction, p.piece, x, y)
                    case Ferry if AutumnBoard.clearings.contains(r) || LakeBoard.clearings.contains(r) =>
                        val (x, y) = game.board.port(r)(game.flooded)
                        fixed :+= DrawItem(r, p.faction, p.piece, x, y)
                    case Tower if r == MountainBoard.Pass =>
                        val (x, y) = (1127, 1014)
                        fixed :+= DrawItem(r, p.faction, p.piece, x, y)
                    case BirdsongTower if r == MountainBoard.Pass && game.board == MountainBoard =>
                        // on the Tower's spot, as it takes the Tower's place
                        val (x, y) = (1127, 1014)
                        fixed :+= DrawItem(r, p.faction, p.piece, x, y)
                    case _ =>
                        saved.find(o => o.region == r && o.piece == p.piece && o.faction == p.faction) match {
                            case Some(o) if o.rect.key == DrawItem(r, p.faction, p.piece, 0, 0).rect.key =>
                                p.piece match {
                                    case b : Building =>
                                        fixed +:= o
                                        saved = saved.but(o)
                                        gates = gates.but((o.x, o.y))
                                    case _ if overlays.exists(r => overlap(o.rect, r) > 0) =>
                                        free +:= DrawItem(r, p.faction, p.piece, 0, 0)
                                        saved = saved.but(o)
                                    case _ =>
                                        sticking +:= o
                                        saved = saved.but(o)
                                }
                            case _ =>
                                p.piece match {
                                    case b : Building =>
                                        tofix +:= DrawItem(r, p.faction, p.piece, 0, 0)
                                    case _ =>
                                        free +:= DrawItem(r, p.faction, p.piece, 0, 0)
                                }
                        }
                }
            }

            while (tofix.any && gates.any) {
                val f = tofix.head
                val (x, y) = gates.head

                fixed :+= f.copy(x = x, y = y)

                tofix = tofix.drop(1)
                gates = gates.drop(1)
            }

            if (r.is[Clearing] && game.clearings.contains(r)) {
                gates.foreach { case (x, y) =>
                    fixed :+= DrawItem(r, Neutral, FreeBuildingSlot, x, y)
                }
            }

            free ++= tofix

            if (free.num > 3) {
                free = free ++ sticking
                sticking = $
            }

            def rank(d : DrawItem) = d.piece match {
                case Wood => 0
                case w : Warrior => 1
                case t : Token => 2
                case p : Pawn => 3
                case b : Building => 5
            }

            val (px, py) = center(r)

            if (callbacks.settings.has(FlagRule) && r.is[Clearing] && game.clearings.contains(r))
                flagSpots(r) = findFlagSpot(px, py, fixed, overlays)
            else
                flagSpots -= r

            val flag = flagSpots.get(r)./((flagRect _).tupled)

            // a named forest's region is a small patch round its name (90 to 120 pixels across on the Marsh and the Mountain, and
            // not always under the name), so its pieces go in a column through the name, as close to it as they fit, above first; the costs below
            // keep them off it: out to the sides they looked to be in the next clearing (2026-11-29: the Knaves in the Mountain's
            // Sequoia, beside Pass)
            val nameSpot = r.as[Forest].$.%(_ => forestNames).%(_.label.any)./(forestNameSpot).headOption

            val column = nameSpot.$./~ { case (lx, ly) =>
                for (dx <- $(-40, -20, 0, 20, 40); dy <- -165.to(165, 15).$) yield (lx + dx, ly + dy)
            }

            // and off the clearings' names, with some room beside them
            val clearingNames = column.any.??(clearingNameRects./(o => o.copy(x = o.x - 100, width = o.width + 200)))

            // and in the woods: off the clearings round the forest and the paths between them, taken as straight lines from
            // centre to centre (2026-11-30: the Mountain's Bristlecone relic sat on the Valley - Ridge path, and the Harrier
            // over Lodgepole's name looked to be in Ledge)
            val around = column.any.??(r.as[Forest].$./~(f => game.board.fromForest(f)))
            val aroundPaths = around./~(a => around.%(b => b.id > a.id && game.board.connected(a).has(b))./(b => (center(a), center(b))))

            // and not far from the name: away from the paths it went to the map's edge (2026-11-30: Autumn's Maple relic and Cheat
            // in the cliffs over Creek), so the column is shorter and every step past 80 pixels from the name costs
            def offWoods(o : DrawRect) : Double = {
                val x = o.x + o.width / 2.0
                val y = o.y + o.height / 2.0

                def near(d : Double, reach : Double) = (1 - d / reach).max(0) * 4

                val far : Double = nameSpot./ { case (lx, ly) => (math.hypot(x - lx, y - ly) - 80).max(0) / 50 }.|(0.0)

                far + around./(c => center(c).use { case (cx, cy) => near(math.hypot(x - cx, y - cy), 230) }).sum +
                aroundPaths./ { case ((ax, ay), (bx, by)) =>
                    val dx = bx - ax
                    val dy = by - ay
                    val t = (((x - ax) * dx + (y - ay) * dy) / (dx * dx + dy * dy + 0.0)).max(0).min(1)
                    near(math.hypot(x - ax - t * dx, y - ay - t * dy), 110)
                }.sum
            }

            free.sortBy(d => -rank(d)).foreach { d =>
                sticking +:= nameSpot./(_ => column.toArray).|(Array.tabulate(60)(n => (r == LegendSpace).?((px + (math.random() * 240 - 120).toInt, py + (math.random() * 240 - 120).toInt)).|(findAnother(px, py))))
                  .map { case (x, y) => DrawItem(d.region, d.faction, d.piece, x, y) }
                  .sortBy { dd => nameSpot match {
                      // by the gap between the piece and the name, below it a little farther
                      case Some((lx, ly)) =>
                          val o = dd.rect
                          (dd.x - lx).abs * 5 + max(o.y - (ly + 32), (ly - 32) - (o.y + o.height)).max(0) + (dd.y > ly).??(100)
                      case None => (dd.x - px).abs * 5 + (dd.y - py).abs
                  } }
                  .minBy { dd =>
                    (draws ++ fixed ++ sticking).map { oo =>
                        val d = dd.rect
                        val o = oo.rect
                        val w = min(o.x + o.width, d.x + d.width) - max(o.x, d.x)
                        val h = min(o.y + o.height, d.y + d.height) - max(o.y, d.y)
                        val s = (w > 0 && h > 0).?(w * h).|(0)
                        s * (1.0 / (o.width * o.height) + 1.0 / (d.width * d.height))
                    }.sum + flag./(f => overlap(dd.rect, f) * 3.0 / (dd.rect.width * dd.rect.height)).|(0.0) +
                    (overlays ++ clearingNames)./(o => overlap(dd.rect, o)).sum * 10.0 / (dd.rect.width * dd.rect.height) +
                    (if (around.any) offWoods(dd.rect) else 0.0)
                }
            }

            draws ++= fixed
            draws ++= sticking
            oldPositions ++= draws
        }

        g.globalAlpha = currentGame.ui.graveyard.?(0.6).|(1.0)

        draws.%(_.piece == Keep).sortBy(d => d.y - (d.piece.is[Token]).??(10000) - (d.piece == FreeBuildingSlot).??(20000) - (d.piece == Keep).??(40000)).foreach { d =>
            g.drawImage(resources.images.get(d.rect.key), d.rect.x, d.rect.y)
        }

        // The trackers, the items and the card piles go over the Marquise's Keep (its castle reaches the map's edges)
        // but under the other pieces, which are placed off them (overlayRects) where there is room, so they never hide a piece
        // the Legends Scenarios' space, under the pieces
        game.legendForest.foreach { f =>
            val (x, y) = center(LegendSpace)
            val img = resources.images.get(game.mapping.get(LegendSpace).exists(_.any).?("space-suited").|("space-unsuited"))
            g.drawImage(img, x - 165, y - 165, 330, 330)
        }

        drawTrackers(g)

        drawItemSlots(g)

        drawCardPiles(g)

        game.board.blizzard.foreach { case (from, to) =>
            val (x, y) = game.board.mid(from, to)

            if (game.blizzard.has((from, to)))
                g.drawImage(resources.images.get(mapid + "blizzard"), x - 150, y - 150)
            else
                g.drawImage(resources.images.get(mapid + "blizzard-mark"), x - 32, y - 32)
        }

        // the Upstarts & Renegades deck's Trailblazers: the trail between its two clearings
        game.upstarts.trail.foreach { case (_, a, b) =>
            val (x, y) = game.board.mid(a, b)
            g.drawImage(resources.images.get("upstarts-trail"), x - 45, y - 45, 90, 90)
        }

        // the Arachnid Association's webs on paths, at the path's middle, with the warrior captured on one
        factions.of[ArachnidAssociation].%(game.states.contains).foreach { f =>
            f.paths.foreach { k =>
                val (x, y) = game.board.mid(k._1, k._2)
                g.drawImage(resources.images.get(f.style + "-web"), x - 40, y - 40, 80, 80)
                f.held.%(h => h._2.has(k._2) && h._1 == k._1).foreach { h =>
                    h._3.faction.as[WarriorFaction].foreach { w =>
                        val img = resources.images.get(h._3.faction.style + "-" + w.warrior.id)
                        val s = 50.0 / img.height
                        g.drawImage(img, x - img.width * s / 2, y - 35, img.width * s, 50)
                    }
                }
            }
        }

        // the Twelve Colonies' turtles on paths, at the path's middle
        factions.of[TwelveColonies].%(game.states.contains).foreach { f =>
            f.paths.foreach { case (k : (Clearing, Clearing), n : Int) =>
                if (n > 0) {
                    val (x, y) = game.board.mid(k._1, k._2)
                    g.drawImage(resources.images.get(f.style + "-turtle"), x - 40, y - 60)
                    if (n > 1)
                        drawCount(g, n, x + 34, y + 14)
                }
            }
        }

        drawRule()

        drawForestNames(g)

        // Warriors held prisoner in forests are drawn behind bars
        val caged = currentGame.ui.graveyard.not.??(game.board.forests./~(r => factions.of[CommonAbduct].%(game.states.contains)./~(_.from(Cage(r)).$)./(u => (r : Region, u.faction, u.piece)))).toSet

        // The Knaves' acclaim already activated to craft this turn (Serve) is drawn grayed out until the turn ends, like the flipped
        // token of the physical game (Discord root-discussion, 2026-11-26); display only, from KnavesPlayer.activated
        val usedAcclaim = currentGame.ui.graveyard.not.??(factions.of[Knaves].%(game.states.contains)./~(f => f.activated./(c => (c : Region, f : Faction)))).toSet

        draws.%(_.piece != Keep).sortBy(d => d.y - (d.piece.is[Token]).??(10000) - (d.piece == FreeBuildingSlot).??(20000) - (d.piece == Keep).??(40000)).foreach { d =>
            val jail = caged.contains((d.region, d.faction, d.piece))

            if (jail)
                drawJail(g, d.rect, false)

            val key = (d.piece == Acclaim && usedAcclaim.contains((d.region, d.faction))).?(d.rect.key + "-used").|(d.rect.key)

            g.drawImage(resources.images.get(key), d.rect.x, d.rect.y)

            if (jail)
                drawJail(g, d.rect, true)
        }

        // Counts on stacked warriors, at the lower right of the figure
        draws.foreach { d =>
            stacks.get((d.region, d.faction, d.piece)).foreach { n =>
                drawCount(g, n, d.rect.x + d.rect.width - 10, d.rect.y + d.rect.height - 18)
            }
        }

        pileTargets = $

        // Tapping a landmark on the map shows its card, and tapping a hireling's piece the hireling's card
        draws.foreach { d =>
            (landmarkCard(d.piece) || simpleLandmark(d.piece)./(_.name)).foreach { _ =>
                pileTargets :+= ((d.rect.x - 20, d.rect.y - 20, d.rect.width + 40, d.rect.height + 40, ("view-landmark", d.piece, d.region)))
            }

            // the Dark Deck's Infected and Bear Traps have no hireling card
            d.faction.as[Hireling].%(h => h != InfectedHorde && h != TrapLayer && h != LegendBeast && h != GuanoMess).foreach { h =>
                pileTargets :+= ((d.rect.x, d.rect.y, d.rect.width, d.rect.height, ("view-hireling-card", h)))
            }

            // the Legends Scenarios' monster and its face up marker show the monster's card, both sides
            ((d.faction == LegendBeast).??(game.monster) || d.piece.as[MonsterMarker].flatMap(_.m)).foreach { m =>
                pileTargets :+= ((d.rect.x, d.rect.y, d.rect.width, d.rect.height, ("view-monster", m)))
            }
        }

        // Tapping the Tundra's blizzard, or a snowflake marking a spot it may move to, says what it does (after the pieces, so they win)
        game.board.blizzard.foreach { case (from, to) =>
            val (x, y) = game.board.mid(from, to)
            val r = game.blizzard.has((from, to)).?(100).|(50)
            pileTargets :+= ((x - r, y - r, 2 * r, 2 * r, ("view-blizzard", from, to)))
        }

        drawScoreTrack(g)

        pileTargets ++= cardPileTargets

        hhh.foreach { h =>
            g.globalAlpha = h._2
            h._1 match {
                case NukeHighlight(l) =>
                    l.foreach { c =>
                        val (x, y) = center(c)
                        g.drawImage(resources.images.get("clearing-highlight-nuke"), x - 300, y - 300)
                    }
                case _ =>
            }
        }

        if ("cat" == "paw") {
            val cat = $(
                (1, 10), (1, 9), (1, 8), (1, 7), (1, 6), (1, 5), (1, 4), (5, 9),
                (2, 3), (3, 2), (4, 2), (5, 1), (6, 1), (7, 1), (8, 1), (6, 9),
                (9, 1), (10, 1), (11, 1), (12, 1), (13, 1), (14, 2), (15, 2),
                (16, 3), (17, 4), (17, 5), (17, 6), (17, 7),
                (17, 8), (17, 9), (17, 10), (16, 11), (16, 12), (16, 13),
                (15, 14), (15, 15), (14, 16), (13, 15), (12, 14), (11, 12),
                (10, 12), (9, 12), (8, 12), (7, 12), (6, 14), (5, 15), (4, 16),
                (3, 15), (3, 14), (2, 13), (2, 12), (2, 11), (3, 8), (4, 9),
                (9, 5), (6, 7), (7, 8), (5, 8), (5, 7), (4, 7), (9, 6),
                (8, 4), (7, 5), (10, 4), (11, 5), (11, 8), (13, 8), (13, 7),
                (12, 7), (12, 9), (13, 9), (14, 9), (14, 7), (15, 8),
            )

            cat.foreach { case (x, y) =>
                g.drawImage(resources.images.get("mc-recruiter"), mp.width / 2 - 19 * 50 + x * 100, mp.height / 2 + 16 * 50 - y * 100)
            }
        }

        // The clearings a tap can choose: a light ring with a dark edge, over the pieces, readable on every map;
        // the one tapped, marked for the next button, as a clearing is highlighted
        if (currentGame.ui.graveyard.not)
            tapMarked.%(tappable.has).foreach { c =>
                val (x, y) = center(c)
                g.globalAlpha = 1.0
                g.beginPath()
                g.arc(x, y, 196, 0, 2 * math.Pi)
                g.fillStyle = "rgba(255, 228, 150, 0.30)"
                g.fill()
                g.lineWidth = 44
                g.strokeStyle = "rgba(0, 0, 0, 0.55)"
                g.stroke()
                g.lineWidth = 28
                g.strokeStyle = "rgba(255, 228, 150, 1.0)"
                g.stroke()
            }

        // what can be tapped, for checking (as data attributes on the map, read by tests and Report a Bug)
        map.node.dataset.update("taps", tappable./(_.name).mkString(","))
        map.node.dataset.update("tapMarked", tapMarked./(_.name).|(""))
        map.node.dataset.update("tapsAt", tappable./{ c =>
            val (x, y) = center(c)
            val (tx, ty, sc, dw, dh, bw) = mapTransform
            c.name + ":" + ((x + dw) * sc + tx).round + ":" + ((y + dh) * sc + ty).round
        }.mkString(","))

        if (currentGame.ui.graveyard.not && callbacks.settings.has(ShowTapRings))
            tappable.%(c => tapMarked.has(c).not).foreach { c =>
                val (x, y) = center(c)
                g.globalAlpha = 1.0
                g.beginPath()
                g.arc(x, y, 196, 0, 2 * math.Pi)
                g.lineWidth = 26
                g.strokeStyle = "rgba(0, 0, 0, 0.55)"
                g.stroke()
                g.lineWidth = 12
                g.strokeStyle = "rgba(255, 228, 150, 0.95)"
                g.stroke()
            }

        g.globalAlpha = 1.0

        if (resources.images.incomplete.any) {
            resources.images.incomplete = $

            setTimeout(200)(drawMap())
        }

        var alt = ""
        var altE : Elem = Empty
        var connected = ""
        var connectedE : Elem = Empty

        mapRegions.foreach { r =>
            var gates = OutsidersMaps.gates(r)(game).|(game.board.slots.get(r).|(Nil)).take(r.as[Clearing].?(game.slots))

            val figures = currentGame.ui.graveyard.?(game.graveyard.get(r).|(Nil)).|(game.displayRegion(r))

            val pieces = figures./(_.piece)

            if (game.mapping.any)
                if (figures.any || r.is[Forest].not) {
                    alt += (r.name + ": " + pieces.none.??("empty") + pieces.distinct./(p => pieces.count(p).use(n => (n == 1).?(p.name).|(n + " " + p.plural))).join(", ") + "; ")
                    altE ~= (r.name + ": " + pieces.none.??("empty") + pieces.distinct./(p => pieces.count(p).use(n => (n == 1).?(p.name).|(n + " " + p.plural))).join(", ")).txt.div
                }
        }

        if (game.mapping.any)
            game.board.regions.of[Clearing].%(game.mapping.contains).foreach { r =>
                connected += r.as[Clearing]./(_.asset.toString + " clearing ").|("") + r.name + " - connected to " + game.connected(r)./(_.name).join(", ") + "; "
                connectedE ~= (r.as[Clearing]./(_.asset.toString + " clearing ").|("") + r.name + " - connected to " + game.connected(r)./(_.name).join(", ")).txt.div
            }

        mapSmall.replace(Div(Div(title, styles.title) ~ Div(Header(1, "Board", $) ~ altE ~ Header(1, "Map", $) ~ connectedE, ExternalStyle("screen-reader")), xstyles.overlay), resources)
    }

    hrf.HRF.onKey(e => e.ctrlKey.not && e.altKey.not && e.shiftKey.not && e.code == "KeyV") {
        if (Speech.enabled) {
            Speech.cancel()
            Speech.enabled = false
        }
        else {
            Speech.enabled = true
            Speech.say("Voice activated. Press Alt-V for instructions. Press Shift-V for voice options.")
        }
    }

    Speech.onKey("KeyV", alt = true) {
        Speech.say("Press 'G' - game state overview. Press 'Y' - board state. Press 'Q' - available actions. Press 'T' - cards in hand. Press Shift with any button for more info. Press Alt with any button for instructions.")
    }

    Speech.onKey("KeyV", shift = true) {
        Speech.say("Press 'Z' - next voice. Press 'X' - slower. Press 'C' - faster.")
    }

    Speech.onKey("KeyZ") {
        Speech.voice += 1
        Speech.say("Next voice.")
    }

    Speech.onKey("KeyX") {
        Speech.rate = min(Speech.rate - 0.2, 3)
        Speech.say("Talking slower, 1 2 3 4 5.")
    }

    Speech.onKey("KeyC") {
        Speech.rate = max(Speech.rate + 0.2, 0.2)
        Speech.say("Talking faster, 1 2 3 4 5.")
    }

    Speech.onKey("KeyT") {
        lastSelf.of[Faction]./{ self =>
            game.states.get(self)./{ player =>
                player.hand.$.some./{ l =>
                    Speech.say(l.num + " card" + (l.num > 1).??("s") +" in hand. " + l./(_.altS).mkString(". "))
                } | {
                    Speech.say("No cards in hand.")
                }
            }
        }.|(Speech.say("No current player."))
    }

    Speech.onKey("KeyT", shift = true) {
        lastSelf.of[Faction]./{ self =>
            game.states.get(self)./{ player =>
                player.hand.$.some./{ l =>
                    Speech.say(l./(_.altL).mkString(". "))
                } | {
                    Speech.say("No cards in hand.")
                }
            }
        }.|(Speech.say("No current player."))
    }

    Speech.onKey("KeyG") {
        var s = ""

        factions.foreach { f =>
            val vp = f.vp
            val h = f.hand.num
            s += "Faction " + f.name + ", " + f.vp + " victory points, " + (h == 0).?("no").|("" + h) + " card" + (h != 1).??("s") + " in hand. "
        }

        Speech.say(s)
    }

    Speech.onKey("KeyY") {
        var s = ""

        factions.sortBy(f => game.clearings.%(f.rules).num).reverse.foreach { f =>
            val n = game.clearings.%(f.rules).num
            val k = game.clearings.%(f.present).num
            s += f.name + " rules " + (n == 0).?("no").|("" + n) + " clearing" + (n != 1).??("s") + ", present in " + (k == 0).?("no").|("" + k) + " clearing" + (k != 1).??("s") + ". "
        }

        Speech.say(s)
    }

    Speech.onKey("KeyY", alt = true) {
        Speech.say("Press UIOP, HJKL, BNM-comma to list pieces in a clearing. Buttons on the keyboard roughly match position of clearings on the map.")
    }

    $(
        "KeyU" -> AutumnBoard.Hill,
        "KeyI" -> AutumnBoard.Beach,
        "KeyO" -> AutumnBoard.Creek,
        "KeyP" -> AutumnBoard.Quarry,
        "KeyH" -> AutumnBoard.Dune,
        "KeyJ" -> AutumnBoard.Glade,
        "KeyK" -> AutumnBoard.Waterfall,
        "KeyL" -> AutumnBoard.Mountain,
        "KeyB" -> AutumnBoard.Haven,
        "KeyN" -> AutumnBoard.Meadow,
        "KeyM" -> AutumnBoard.Pond,
        "Comma" -> AutumnBoard.Weald,
    )./{ (k, c) =>
        Speech.onKey(k) {
            val noruins = ruinsHidden

            val (unruins, figures) = currentGame.ui.graveyard.?(game.graveyard.get(c).|(Nil)).|(game.displayRegion(c)).partition(_.piece.is[Ruins] && noruins)

            var gates = OutsidersMaps.gates(c)(game).|(game.board.slots.get(c).|(Nil)).take(game.slots(c)).drop(unruins.num)

            val pp = figures./(_.piece)

            val pieces = pp ++ (game.slots(c) - pp.of[Building].num - unruins.num).times(FreeBuildingSlot)

            val alt = (c.name + ": " + pp.none.??("empty, ") + pieces.distinct./(p => pieces.count(p).use(n => (n == 1).?(p.name).|(n + " " + p.plural))).join(", ") + "; ")

            Speech.say(alt)
        }

        Speech.onKey(k, shift = true) {
            val connected = c.asset.toString + " clearing " + c.name + " - connected to " + game.connected(c)./(_.name).join(", ") + ". " + game.byRiver(c).some./("River to " + _.mkString(" and ") + ". ").|("")

            Speech.say(connected)
        }
    }

    def sayCurrentActions(unavailable : Boolean) {
        if (lastWaiting.any) {
            Speech.say("Waiting " + lastWaiting.any.??(" for ") + lastWaiting./(_.name).mkString(", "))
            return
        }

        if (lastActions.none) {
            return
        }

        val ll = lastActions.notOf[Hidden].notOf[Cancel]
        val l = ll.drop(lastActionsOffset)
        var q = l(0).question.text
        var s = q + " ... "
        1.to(9).foreach { i =>
            if (i - 1 < l.length) {
                val (action, available) = l(i - 1) @@ {
                    case u : Unavailable => (u.action, false)
                    case a => (a, true)
                }

                if (action.question.text != q) {
                    q = action.question.text
                    s += " ... " + q
                }

                if (available || unavailable)
                    s += action.is[Info].not.?(i + ", ").|("") + action.as[Selectable].?(_.selected).?(" selected ").|(available.not.??(" unavailable ")) + action.option.text + ". "
            }
        }

        if (ll.num > 9) {
            s += "0, More actions. "
        }

        if (lastActions.notOf[Hidden].of[Cancel].any) {
            s += "Backspace, Cancel. "
        }

        Speech.say(s)
    }

    Speech.onKey("KeyQ") {
        sayCurrentActions(false)
    }

    Speech.onKey("KeyQ", shift = true) {
        sayCurrentActions(true)
    }

    Speech.onKey("KeyQ", alt = true) {
        Speech.say("Press Q to list all available actions. Press Shift-Q to list all actions, including unavailable.")
    }

    1.to(9).foreach { n =>
        Speech.onKey("Digit" + n) {
            if (lastActions.any) {
                val l = lastActions.notOf[Hidden].notOf[Cancel].drop(lastActionsOffset)
                if (n - 1 < l.length) {
                    val action = l(n - 1)
                    val q = action.question.text
                    val s = action.option.text
                    if (action.is[Info].not && action.isSoft) {
                        overlayPane.invis()
                        overlayPane.clear()

                        val then = lastThen
                        lastThen = null
                        lastActions = $
                        lastActionsOffset = 0
                        lastActionsChosen = None
                        lastWaiting = $

                        asker.clear()

                        then(action)
                    }
                    else
                    if (action.is[Info]) {
                        Speech.say(s)
                    }
                    else {
                        lastActionsChosen = Some(n - 1)
                        Speech.say("confirm " + q + s + " with Enter.")
                    }
                }
            }
        }
    }

    1.to(9).foreach { n =>
        Speech.onKey("Digit" + n, shift = true) {
            if (lastActions.any) {
                val l = lastActions.notOf[Hidden].notOf[Cancel].drop(lastActionsOffset)
                if (n - 1 < l.length) {
                    val action = l(n - 1)
                    val q = action.question.text
                    val s = action.option.text
                    if (action.is[Info].not && action.isSoft) {
                        Speech.say(q + " - " + s + " ... Press without Shift to enter the sub-menu.")
                    }
                    else
                    if (action.is[Info]) {
                        Speech.say(s)
                    }
                    else {
                        lastActionsChosen = Some(n - 1)
                        Speech.say(q + " - " + s + " ... Press " + n + " and then Enter to confirm.")
                    }
                }
            }
        }
    }

    Speech.onKey("Digit" + 0) {
        if (lastActions.any) {
            lastActionsOffset += 9
            val l = lastActions.notOf[Hidden].notOf[Cancel].drop(lastActionsOffset)
            if (l.none)
                lastActionsOffset = 0

            lastActionsChosen = None

            sayCurrentActions(false)
        }
    }

    Speech.onKey("Digit" + 0, shift = true) {
        Speech.say("Skip to further action options.")
    }

    Speech.onKey("Backspace", shift = true) {
        Speech.say("Exit sub-menu.")
    }

    Speech.onKey("Backspace") {
        val cancel = lastActions.notOf[Hidden].of[Cancel].starting

        if (cancel.any) {
            overlayPane.invis()
            overlayPane.clear()

            val then = lastThen
            lastThen = null
            lastActions = $
            lastActionsOffset = 0
            lastActionsChosen = None
            lastWaiting = $

            asker.clear()

            then(cancel.get)
        }
    }

    Speech.onKey("Enter") {
        if (lastActions.any && lastActionsChosen.any) {
            val action = lastActions.notOf[Hidden].notOf[Cancel].drop(lastActionsOffset).drop(lastActionsChosen.get).head

            overlayPane.invis()
            overlayPane.clear()

            val then = lastThen
            lastThen = null
            lastActions = $
            lastActionsOffset = 0
            lastActionsChosen = None
            lastWaiting = $

            asker.clear()

            then(action)
        }
    }

    Speech.onKey("NumpadEnter") {
        if (lastActions.any && lastActionsChosen.any) {
            val action = lastActions.notOf[Hidden].notOf[Cancel].drop(lastActionsOffset).drop(lastActionsChosen.get).head

            overlayPane.invis()
            overlayPane.clear()

            val then = lastThen
            lastThen = null
            lastActions = $
            lastActionsOffset = 0
            lastActionsChosen = None
            lastWaiting = $

            asker.clear()

            then(action)
        }
    }


    val statusBitmaps = statuses

    def factionStatus(f : Faction, container : Container) {
        import helper._

        val nameres = resources.copy(names = () => {
            var r = resources.names()
            game.players.foreach { p =>
                if (r.contains(p))
                    if (game.ptf.contains(p))
                        r += game.ptf(p) -> r(p)
            }
            r
        })

        if (!game.states.contains(f)) {
            if (boardImage(f).any)
                container.replace(Div(Div(nameres.getName(f)./(hrf.Champion.mark(_)).|(f.name.txt)).styled(f), styles.smallname, xlo.pointer).div(xstyles.fillHeight).pointer.onClick.param(f), resources, {
                    case f : Faction => onFactionStatus(f, false)
                })
            else
                container.replace(Div(Div(nameres.getName(f)./(hrf.Champion.mark(_)).|(f.name.txt)).styled(f), styles.smallname, xlo.pointer), resources)
            return
        }

        val factionName = (currentGame.ui.funNames && nameres.getName(f).any).?(f.funName).|(f.name)
        val characterName = f.as[Hero]./(_.character./(_.name).|("~~~"))
        val title = (factionName ~ characterName./(" " + _).|("")).styled(f).div(styles.smallname).pointer.onClick.param("fun-name")

        def domHint(s : Suit) = s match {
            case Bird => "Bird Domination: wins if rules two opposite corners at the start of the turn"
            case s => s.name + " Domination: wins if rules there " + s.name + " clearings at the start of the turn"
        }

        // Frog cards have their own back, so like a Frog card on top of the deck, everyone sees the ones held
        val frogs = f.hand.get.%(frogBacked(_)).num
        val others = f.hand.num - frogs

        def backs(n : Int, deck : String, back : Elem) = (n > 5).?(
            (n / 5).times(Image(deck, styles.card5info)) ~ (n % 5).times(back)
        ).|(
            n.times(back).merge
        )

        val handcards = backs(others, "deck", dt.CardBackInfo) ~ backs(frogs, frogDeckIcon, Image(frogBackIcon, styles.cardbackinfo, "Frog card"))

        val handHint = "Hand: " + f.hand.num + " cards" + (frogs > 0).??(", " + frogs + " " + Frog.name)

        val hand : Elem = (f @@ {
            case f : Trader =>
                (f.hand.none).?(Hint("Hand: no cards", "~~~")).|(
                    Hint("Hand:\n" + f.hand.get./(_.name).join("\n"),
                        f.hand.get./(_.suit)./(s => dt.CardSuitInfo(s)).merge)
                    )
            case f : Fanatic =>
                (f.hand.none && f.revealed.none).?(Hint("Hand: no cards", "~~~")).|(
                    Hint(handHint + f.revealed.any.??("\nRevealed:\n" + f.revealed.get./(_.name).join("\n")),
                        handcards ~ f.revealed.get./(_.suit)./(s => dt.CardSuitInfo(s)).merge)
                    )
            case f : Underground =>
                (f.hand.none && f.revealed.none).?(Hint("Hand: no cards", "~~~")).|(
                    Hint(handHint + f.revealed.any.??("\nRevealed:\n" + f.revealed.get./(_.name).join("\n")),
                        handcards ~ f.revealed.get./(_.suit)./(s => dt.CardSuitInfo(s)).merge)
                    )
            case _ =>
                f.hand.none.?(Hint("Hand: no cards", "~~~")).|(
                    Hint(handHint, handcards)
                )
        }).pointer.onClick.param(("view-hand", f))

        val vp = f.coalition./(a => Hint("Coalition with " + a.name + ": wins if " + a.name + " wins", a.ss)).||(f.dominance.%(_ => f.demagogue)./(d => Hint(domHint(d.suit) + ", or by victory points: " + f.vp, ("(" + d.suit.name + ")").styled(d.suit) ~ " " ~ f.vp.vp))).||(f.dominance./(d => Hint(domHint(d.suit), ("(" + d.suit.name + ")").styled(d.suit)))).|(Hint("Victory points: " + f.vp, f.vp.vp)).pointer.onClick.param(("view-scorelog", f))

        val vphand = Div(vp ~ Image("card-separator", styles.cardbackinfo) ~ hand)

        def icon(p : Fund) : Elem = p match {
            case f : WarriorFaction => Image((f.style + "-" + f.warrior.id), styles.fund)
        }

        def letter(p : Fund) : Elem = p match {
            case f : WarriorFaction => f.warrior.name.take(1).styled(f)
        }

        def iconx(p : Fund) : Elem = p match {
            case f : WarriorFaction => Image(f.warrior.imgid(f), styles.wr)
        }

        def pack(l : $[Fund], n : Int, icon : Fund => Elem) : Elem = {
            if (2 * l.num <= n) {
                l./(icon) ~ "".padTo(n - 2 * l.num, ' ').pre
            } else {
                val r = l.distinct.sortBy(w => l.count(w)).reverse./(w => (l.count(w) > 1).??("" + l.count(w)) + "  ").mkString(" ")
                l.distinct.sortBy(w => l.count(w)).reverse./(w => (l.count(w) > 1).?("" ~ l.count(w).hl) ~ icon(w)).join("+") ~ "".padTo(n - r.length, ' ').pre
            }
        }

        def pack2(l : $[Fund], icon : Fund => Elem) : Elem = l./(icon).merge

        val capitalists = game.options.has(CapitalistsDeck)

        val effects = (f.effects ++ f.services)./(e => Hint(e match {
            case BrutalTactics if capitalists => "Brutal Tactics: May deal an extra hit in battle as attacker, spending a card matching the clearing or this card"
            case RoyalClaim if capitalists => "Royal Claim: Must score one point per clearing ruled at the start of the next Birdsong (discard after use)"
            case CommandWarren if capitalists => "Command Warren: May initiate a battle at the start of Daylight, spending a card matching the clearing or this card"
            case BetterBurrowBank if capitalists => "Better Burrow Bank: May return this card to hand at the start of Birdsong to draw a card, choose another player to draw a card"
            case Cobbler if capitalists => "Cobbler: May take a move at the start of Evening, spending a card matching the clearing moved from or this card"
            case Sappers if capitalists => "Sappers: May deal an extra hit in battle as defender, spending a card matching the clearing or this card"
            case ScoutingParty if capitalists => "Scouting Party: May cancel an Ambush card played against you as attacker, spending a card matching the clearing or this card"
            case Armorers => "Armorers: Ignore all rolled hits taken in battle (discard after use)"
            case Sappers => "Sappers: Deal an extra hit in battle as defender (discard after use)"
            case BrutalTactics => "Brutal Tactics: May deal an extra hit in battle as attacker, but defender will score one point"
            case RoyalClaim => "Royal Claim: Score one point per clearing ruled at the start of the turn (discard after use)"
            case StandAndDeliver if capitalists => "Stand and Deliver! Must take a random card from another player at the start of Birdsong; that player draws a card"
            case StandAndDeliver => "Stand and Deliver! May take a random card from another player in Birdsong, but that player will score one point"
            case TaxCollector => "Tax Collector: May remove one warrior to draw a card once in Daylight"
            case CommandWarren => "Command Warren: May initiate a battle at the start of Daylight"
            case BetterBurrowBank => "Better Burrow Bank: Draw a card at the start of Birdsong, choose another player to draw a card"
            case Cobbler => "Cobbler: May take a move at the start of Evening"
            case ScoutingParty => "Scouting Party: Unaffected by Ambush cards"
            case Codebreakers => "Codebreakers: May look at another player's hand once in Daylight"
            case _ => "???"
        }, (e @@ {
                case e : DisplayEffect => e.elem
                case e => ("{{" + e.toString + "}}").hl
            } ~ e.as[Hireling]./(h => hrf.elem.FigureSpace.toString.pre ~ f.contracts.count(h).times(hrf.elem.Dagger.hlb).merge)).div(styles.effect) ~
            (e == TheExile).?(
                (TheExile.exhausted./(i => Image(i.exhaust.imgid, styles.ii)).merge ~ TheExile.ready./(i => Image(i.imgid, styles.ii)).merge).div(styles.warline)(xstyles.smaller85)
            ) ~
            (e == CoffinMakers  && game.coffins.any).?(pack (game.coffins.$./~(_.faction.as[WarriorFaction]), 2, iconx).div(styles.warline)) ~
            (e == BreakingDawn  && game.dawn   .any).?(pack2(game.dawn   .$./~(_.faction.as[WarriorFaction]),    iconx).div(styles.warline)) ~
            (e == HighNoon      && game.noon   .any).?(pack2(game.noon   .$./~(_.faction.as[WarriorFaction]),    iconx).div(styles.warline)) ~
            (e == DuskAwakening && game.dusk   .any).?(pack2(game.dusk   .$./~(_.faction.as[WarriorFaction]),    iconx).div(styles.warline)) ~
            Empty
        ).pointer.onClick.param((f, e))).merge

        val trade = f.forTrade.any.? {
            Gap ~ Gap ~ f.forTrade./(i => Image(i.imgid, styles.ii)).merge.div(xstyles.smaller85)
        }

        def emtb(s : String) = s.split('|').$./{
            case " " => Image("empty-building")(styles.building)
            case "+" => Image("empty-building-card")(styles.building)
            case "1" => Image("empty-building-1")(styles.building)
            case "2" => Image("empty-building-2")(styles.building)
            case "3" => Image("empty-building-3")(styles.building)
            case "4" => Image("empty-building-4")(styles.building)
            case "5" => Image("empty-building-5")(styles.building)
            case "1+" => Image("empty-building-1-card")(styles.building)
            case "2+" => Image("empty-building-2-card")(styles.building)
            case "3+" => Image("empty-building-3-card")(styles.building)
            case "4+" => Image("empty-building-4-card")(styles.building)
            case "5+" => Image("empty-building-5-card")(styles.building)
            case "1p" => Image("empty-building-1p")(styles.building)
            case "2p" => Image("empty-building-2p")(styles.building)
        }

        val fs : Elem = f match {
            case f : Feline =>
                val sm = "Sawmills\n" + f.all(Sawmill).num + " on the map\n" + f.pooled(Sawmill) + " available" + "\n\n"
                val ws = "Workshops\n" + f.all(Workshop).num + " on the map\n" + f.pooled(Workshop) + " available" + "\n\n"
                val rc = "Recruiters\n" + f.all(Recruiter).num + " on the map\n" + f.pooled(Recruiter) + " available" + "\n \n"

                Hint("Wood\n" + f.all(Wood).num + " on the map\n" + f.pooled(Wood) + " available", (Image(f.style + "-wood", styles.token) *** f.all(Wood).num) ~ (Image("empty-token", styles.token) *** f.pooled(Wood))) ~
                Gap ~
                Div(
                    Image("empty-building-cost-0", styles.building) ~
                    Image("empty-building-cost-1", styles.building) ~
                    Image("empty-building-cost-2", styles.building) ~
                    Image("empty-building-cost-3", styles.building) ~
                    Image("empty-building-cost-3", styles.building) ~
                    Image("empty-building-cost-4", styles.building)
                , styles.satchel) ~
                Hint(sm + "1st Sawmill: cost 0 Wood"      , (Image((f.all(Sawmill).num >= 1).?(f.style + "-sawmill").|("empty-building"  ))(styles.building))) ~
                Hint(sm + "2nd Sawmill: cost 1 Wood, 1 VP", (Image((f.all(Sawmill).num >= 2).?(f.style + "-sawmill").|("empty-building-1"))(styles.building))) ~
                Hint(sm + "3rd Sawmill: cost 2 Wood, 2 VP", (Image((f.all(Sawmill).num >= 3).?(f.style + "-sawmill").|("empty-building-2"))(styles.building))) ~
                Hint(sm + "4th Sawmill: cost 3 Wood, 3 VP", (Image((f.all(Sawmill).num >= 4).?(f.style + "-sawmill").|("empty-building-3"))(styles.building))) ~
                Hint(sm + "5th Sawmill: cost 3 Wood, 4 VP", (Image((f.all(Sawmill).num >= 5).?(f.style + "-sawmill").|("empty-building-4"))(styles.building))) ~
                Hint(sm + "6th Sawmill: cost 4 Wood, 5 VP", (Image((f.all(Sawmill).num >= 6).?(f.style + "-sawmill").|("empty-building-5"))(styles.building))) ~
                Break ~
                Hint(ws + "1st Workshop: cost 0 Wood"   + (f == BK).?(", extra move"             ).|(""    ), (Image((f.all(Workshop).num >= 1).?(f.style + "-workshop").|("empty-building"  ), styles.building))) ~
                Hint(ws + "2nd Workshop: cost 1 Wood, " + (f == BK).?("1 VP, extra battle"       ).|("2 VP"), (Image((f.all(Workshop).num >= 2).?(f.style + "-workshop").|("empty-building-2"), styles.building))) ~
                Hint(ws + "3rd Workshop: cost 2 Wood, " + (f == BK).?("2 VP, extra move"         ).|("2 VP"), (Image((f.all(Workshop).num >= 3).?(f.style + "-workshop").|("empty-building-2"), styles.building))) ~
                Hint(ws + "4th Workshop: cost 3 Wood, " + (f == BK).?("3 VP, extra card draw"    ).|("3 VP"), (Image((f.all(Workshop).num >= 4).?(f.style + "-workshop").|("empty-building-3" + (f == BK).??("-card")), styles.building))) ~
                Hint(ws + "5th Workshop: cost 3 Wood, " + (f == BK).?("4 VP, extra battle"       ).|("4 VP"), (Image((f.all(Workshop).num >= 5).?(f.style + "-workshop").|("empty-building-4"), styles.building))) ~
                Hint(ws + "6th Workshop: cost 4 Wood, " + (f == BK).?("5 VP, extra hit attacking").|("5 VP"), (Image((f.all(Workshop).num >= 6).?(f.style + "-workshop").|("empty-building-5"), styles.building))) ~
                Break ~
                Hint(rc + "1st Recruiter: cost 0 Wood"                       , (Image((f.all(Recruiter).num >= 1).?(f.style + "-recruiter").|("empty-building"       ))(styles.building))) ~
                Hint(rc + "2nd Recruiter: cost 1 Wood, 1 VP"                 , (Image((f.all(Recruiter).num >= 2).?(f.style + "-recruiter").|("empty-building-1"     ))(styles.building))) ~
                Hint(rc + "3rd Recruiter: cost 2 Wood, 2 VP, extra card draw", (Image((f.all(Recruiter).num >= 3).?(f.style + "-recruiter").|("empty-building-2-card"))(styles.building))) ~
                Hint(rc + "4th Recruiter: cost 3 Wood, 3 VP"                 , (Image((f.all(Recruiter).num >= 4).?(f.style + "-recruiter").|("empty-building-3"     ))(styles.building))) ~
                Hint(rc + "5th Recruiter: cost 3 Wood, 3 VP, extra card draw", (Image((f.all(Recruiter).num >= 5).?(f.style + "-recruiter").|("empty-building-3-card"))(styles.building))) ~
                Hint(rc + "6th Recruiter: cost 4 Wood, 4 VP"                 , (Image((f.all(Recruiter).num >= 6).?(f.style + "-recruiter").|("empty-building-4"     ))(styles.building))) ~
                (f.keepDamage > 0).?(("Keep Damage " ~ f.keepDamage.hl ~ "/" ~ 3.hl).div(styles.minister)) ~
                (game.current == f).?(Gap ~ 1.to(3 + f.extra)./(_ => Image("action-black", styles.building)).take(f.acted) ~ (1.to(3)./(_ => Image(f.style + "-action", styles.building)) ++ (0.until(f.extra)./(_ => Image("action-bird", styles.building)))).drop(f.acted)) ~
                options.has(Catapults).?(Gap ~ Hint("Catapults\n" + f.all(Catapult).num + " on the map\n" + f.pooled(Catapult) + " available", (Image(f.style + "-catapult", styles.token) *** f.all(Catapult).num) ~ (Image("empty-token", styles.token) *** f.pooled(Catapult)))) ~
                Div(Hint("Cats\n" + f.all(f.warrior).num + " on the map\n" + f.pooled(f.warrior) + " available",
                &((Image(f.style + "-cat-x5", styles.wr) *** (f.all(f.warrior).num / 5)) ~ (Image(f.style + "-cat", styles.wr) *** (f.all(f.warrior).num % 5))) ~
                &((Image(f.style + "-cat-empty", styles.wr) *** (f.pooled(f.warrior) % 5)) ~ (Image(f.style + "-cat-x5-empty", styles.wr) *** (f.pooled(f.warrior) / 5)))), styles.warline)

            case f : Aviary =>
                val h = "Decree\n\n" + {
                    val c = Decree.all.map { d =>
                        val t = f.todo(d)
                        val o = f.done(d)
                        val r = t.diff(o).diff(o.diff(t)./(_ => Bird))
                        val c = t.diff(r)
                        c.any.?(d.name + ": " + c./(_.name).join(", "))
                    }.flatten

                    val r = Decree.all.map { d =>
                        val t = f.todo(d)
                        val o = f.done(d)
                        val r = t.diff(o).diff(o.diff(t)./(_ => Bird))
                        val c = t.diff(r)
                        r.any.?(d.name + ": " + r./(_.name).join(", "))
                    }.flatten

                    if (c.any && r.any)
                        "Completed\n" + c.join("\n") + "\n\n" + "Remaining\n" + r.join("\n")
                    else
                        (c ++ r).join("\n")
                }

                val decree = Decree.all.map { d =>
                    val t = f.todo(d)
                    val o = f.done(d)
                    val r = t.diff(o).diff(o.diff(t)./(_ => Bird))
                    val c = t.diff(r)
                    val id = f.style + "-" + (d == Decree.Recruit && f.leader == Some(Charismatic)).??("double-") + d.name
                    c./(s => Image(id + "-" + s.name + "-done", styles.building)) ++ r./(s => Image(id + "-" + s.name, styles.building))
                }

                val dddd = &(&(&(decree(0)) ~ " " ~ &(decree(1))) ~ " " ~ &(decree(2) ~ " " ~ &(decree(3))))

                f.leader./(l => Hint(l.name + " leader\n" + (l match {
                    case Builder => "Full VP crafting items"
                    case Charismatic => "Double warrior recruit"
                    case Commander => "Extra hit when attacking"
                    case Despot => "Extra 1 VP destroying buildings or tokens in battle"
                    case Patron => "One craft activation counts as two"
                    case Megalomaniac => "Build roosts where there are roosts"
                    case Hedonistic => "Replace a roost with two warriors"
                    case _ => ""
                }), l.name.hl.div(styles.minister))).|("~~~".styled(f)).pointer.onClick.param(("view-leaders", f)) ~
                Gap ~
                Hint(h, dddd.pointer.onClick.param(("view-decree", f : Faction))) ~
                (f.tolerance > 0).?(("Turmoil Tolerance " ~ f.skipped.hl ~ "/" ~ f.tolerance.hl).div(styles.minister)) ~
                Gap ~
                (f == EE).?(
                    Hint("Roosts\n" + f.all(Roost).num + " on the map\n" + f.pooled(Roost) + " on the track\nScore the rightmost empty space: " + EyriesEndExpansion.track(f.pooled(Roost)) + " VP",
                        (Image(f.style + "-roost", styles.building) *** f.all(Roost).num) ~ (Image("empty-building", styles.building) *** f.pooled(Roost))) ~
                    Hint("Caravans\n" + f.all(EECaravan).num + " face up\n" + f.all(EECaravanDown).num + " face down",
                        (Image(f.style + "-caravan", styles.token) *** f.all(EECaravan).num) ~ (Image(f.style + "-caravandown", styles.token) *** f.all(EECaravanDown).num) ~ (Image("empty-token", styles.token) *** (f.pooled(EECaravan) + f.pooled(EECaravanDown) - 3))) ~
                    Div(Hint("Cardinals\n" + f.all(EECardinal).num + " on the map\n" + f.pooled(EECardinal) + " available",
                        (Image(f.style + "-cardinal", styles.wr) *** f.all(EECardinal).num) ~ (Image(f.style + "-cardinal-empty", styles.wr) *** f.pooled(EECardinal))), styles.warline)
                ).|(
                Hint("Roosts\n" + f.all(Roost).num + " on the map\n" + f.pooled(Roost) + " available" + "\n\n" + "1 Roost"                           , (Image((f.all(Roost).num >= 1).?(f.style + "-roost").|("empty-building"), styles.building))) ~
                Hint("Roosts\n" + f.all(Roost).num + " on the map\n" + f.pooled(Roost) + " available" + "\n\n" + "2 Roosts: 1 VP"                    , (Image((f.all(Roost).num >= 2).?(f.style + "-roost").|("empty-building-1"), styles.building))) ~
                Hint("Roosts\n" + f.all(Roost).num + " on the map\n" + f.pooled(Roost) + " available" + "\n\n" + "3 Roosts: 2 VP, draw 1 extra card" , (Image((f.all(Roost).num >= 3).?(f.style + "-roost").|("empty-building-2-card"), styles.building))) ~
                Hint("Roosts\n" + f.all(Roost).num + " on the map\n" + f.pooled(Roost) + " available" + "\n\n" + "4 Roosts: 3 VP, draw 1 extra card" , (Image((f.all(Roost).num >= 4).?(f.style + "-roost").|("empty-building-3"), styles.building))) ~
                Hint("Roosts\n" + f.all(Roost).num + " on the map\n" + f.pooled(Roost) + " available" + "\n\n" + "5 Roosts: 4 VP, draw 1 extra card" , (Image((f.all(Roost).num >= 5).?(f.style + "-roost").|("empty-building-4"), styles.building))) ~
                Hint("Roosts\n" + f.all(Roost).num + " on the map\n" + f.pooled(Roost) + " available" + "\n\n" + "6 Roosts: 4 VP, draw 2 extra cards", (Image((f.all(Roost).num >= 6).?(f.style + "-roost").|("empty-building-4-card"), styles.building))) ~
                Hint("Roosts\n" + f.all(Roost).num + " on the map\n" + f.pooled(Roost) + " available" + "\n\n" + "7 Roosts: 5 VP, draw 2 extra cards", (Image((f.all(Roost).num >= 7).?(f.style + "-roost").|("empty-building-5"), styles.building)))
                ) ~
                Div(Hint("Hawks\n" + f.all(f.warrior).num + " on the map\n" + f.pooled(f.warrior) + " available",
                &((Image(f.style + "-hawk-x5", styles.wr) *** (f.all(f.warrior).num / 5)) ~ (Image(f.style + "-hawk", styles.wr) *** (f.all(f.warrior).num % 5))) ~
                &((Image(f.style + "-hawk-empty", styles.wr) *** (f.pooled(f.warrior) % 5)) ~ (Image(f.style + "-hawk-x5-empty", styles.wr) *** (f.pooled(f.warrior) / 5)))), styles.warline)

            case f : Insurgent =>
                // Frog supporters have the Frog card back, so like Frog cards in hand, everyone sees them (last)
                val supporterFrogNum = f.supporters.get.%(frogBacked(_)).num
                val supporterFrogs = (supporterFrogNum > 0).??(", " + supporterFrogNum + " " + Frog.name)
                val supporterBacks = (f.supporters.num - supporterFrogNum).times(dt.CardBackInfo).merge ~ supporterFrogNum.times(Image(frogBackIcon, styles.cardbackinfo, "Frog card")).merge

                Gap ~
                FoxRabbitMouse./(s => Hint(s.name + " Base: " + f.suits.has(s).?("on the map").|("available") + ", draw 1 extra card", f.suits.has(s).?(Image(f.style + "-base-" + s.name, styles.building)).|(Image("empty-building-card", styles.building)))) ~
                Gap ~
                Image("empty-token-cost-1", styles.tokenHeight) ~
                Hint("Sympathy\n" + f.all(Sympathy).num + " on the map\n" + f.pooled(Sympathy) + " available" + "\n\n" +  "1st Sympathy: cost 1 card"       , (Image((f.all(Sympathy).num >=  1).?(f.style + "-sympathy").|("empty-token"  ), styles.token))) ~
                Hint("Sympathy\n" + f.all(Sympathy).num + " on the map\n" + f.pooled(Sympathy) + " available" + "\n\n" +  "2nd Sympathy: cost 1 card, 1 VP" , (Image((f.all(Sympathy).num >=  2).?(f.style + "-sympathy").|("empty-token-1"), styles.token))) ~
                Hint("Sympathy\n" + f.all(Sympathy).num + " on the map\n" + f.pooled(Sympathy) + " available" + "\n\n" +  "3rd Sympathy: cost 1 card, 1 VP" , (Image((f.all(Sympathy).num >=  3).?(f.style + "-sympathy").|("empty-token-1"), styles.token))) ~
                " " ~
                Image("empty-token-cost-2", styles.tokenHeight) ~
                Hint("Sympathy\n" + f.all(Sympathy).num + " on the map\n" + f.pooled(Sympathy) + " available" + "\n\n" +  "4th Sympathy: cost 2 cards, 1 VP", (Image((f.all(Sympathy).num >=  4).?(f.style + "-sympathy").|("empty-token-1"), styles.token))) ~
                Hint("Sympathy\n" + f.all(Sympathy).num + " on the map\n" + f.pooled(Sympathy) + " available" + "\n\n" +  "5th Sympathy: cost 2 cards, 2 VP", (Image((f.all(Sympathy).num >=  5).?(f.style + "-sympathy").|("empty-token-2"), styles.token))) ~
                Hint("Sympathy\n" + f.all(Sympathy).num + " on the map\n" + f.pooled(Sympathy) + " available" + "\n\n" +  "6th Sympathy: cost 2 cards, 2 VP", (Image((f.all(Sympathy).num >=  6).?(f.style + "-sympathy").|("empty-token-2"), styles.token))) ~
                Break ~
                Image("empty-token-cost-3", styles.tokenHeight) ~
                Hint("Sympathy\n" + f.all(Sympathy).num + " on the map\n" + f.pooled(Sympathy) + " available" + "\n\n" +  "7th Sympathy: cost 3 cards, 3 VP", (Image((f.all(Sympathy).num >=  7).?(f.style + "-sympathy").|("empty-token-3"), styles.token))) ~
                Hint("Sympathy\n" + f.all(Sympathy).num + " on the map\n" + f.pooled(Sympathy) + " available" + "\n\n" +  "8th Sympathy: cost 3 cards, 4 VP", (Image((f.all(Sympathy).num >=  8).?(f.style + "-sympathy").|("empty-token-4"), styles.token))) ~
                Hint("Sympathy\n" + f.all(Sympathy).num + " on the map\n" + f.pooled(Sympathy) + " available" + "\n\n" +  "9th Sympathy: cost 3 cards, 4 VP", (Image((f.all(Sympathy).num >=  9).?(f.style + "-sympathy").|("empty-token-4"), styles.token))) ~
                Hint("Sympathy\n" + f.all(Sympathy).num + " on the map\n" + f.pooled(Sympathy) + " available" + "\n\n" + "10th Sympathy: cost 3 cards, 4 VP", (Image((f.all(Sympathy).num >= 10).?(f.style + "-sympathy").|("empty-token-4"), styles.token))) ~
                Gap ~
                Gap ~
                Div(
                    f.bases.none.?(
                        (Hint("Supporters: " + (f.supporters.num == 0).?("no cards").|((f.supporters.num == 1).?("1 cards").|(f.supporters.num + " cards")) + supporterFrogs + ", max 5 cards",
                            supporterBacks ~ (5 - f.supporters.num).times(dt.CardEmptyInfo), styles.supporters5))
                        ).|(
                            (Hint("Supporters: " + (f.supporters.num == 0).?("no cards").|((f.supporters.num == 1).?("1 cards").|(f.supporters.num + " cards")) + supporterFrogs,
                            dt.CardEmptyInfo ~ supporterBacks ~ dt.CardEmptyInfo, styles.supportersX))
                        ),
                styles.centered) ~
                Gap ~
                (game.current == f).?(1.to(f.officers.num)./(_ => Image("action-black", styles.building)).take(f.acted) ~ (1.to(f.officers.num)./(_ => Image(f.style + "-action", styles.building))).drop(f.acted)) ~
                Div(Hint("Critters\n" + f.all(f.warrior).num + " on the map\n" + f.officers.num + " officer".s(f.officers.num) + "\n" + f.pooled(f.warrior) + " available",
                &(&(Image(f.style + "-critter", styles.wr) *** f.all(Critter).num) ~ &(Image(f.style + "-critter-empty", styles.wr) *** (f.pooled(Critter) / 2)) ~ &(Image(f.style + "-critter-empty", styles.wr) *** (f.pooled(Critter) - f.pooled(Critter) / 2))) ~ &(Image(f.style + "-officer", styles.wr) *** f.officers.num)), styles.warline)

            case f : Fanatic =>
                Gap ~
                FoxRabbitMouse./(s =>
                    f.outcast.has(s).?(Image("outcast-" + s + f.hated.??("-hated"), styles.token)) ~
                    (Image(f.style + "-garden-" + s.name, styles.building) *** f.all(Garden(s)).num) ~ emtb(" |2+| |3|4").drop(f.all(Garden(s)).num) ~
                    f.outcast.has(s).?(Image("outcast-" + s + f.hated.??("-hated"), styles.token))
                ).join(Break) ~
                Gap ~
                Hint("Lost Souls\n" + f.lost.some./(l => FoxRabbitMouse./(s => f.lost.count(_.suit == s) + " " + s.name).join("\n")).|("none"),
                f.lost.some./(_./(_.suit)./(s => dt.CardSuitInfo(s)).merge.pointer.onClick.param(("view-lost-souls", f))).|("~~~".spn)) ~ Break ~
                Div(Hint("Lizards\n" + f.acolytes.num + " acolyte".s(f.acolytes.num) + "\n" + f.all(f.warrior).num + " on the map\n" + f.pooled(f.warrior) + " available",
                    (f.acolytes.num > 0).?((Image(f.style + "-acolyte-x5", styles.wr) *** (f.acolytes.num / 5)) ~ (Image(f.style + "-acolyte", styles.wr) *** (f.acolytes.num % 5)) ~ Break) ~
                    &((Image(f.style + "-lizard-x5", styles.wr) *** (f.all(f.warrior).num / 5)) ~ (Image(f.style + "-lizard", styles.wr) *** (f.all(f.warrior).num % 5))) ~
                    &((Image(f.style + "-lizard-empty", styles.wr) *** (f.pooled(f.warrior) % 5)) ~ (Image(f.style + "-lizard-x5-empty", styles.wr) *** (f.pooled(f.warrior) / 5)))), styles.warline)

            case f : Trader =>
                val r1 = f.payments.$./(_.faction.asInstanceOf[WarriorFaction])
                val r2 = f.funds   .$./(_.faction.asInstanceOf[WarriorFaction])
                val r3 = f.commited.$./(_.faction.asInstanceOf[WarriorFaction])

                val tps = FoxRabbitMouse./(s => &(
                    (Image(f.style + "-trade-post-" + s.name + "-destroyed", styles.tokengl) *** f.gone.pieces.count(TradePost(s))) ~
                    (Image(f.style + "-trade-post-" + s.name, styles.tokengl) *** f.all(TradePost(s)).num) ~
                    (Image("empty-token-2", styles.tokengl) *** f.pooled(TradePost(s)))))

                Empty.div(styles.moneybox) ~
                Hint("Payments",   &&(dt.Income ~ " ".pre ~ pack(r1, 14, icon))).div(styles.moneybox) ~
                Hint("Funds",      &&(dt.Current ~ " ".pre ~ pack(r2, 14, icon))).div(styles.moneybox) ~
                Hint("Commited",   &&(dt.Swap ~ " ".pre ~ pack(r3, 14, icon))).div(styles.moneybox) ~
                &(&(tps(0)) ~ Span(" ", styles.narrow) ~ &(tps(1)) ~ Span(" ", styles.narrow) ~ &(tps(2))) ~ Break ~
                Gap ~
                (f.prices.values.forall(_ > 0)).? {
                    (
                        f.services./(s => Image(f.style + "-price-" + f.prices(s) + "-selected")(styles.price)) ~
                        Break ~
                        f.services./(s => s.img(f)(styles.service))
                    ).div(xstyles.smaller85)
                } ~
                Div(Hint("Otters\n" + f.all(f.warrior).num + " on the map\n" + f.pooled(f.warrior) + " available",
                &((Image(f.style + "-" + f.warrior + "-x5", styles.wr) *** (f.all(f.warrior).num / 5)) ~ (Image(f.style + "-" + f.warrior, styles.wr) *** (f.all(f.warrior).num % 5))) ~
                &((Image(f.style + "-" + f.warrior + "-empty", styles.wr) *** (f.pooled(f.warrior) % 5)) ~ (Image(f.style + "-" + f.warrior + "-x5-empty", styles.wr) *** (f.pooled(f.warrior) / 5)))), styles.warline)

            case f : Mischief =>
                Gap ~
                Plot.all./~(p => Image(f.style + "-" + p.name, styles.token) *** f.all(p).diff(f.hidden).num) ~
                (Image(f.style + "-plot", styles.token) *** f.hidden.num) ~
                (Image("empty-token", styles.token) *** (Plot.all./(f.pooled).sum - f.hidden.num)) ~
                (game.current == f).?(Gap ~ f.exert.?(
                    1.to(3)./(_ => Image("action-black", styles.building)) ~
                    Image("action-bird", styles.building),
                ).|(
                    1.to(3)./(_ => Image("action-black", styles.building)).take(f.acted) ~
                    1.to(3)./(_ => Image(f.style + "-action", styles.building)).drop(f.acted) ~
                    Image("action-bird", styles.building),
                )) ~
                Div(Hint("Ravens\n" + f.all(f.warrior).num + " on the map\n" + f.pooled(f.warrior) + " available",
                &((Image(f.style + "-raven-x5", styles.wr) *** (f.all(f.warrior).num / 5)) ~ (Image(f.style + "-raven", styles.wr) *** (f.all(f.warrior).num % 5))) ~
                &((Image(f.style + "-raven-empty", styles.wr) *** (f.pooled(f.warrior) % 5)) ~ (Image(f.style + "-raven-x5-empty", styles.wr) *** (f.pooled(f.warrior) / 5)))), styles.warline)

            case f : Underground =>
                Gap ~
                &((Image(f.style + "-tunnel", styles.token) *** f.all(Tunnel).num) ~ (3 - f.all(Tunnel).num).times(Image("empty-token", styles.token))) ~
                Gap ~
                &((Image(f.style + "-citadel", styles.building) *** f.all(Citadel).num) ~ emtb("1p|2p|2p").drop(f.all(Citadel).num)) ~ " " ~
                &((Image(f.style + "-market", styles.building) *** f.all(Market).num) ~ emtb("+|+|+").drop(f.all(Market).num)) ~
                Gap ~
                $(2, 3, 4)./(r => Hint(Map(2 -> "Squires", 3 -> "Nobles", 4 -> "Lords")(r), Div((f.ministers.%(_.rank == r).intersect(f.swayed)./(m => f.worked.has(m).?(m.name.spn).|(m.name.hl)) ++ (Image(f.style + "-crown-" + r, styles.building) *** (3 - (f.swayed ++ f.retired).%(_.rank == r).num)) ++ (Image(f.style + "-crown-empty", styles.building) *** f.retired.%(_.rank == r).num)).spaced.merge), styles.minister)) ~
                (game.current == f).?(Gap ~ 1.to(2)./(_ => Image("action-black", styles.building)).take(f.acted) ~ (1.to(2)./(_ => Image(f.style + "-action", styles.building))).drop(f.acted)) ~
                Div(Hint("Moles\n" + f.at(f.burrow).num + " in Burrow\n" + f.all(f.warrior).num + " on the map\n" + f.pooled(f.warrior) + " available",
                f.at(f.burrow).any.?(Gap ~ Div(&(
                    (Image(f.style + "-young-x5", styles.wr) *** (f.at(f.burrow).num / 5)) ~
                    (Image(f.style + "-young", styles.wr) *** (f.at(f.burrow).num % 5))
                ), styles.burrow, styles.inline, styles.get(f)) ~ Break) ~
                &((Image(f.style + "-mole-x5", styles.wr) *** (f.all(f.warrior).num / 5)) ~ (Image(f.style + "-mole", styles.wr) *** (f.all(f.warrior).num % 5))) ~
                &((Image(f.style + "-mole-empty", styles.wr) *** (f.pooled(f.warrior) % 5)) ~ (Image(f.style + "-mole-x5-empty", styles.wr) *** (f.pooled(f.warrior) / 5)))), styles.warline)

            case f : Horde =>
                val iiii = game.uncrafted ++ factions./~(_.forTrade)./(_.item) ++ game.ruins.values./~(_.items)
                val iii = iiii.sortBy(i => -(iiii.count(i) + f.forTrade./(_.item).has(i).??(9)))
                val ii = {
                    var r = iii.take(0)
                    var x = iii
                    while (x.any) {
                        val n = x.distinct
                        r ++= n
                        x = x.diff(n)
                    }
                    r
                }

                val ic = ii.%(f.items.command.has).sortBy(i => f.hoard.command.has(i).??(1))
                val ip = ii.%(f.items.prowess.has).sortBy(i => f.hoard.prowess.has(i).??(1))

                (Image(f.style + "-mob", styles.token) *** f.all(Mob).num) ~ (Image("empty-token", styles.token) *** f.pooled(Mob)) ~
                Gap ~
                (Image(f.style + "-stronghold", styles.building) *** f.all(Stronghold).num) ~ (Image("empty-building", styles.building) *** f.pooled(Stronghold)) ~ Break ~
                f.mood.name.hl.div(styles.minister) ~
                Div(
                    Div(Image("satchel-top-2" + (f.command == 2).??("-" + f.style), styles.ii) ~ Image("satchel-top", styles.ii) ~ Image("satchel-top-3" + (f.command == 3).??("-" + f.style), styles.ii) ~ Image("satchel-top-4" + (f.command == 4).??("-" + f.style), styles.ii), styles.satchel) ~
                    Div(Image("satchel-left-1" + (f.command == 1).??("-" + f.style), styles.iih) ~
                        f.hoard.command./(i => Image(i.imgid, styles.ii)) ~ (ic./(i => Image(i.imgid + "-empty", styles.ii)) ++ 4.times(Image("item-x-placeholder", styles.ii))).take(4).dropRight(f.hoard.command.num) ~
                        Image("satchel-right-empty", styles.iih)
                    ) ~
                    Div(Image("satchel-middle-start", styles.ii) ~ 3.times(Image("satchel-middle-cont", styles.ii)), styles.satchel) ~
                    Div(Image("satchel-left-1" + (f.prowess == 1).??("-" + f.style), styles.iih) ~
                        f.hoard.prowess./(i => Image(i.imgid, styles.ii)) ~ (ip./(i => Image(i.imgid + "-empty", styles.ii)) ++ 4.times(Image("item-x-placeholder", styles.ii))).take(4).dropRight(f.hoard.prowess.num) ~
                        Image("satchel-right-empty", styles.iih)
                    ) ~
                    Div(Image("satchel-bottom-2" + (f.prowess == 2).??("-" + f.style), styles.ii) ~ Image("satchel-bottom", styles.ii) ~ Image("satchel-bottom-3" + (f.prowess == 3).??("-" + f.style), styles.ii) ~ Image("satchel-bottom-4" + (f.prowess == 4).??("-" + f.style), styles.ii), styles.satchel)
                , xstyles.smaller85) ~
                (game.current == f).?(f.actionInfo(styles.building, styles.building)) ~
                Div(Hint("Rats\n" + f.all(f.warrior).num + " on the map\n" + f.pooled(f.warrior) + " available",
                &((Image(f.style + "-rat-x5", styles.wr) *** (f.all(f.warrior).num / 5)) ~ (Image(f.style + "-rat", styles.wr) *** (f.all(f.warrior).num % 5))) ~
                &((Image(f.style + "-rat-empty", styles.wr) *** (f.pooled(f.warrior) % 5)) ~ (Image(f.style + "-rat-x5-empty", styles.wr) *** (f.pooled(f.warrior) / 5)))), styles.warline)

            case f : Expedition =>
                Relic.types./(rt => (f.recovered(rt).$./(r => r.imgid) ++ (4 - f.recovered(rt).num).times(f.style + "-" + rt.name + "-empty"))./(Image(_, styles.token)))./(&).join(Break) ~ Break ~
                (f.wst.%(w => f.all(w).any)./(_.imgid(f)) ++ (3 - f.wst.%(w => f.all(w).any).num).times("empty-building-card"))./(Image(_, styles.building)).merge ~ Break ~
                (Retinue.all./(r => f.complete(r)./(d => f.style + "-" + r.id + "-" + d.suit.name + "-done") ++ f.retinue(r)./(d => f.style + "-" + r.id + "-" + d.suit.name)).%(_.any)./(_./(Image(_, styles.building)).merge)./(&).spaced.merge).pointer.onClick.param(("view-retinue", f)) ~ Break ~
                Div(Hint("Badgers\n" + f.all(f.warrior).num + " on the map\n" + f.pooled(f.warrior) + " available",
                &((Image(f.style + "-badger-x5", styles.wr) *** (f.all(f.warrior).num / 5)) ~ (Image(f.style + "-badger", styles.wr) *** (f.all(f.warrior).num % 5))) ~
                &((Image(f.style + "-badger-empty", styles.wr) *** (f.pooled(f.warrior) % 5)) ~ (Image(f.style + "-badger-x5-empty", styles.wr) *** (f.pooled(f.warrior) / 5)))), styles.warline)

            case f : OldExpedition =>
                Hint("Caravans\n" + f.all(Caravan).num + " on the map\n" + f.pooled(Caravan) + " available",
                    (Image(f.style + "-caravan", styles.token) *** f.all(Caravan).num) ~ (Image("empty-token", styles.token) *** f.pooled(Caravan))) ~ Break ~
                Hint("Stations\n" + f.all(Station).num + " on the map\n" + f.pooled(Station) + " available",
                    (Image(f.style + "-station", styles.building) *** f.all(Station).num) ~ (Image("empty-building", styles.building) *** f.pooled(Station))) ~ Break ~
                Hint("Mission: " + f.mission.?./(_.name).|("not chosen yet"),
                   f.mission.?./(_.name).|("~~~").styled(f)) ~ Break ~
                OldRelics.all./(r =>
                    $(Fox, Mouse, Rabbit, Bird)./(s =>
                        Image(f.rewards.contains((r, s)).?("empty-token-" + s.name).|(f.style + "-" + r.name), styles.token)).merge).join(Break) ~ Break ~
                Div(Hint("Badgers\n" + f.all(f.warrior).num + " on the map\n" + f.pooled(f.warrior) + " available",
                &((Image(f.style + "-badger-x5", styles.wr) *** (f.all(f.warrior).num / 5)) ~ (Image(f.style + "-badger", styles.wr) *** (f.all(f.warrior).num % 5))) ~
                &((Image(f.style + "-badger-empty", styles.wr) *** (f.pooled(f.warrior) % 5)) ~ (Image(f.style + "-badger-x5-empty", styles.wr) *** (f.pooled(f.warrior) / 5)))), styles.warline)

            case f : Utopia =>
                ("Corruption " ~ f.corruption.styled(styles.hit)).div(styles.minister) ~
                Hint("Corruption track\nCorruption " + f.corruption + ": morality on spaces " + (f.corruption < 7).?((f.corruption + 1) + " to 7").|("none") +
                    "\nSpace 1 never has one\nCelebrate Freedoms scores the rightmost empty space, " + f.freedom + " VP",
                    1.to(7)./(k => Image("cu-track-" + f.trackBoard + "-" + k + (k > f.corruption).??("-m"), styles.corruption)).merge) ~ Break ~
                ("Draw " ~ f.draw.hl ~ " " ~ Cards(f.draw).elem).div(styles.minister) ~
                ("Freedom " ~ f.freedom.vp).div(styles.minister) ~
                (Image(f.style + "-palace", styles.building) *** f.all(Palace).num) ~ (Image("empty-building", styles.building) *** f.pooled(Palace)) ~ Break ~
                (game.current == f).?(Gap ~ 1.to(f.acted + f.extra)./(_ => Image("action-black", styles.building)) ~ (f.acted.until(f.corruption - f.extra)./(_ => Image(f.style + "-action", styles.building)))) ~
                Div(Hint("Foxies\n" + f.all(f.warrior).num + " on the map\n" + f.pooled(f.warrior) + " available",
                &((Image(f.style + "-foxy-x5", styles.wr) *** (f.all(f.warrior).num / 5)) ~ (Image(f.style + "-foxy", styles.wr) *** (f.all(f.warrior).num % 5))) ~
                &((Image(f.style + "-foxy-empty", styles.wr) *** (f.pooled(f.warrior) % 5)) ~ (Image(f.style + "-foxy-x5-empty", styles.wr) *** (f.pooled(f.warrior) / 5)))), styles.warline)

            case f : Caster =>
                val ss = f.spells
                // ("Magic " ~ f.mana.styled(f)).div(styles.minister) ~
                (Image(f.style + "-statue", styles.token) *** f.all(Statue).num) ~ (Image("empty-token", styles.token) *** f.pooled(Statue)) ~ Break ~ Gap ~
                (Image(f.style + "-school", styles.building) *** f.all(School).num) ~ (Image("empty-building", styles.building) *** f.pooled(School)) ~ Break ~ Gap ~
                ss./(_.cost).distinct./(c => ss.%(_.cost == c)./(_.toString.hl).spaced.merge.div(styles.minister)) ~
                (Image(f.style + "-magic", styles.token) *** f.mana) ~ (Image("empty-token", styles.token) *** (8 - f.mana)) ~ Break ~
                (game.current == f).?(Gap ~ 1.to(f.acted)./(_ => Image("action-black", styles.building)) ~ (f.acted.until(4)./(_ => Image(f.style + "-action", styles.building)))) ~
                Div(Hint("Frogs\n" + f.all(f.warrior).num + " on the map\n" + f.pooled(f.warrior) + " available",
                &((Image(f.style + "-frog-x5", styles.wr) *** (f.all(f.warrior).num / 5)) ~ (Image(f.style + "-frog", styles.wr) *** (f.all(f.warrior).num % 5))) ~
                &((Image(f.style + "-frog-empty", styles.wr) *** (f.pooled(f.warrior) % 5)) ~ (Image(f.style + "-frog-x5-empty", styles.wr) *** (f.pooled(f.warrior) / 5)))), styles.warline)

            case f : Marquistadors =>
                Hint("Treaties\n" + f.treaties.num + " cards\n" + FoxRabbitMouse./(s => s.name + ": " + f.treaties.%(_.suit == s).num).join("\n") + "\nBird: " + f.treaties.%(_.suit == Bird).num,
                    ("Treaties".styled(f) ~ ": " ~ f.treaties.none.?("none".txt).|(f.treaties./(d => dt.CardSuitInfo(d.suit)).merge)).div) ~
                Hint("Outposts\n" + f.all(DMOutpost).num + " on the map\n" + f.pooled(DMOutpost) + " on the track\nDeploy " + f.deploy + ", draw " + f.draws,
                    (Image(f.style + "-ship", styles.token) *** f.all(DMShip).num) ~ (Image("empty-token", styles.token) *** f.pooled(DMShip)) ~ " " ~
                    (Image(f.style + "-outpost", styles.building) *** f.all(DMOutpost).num) ~ (Image("empty-building", styles.building) *** f.pooled(DMOutpost))) ~ Break ~ Gap ~
                Hint("Wood\n" + f.all(DMWood).num + " in clearings\n" + board.forests./(r => f.at(r).count(DMWood)).sum + " in forests\n" + f.keep.num + " in the Keep",
                    ((Image(f.style + "-wood", styles.token) *** (f.all(DMWood).num + board.forests./(r => f.at(r).count(DMWood)).sum)) ~ " " ~ "Keep".styled(f) ~ " " ~ f.keep.num.hl ~ "/8").div) ~
                (game.current == f && game.phase == Daylight).?(Gap ~ 1.to(f.acted)./(_ => Image("action-black", styles.building)) ~ (f.acted.until(3 + f.extra)./(_ => Image("action-bird", styles.building)))) ~
                Div(Hint("Marquistadors\n" + f.all(f.warrior).num + " on the map\n" + f.pooled(f.warrior) + " available",
                &((Image(f.style + "-marquistador-x5", styles.wr) *** (f.all(f.warrior).num / 5)) ~ (Image(f.style + "-marquistador", styles.wr) *** (f.all(f.warrior).num % 5))) ~
                &((Image(f.style + "-marquistador-empty", styles.wr) *** (f.pooled(f.warrior) % 5)) ~ (Image(f.style + "-marquistador-x5-empty", styles.wr) *** (f.pooled(f.warrior) / 5)))), styles.warline)

            case f : WingedMenace =>
                Hint("Infestations\n" + f.all(Infestation).num + " on the map\n" + f.pooled(Infestation) + " on the track\nTop row " + f.top + "/4 (+" + f.warriorBonus + " Spawn)\nBottom row " + f.bottom + "/4 (+" + f.drawBonus + " draws)",
                    (Image(f.style + "-infestation", styles.building) *** f.top) ~ (Image("empty-building", styles.building) *** (4 - f.top)) ~ Break ~
                    (Image(f.style + "-infestation", styles.building) *** f.bottom) ~ (Image("empty-building", styles.building) *** (4 - f.bottom))) ~ Break ~
                game.states.contains(GuanoMess).?(Hint("Guano\n" + GuanoMess.pooled(Guano) + " on the track, " + GuanoMess.all(Guano).num + " on the map",
                    ("Guano".styled(f) ~ " " ~ (Image("wm-guano", styles.token) *** GuanoMess.pooled(Guano)) ~ (GuanoMess.pooled(Guano) == 0).?("none".txt) ~ " " ~ "Nexus".styled(f) ~ " " ~ f.nexus.num.hl).div)) ~
                (game.current == f && game.phase == Evening).?(Gap ~ 1.to(f.acted)./(_ => Image("action-black", styles.building)) ~ (f.acted.until(3)./(_ => Image(f.style + "-action", styles.building)))) ~
                Div(Hint("Bats\n" + f.all(f.warrior).num + " on the map\n" + f.nexus.num + " in the Nexus\n" + f.pooled(f.warrior) + " available",
                &((Image(f.style + "-bat-x5", styles.wr) *** (f.all(f.warrior).num / 5)) ~ (Image(f.style + "-bat", styles.wr) *** (f.all(f.warrior).num % 5))) ~
                &((Image(f.style + "-bat-empty", styles.wr) *** (f.pooled(f.warrior) % 5)) ~ (Image(f.style + "-bat-x5-empty", styles.wr) *** (f.pooled(f.warrior) / 5)))), styles.warline)

            case f : UnitedDoveCorps =>
                Hint("Refugees\n" + f.refugees.num + " cards\n" + "Mandate: " + UnitedDoveCorps.mandate(f, f.mandate).text,
                    ("Refugees".styled(f) ~ " " ~ (dt.CardBack *** f.refugees.num) ~ (f.refugees.none).?(" " ~ "none".hh) ~ (f.mandate > 0).?(" " ~ UnitedDoveCorps.mandate(f, f.mandate))).div(styles.warline)) ~
                Hint("Ceasefire and Peace\n" + f.ceasefires.num + " ceasefire, " + f.peace.num + " peace on the map, " + f.tokensLeft + " left",
                    (Image(f.style + "-ceasefire", styles.token) *** f.ceasefires.num) ~ (Image(f.style + "-peace", styles.token) *** f.peace.num) ~ (Image("empty-token", styles.token) *** f.tokensLeft)) ~ Break ~
                Hint("Buildings\nClinics: " + f.pooled(DoveClinic) + " on the track\nSchools: " + f.pooled(DoveSchool) + " on the track\nDraw " + f.draws + " in Evening",
                    (Image(f.style + "-clinic", styles.building) *** f.all(DoveClinic).num) ~ (Image("empty-building", styles.building) *** f.pooled(DoveClinic)) ~ " " ~
                    (Image(f.style + "-school", styles.building) *** f.all(DoveSchool).num) ~ (Image("empty-building", styles.building) *** f.pooled(DoveSchool)) ~ " " ~ "Draw".styled(f) ~ " " ~ f.draws.hl) ~ Break ~
                (game.current == f && game.phase == Daylight && f.mandate > 0).?(Gap ~ 1.to(f.acted)./(_ => Image("action-black", styles.building)) ~ (f.acted.until(3)./(_ => Image(f.style + "-action", styles.building)))) ~
                Div(Hint("Doves\n" + f.all(f.warrior).num + " on the map\n" + f.pooled(f.warrior) + " available",
                &((Image(f.style + "-dove-x5", styles.wr) *** (f.all(f.warrior).num / 5)) ~ (Image(f.style + "-dove", styles.wr) *** (f.all(f.warrior).num % 5))) ~
                &((Image(f.style + "-dove-empty", styles.wr) *** (f.pooled(f.warrior) % 5)) ~ (Image(f.style + "-dove-x5-empty", styles.wr) *** (f.pooled(f.warrior) / 5)))), styles.warline)

            case f : ArachnidAssociation =>
                Hint("Webs\n" + (f.all(SpiderWeb).num + f.all(SpiderWebFull).num) + " in clearings, " + f.paths.num + " on paths, " + f.websLeft + " left\nCaptives: " + f.held./(h => h._3.faction.name).mkString(", "),
                    ("Webs".styled(f) ~ " " ~ (Image(f.style + "-web", styles.token) *** (f.all(SpiderWeb).num + f.paths.num - f.held.count(_._2.any))) ~ (Image(f.style + "-web-full", styles.token) *** f.held.num) ~ " " ~ f.websLeft.hl ~ " left").div(styles.warline)) ~
                Hint("Eggs\n" + f.eggs.num + " on the map, " + f.eggsLeft + " on the track\nDraw " + f.draws + " in Evening",
                    (Image(f.style + "-egg", styles.token) *** f.all(SpiderEgg).num) ~ (Image(f.style + "-hatched", styles.token) *** f.all(SpiderHatched).num) ~ (Image("empty-token", styles.token) *** f.eggsLeft) ~ " " ~ "Draw".styled(f) ~ " " ~ f.draws.hl) ~ Break ~
                Hint("Mutations\n" + f.mutations./(m => m.name + ": " + m.text).mkString("\n"),
                    ("Mutations".styled(f) ~ " " ~ (if (f.mutations.none) "none".hh else f.mutations./(_.of(f)).comma.merge : Elem)).div(styles.warline)) ~
                (game.current == f && game.phase == Daylight).?(Gap ~ 1.to(f.acted)./(_ => Image("action-black", styles.building)) ~ (f.acted.until(f.actions)./(_ => Image(f.style + "-action", styles.building)))) ~
                Div(Hint("Spiders\n" + f.all(AdultSpider).num + " adults and " + f.all(Spiderling).num + " spiderlings on the map\n" + f.pooled(AdultSpider) + " adults and " + f.pooled(Spiderling) + " spiderlings available",
                (Image(f.style + "-adult", styles.wr) *** f.all(AdultSpider).num) ~ (Image(f.style + "-adult-empty", styles.wr) *** f.pooled(AdultSpider)) ~ " " ~
                &((Image(f.style + "-spiderling-x5", styles.wr) *** (f.all(Spiderling).num / 5)) ~ (Image(f.style + "-spiderling", styles.wr) *** (f.all(Spiderling).num % 5))) ~
                &((Image(f.style + "-spiderling-empty", styles.wr) *** (f.pooled(Spiderling) % 5)) ~ (Image(f.style + "-spiderling-x5-empty", styles.wr) *** (f.pooled(Spiderling) / 5)))), styles.warline)

            case f : NoxiousBattery =>
                Hint("The Cannon\n" + f.cannon./(_.name).|("-") + (f.damaged).?(", damaged").|("") + "\nThe Bore: " + f.bore.num + " of 3 cannonballs loaded, next fire " + f.nextVP + " VP\n" + f.pooled(Cannonball) + " in the supply, " + f.all(Cannonball).num + " on the map",
                    (Image(f.style + "-cannon" + f.damaged.??("-damaged"), styles.wr) ~ " " ~ "Bore".styled(f) ~ " " ~ (Image(f.style + "-cannonball", styles.token) *** f.bore.num) ~ (Image("empty-token", styles.token) *** (3 - f.bore.num)) ~ " " ~ f.nextVP.vp).div(styles.warline)) ~
                Hint("Scent Marks\n" + f.marks.num + " on the map, " + f.pooled(ScentMark) + " on the track\nDraw " + f.draws + " in Evening, load " + f.loads,
                    (Image(f.style + "-scent", styles.token) *** f.marks.num) ~ (Image("empty-token", styles.token) *** f.pooled(ScentMark)) ~ " " ~ "Draw".styled(f) ~ " " ~ f.draws.hl ~ " " ~ "Load".styled(f) ~ " " ~ f.loads.hl) ~ Break ~
                (game.current == f && game.phase == Daylight).?(Gap ~ 1.to(f.acted)./(_ => Image("action-black", styles.building)) ~ (f.acted.until(4)./(_ => Image(f.style + "-action", styles.building)))) ~
                Div(Hint("Skunks\n" + f.all(f.warrior).num + " on the map\n" + f.pooled(f.warrior) + " available",
                &((Image(f.style + "-skunk-x5", styles.wr) *** (f.all(f.warrior).num / 5)) ~ (Image(f.style + "-skunk", styles.wr) *** (f.all(f.warrior).num % 5))) ~
                &((Image(f.style + "-skunk-empty", styles.wr) *** (f.pooled(f.warrior) % 5)) ~ (Image(f.style + "-skunk-x5-empty", styles.wr) *** (f.pooled(f.warrior) / 5)))), styles.warline)

            case f : OldManTinker =>
                Hint("Production\nLevel " + f.level + ", " + f.drones.?("drones").|("gears") + "\n" + f.tokensLeft + " of 20 tokens in the supply",
                    ("Production".styled(f) ~ " " ~ f.level.hl ~ " " ~ Image(f.style + f.drones.?("-drone").|("-gear"), styles.token) ~ " " ~ "Supply".styled(f) ~ " " ~ f.tokensLeft.hl).div) ~
                Hint("Robots (gears on each R.S.I.)\n" + TinkerRobots.robots./(b => b.name + ": " + f.rsi(b) + "/3" + (f.rsi(b) == 0).??(", broken")).mkString("\n"),
                    TinkerRobots.robots./(b => Image(f.style + "-" + b.id + (f.rsi(b) == 0).??("-broken"), styles.wr) ~ f.rsi(b).hl ~ " ").merge.div(styles.warline)) ~
                (Image(f.style + "-factory", styles.building) *** f.factories.num) ~ (Image("empty-building", styles.building) *** f.pooled(TinkerFactory)) ~ Break ~ Gap ~
                Div(Hint("Drones and gears\n" + f.onMap(Drone) + " drones and " + f.onMap(Gear) + " gears on the map\nThe Old Man: " + f.oldMan./(_.name).|("-"),
                    Image(f.style + "-old-man", styles.wr) ~ (Image(f.style + "-drone", styles.token) *** f.onMap(Drone)) ~ (Image(f.style + "-gear", styles.token) *** f.onMap(Gear))), styles.warline)

            case f : TwelveColonies =>
                Hint("The Law\n" + f.law./(l => l.name + " (" + l.kind + ", " + l.suitName + ")\n" + l.text + f.target./(t => "\nElected: " + t.toString)).|("none in effect") + f.kept./(l => "\nA Law is kept, face down, for the next Birdsong").|(""),
                    ("Law".styled(f) ~ ": " ~ f.law./(l => l.elem ~ f.target./(t => " (" ~ t.elem ~ ")")).|("none".txt)).div) ~
                Hint("Ballots\n" + factions./(e => e.name + ": " + f.ballotsOf(e)).mkString("\n") + "\nThe Public Trust: " + f.trust,
                    ("Ballots".styled(f) ~ " " ~ (Image(f.style + "-ballot", styles.token) *** f.ballotsOf(f)) ~ " " ~ "Trust".styled(f) ~ " " ~ f.trust.hl).div) ~
                (Image(f.style + "-capitol", styles.building) *** f.all(Capitol).num) ~ (Image("empty-building", styles.building) *** f.pooled(Capitol)) ~ Break ~ Gap ~
                (Image(f.style + "-common", styles.token) *** f.all(Common).num) ~ (Image("empty-token", styles.token) *** f.pooled(Common)) ~ Break ~ Gap ~
                Div(Hint("Snakes\n" + f.all(f.warrior).num + " on the map\n" + f.pooled(f.warrior) + " available\nTurtles: " + f.all(Turtle).num + " in clearings, " + f.onPaths.num + " on paths, " + f.pooled(Turtle) + " available",
                (Image(f.style + "-turtle", styles.wr) *** (f.all(Turtle).num + f.onPaths.num)) ~ (Image(f.style + "-turtle-empty", styles.wr) *** f.pooled(Turtle)) ~
                &((Image(f.style + "-snake-x5", styles.wr) *** (f.all(f.warrior).num / 5)) ~ (Image(f.style + "-snake", styles.wr) *** (f.all(f.warrior).num % 5))) ~
                &((Image(f.style + "-snake-empty", styles.wr) *** (f.pooled(f.warrior) % 5)) ~ (Image(f.style + "-snake-x5-empty", styles.wr) *** (f.pooled(f.warrior) / 5)))), styles.warline)

            case f : OrderOfTheForest =>
                Hint("The Order Card\n" + f.card./(d => d.name + " (" + d.suit.name + ")").|("none") + "\nThe Foreseen: " + f.foreseen.num + " card face down",
                    ("Order Card".styled(f) ~ ": " ~ f.card./(d => dt.CardSuitInfo(d.suit) ~ " " ~ d.elem).|("none".txt) ~ " " ~ "Foreseen".styled(f) ~ " " ~ f.foreseen.num.hl).div) ~
                Hint("The Altar\n" + f.altar.$./(_.piece.name).mkString(", ") + (f.altar.none).??("empty"),
                    ("Altar".styled(f) ~ ": " ~ f.altar.$./(u => Image(u.piece.imgid(f), styles.fund)).merge ~ f.altar.none.?("empty".txt)).div) ~
                Hint("The Ranks\n" + f.ranks.num + " of 10 enemy warriors\nScore " + OrderForestExpansion.ranksScore(f.ranks.num) + " in Evening",
                    ("Ranks".styled(f) ~ " " ~ f.ranks.num.hl ~ "/10 " ~ f.ranks.$./(u => Image(u.piece.imgid(u.faction), styles.fund)).merge).div(styles.warline)) ~
                (Image(f.style + "-soup", styles.token) *** f.all(OrderSoup).num) ~ (Image("empty-token", styles.token) *** f.pooled(OrderSoup)) ~ " " ~
                (Image(f.style + "-coins", styles.token) *** f.all(OrderCoins).num) ~ (Image("empty-token", styles.token) *** f.pooled(OrderCoins)) ~ Break ~ Gap ~
                OrderForest.suits./(s => f.pool(OrderAbbey(s)).?(Image("empty-building", styles.building)).|(Image(f.style + "-abbey-" + s.name.toLowerCase, styles.building))).merge ~ Break ~ Gap ~
                Div(Hint("Devotees\n" + f.all(f.warrior).num + " on the map\n" + f.pooled(f.warrior) + " available\nHigh Priests: " + OrderForest.suits./(s => s.name + " " + f.all(HighPriest(s)).headOption./(_.name).getOrElse(f.altar.$.exists(_.piece == HighPriest(s)).?("on the Altar").|("-"))).mkString(", "),
                OrderForest.suits.%(s => f.all(HighPriest(s)).any)./(s => Image(f.style + "-priest-" + s.name.toLowerCase, styles.wr)).merge ~
                &((Image(f.style + "-devotee-x5", styles.wr) *** (f.all(f.warrior).num / 5)) ~ (Image(f.style + "-devotee", styles.wr) *** (f.all(f.warrior).num % 5))) ~
                &((Image(f.style + "-devotee-empty", styles.wr) *** (f.pooled(f.warrior) % 5)) ~ (Image(f.style + "-devotee-x5-empty", styles.wr) *** (f.pooled(f.warrior) / 5)))), styles.warline)

            case f : BonePatrol =>
                Hint("Stashes\n" + f.all(Stash).num + " on the map\n" + f.pooled(Stash) + " on the track\nScout " + f.scouts + ", draw " + f.draws,
                    (Image(f.style + "-stash", styles.building) *** f.all(Stash).num) ~ (Image("empty-building", styles.building) *** f.pooled(Stash))) ~ Break ~ Gap ~
                Hint("Bone Collection\n" + FoxRabbitMouse./(s => s.name + ": " + f.collected(s) + "/3").join("\n"),
                    ("Collection".styled(f) ~ ": " ~ FoxRabbitMouse./~(s => (Image(f.style + "-bone-" + s.name.toLowerCase, styles.token) *** f.collected(s))).merge ~ (f.collection.num == 0).?("none".txt)).div) ~
                Hint("Rollover\n" + f.rollover.num + " bones" + (f.rollover.num >= 4).??(", ready to bury"),
                    ("Rollover".styled(f) ~ " " ~ f.rollover.num.hl ~ " " ~ "Buried".styled(f) ~ " " ~ FoxRabbitMouse./(s => f.all(BuriedBone(s)).num).sum.hl).div) ~
                (game.current == f && game.phase == Daylight).?(Gap ~ 1.to(f.acted)./(_ => Image("action-black", styles.building)) ~ (f.acted.until(3 + f.extra)./(_ => Image(f.style + "-action", styles.building)))) ~
                Div(Hint("Pugs\n" + f.all(f.warrior).num + " on the map\n" + f.pooled(f.warrior) + " available" + f.alpha./(c => "\nThe Alpha in " + c.name).|(""),
                Image(f.style + "-alpha", styles.wr) ~
                &((Image(f.style + "-pug-x5", styles.wr) *** (f.all(f.warrior).num / 5)) ~ (Image(f.style + "-pug", styles.wr) *** (f.all(f.warrior).num % 5))) ~
                &((Image(f.style + "-pug-empty", styles.wr) *** (f.pooled(f.warrior) % 5)) ~ (Image(f.style + "-pug-x5-empty", styles.wr) *** (f.pooled(f.warrior) / 5)))), styles.warline)

            case f : WarriorsWake =>
                Hint("Despair\n" + f.all(Despair).num + " on the map\n" + f.pooled(Despair) + " on the track\nScavenge: look at " + f.looks + ", take " + f.takes + f.shuffles.??(", may shuffle back"),
                    (Image(f.style + "-despair", styles.token) *** f.all(Despair).num) ~ (Image("empty-token", styles.token) *** f.pooled(Despair))) ~ Break ~ Gap ~
                Hint("The Mess\n" + f.mess.num + " warriors (" + f.enemyMess.num + " enemy)",
                    ("Mess".styled(f) ~ ": " ~ f.mess.$.none.?("empty".txt).|(f.mess.$./(u => Image(u.piece.imgid(u.faction), styles.fund)).merge)).div(styles.warline)) ~
                (game.current == f && game.wakeFrenzy.any).?(Gap ~ "Frenzy".styled(f) ~ " " ~ f.battles.hl ~ "/" ~ f.frenzy.hl) ~
                Div(Hint("Vultures\n" + f.all(f.warrior).num + " on the map\n" + f.pooled(f.warrior) + " available",
                &((Image(f.style + "-wakevulture-x5", styles.wr) *** (f.all(f.warrior).num / 5)) ~ (Image(f.style + "-wakevulture", styles.wr) *** (f.all(f.warrior).num % 5))) ~
                &((Image(f.style + "-wakevulture-empty", styles.wr) *** (f.pooled(f.warrior) % 5)) ~ (Image(f.style + "-wakevulture-x5-empty", styles.wr) *** (f.pooled(f.warrior) / 5)))), styles.warline)

            case f : Whisperers =>
                Hint("Favored Suit\n" + f.favored./(_.suit.name).mkString + "\n" + f.favoredBox.num + " warriors in the Favored box",
                    ("Favored".styled(f) ~ ": " ~ f.favored./(_.suit.elem).merge ~ " " ~ (Image(f.style + "-guildwhisperer", styles.fund) *** f.favoredBox.num)).div) ~
                Hint("Insight\n" + f.insight.size + " face down on the map\n" + f.salvage.num + " Salvage",
                    ((Image(f.style + "-insight", styles.token) *** f.insight.size) ~ " " ~ "Salvage".styled(f) ~ " " ~ f.salvage.num.hl).div) ~ Gap ~
                (Image(f.style + "-wglair", styles.building) *** f.all(WGLair).num) ~ (Image("empty-building", styles.building) *** f.pooled(WGLair)) ~ Break ~ Gap ~
                Div(Hint("Whisperers\n" + f.inForests + " in the forests\n" + f.all(f.warrior).num + " in clearings\n" + f.pooled(f.warrior) + " available",
                &((Image(f.style + "-guildwhisperer-x5", styles.wr) *** ((f.all(f.warrior).num + f.inForests) / 5)) ~ (Image(f.style + "-guildwhisperer", styles.wr) *** ((f.all(f.warrior).num + f.inForests) % 5))) ~
                &((Image(f.style + "-guildwhisperer-empty", styles.wr) *** (f.pooled(f.warrior) % 5)) ~ (Image(f.style + "-guildwhisperer-x5-empty", styles.wr) *** (f.pooled(f.warrior) / 5)))), styles.warline)

            case f : Doomsayers =>
                Hint("Demand dice\nrolled: " + f.rolled./(_.face.name).mkString(", ") + "\nunion card: " + f.card./(_.face.name).mkString(", ") + "\nin the supply: " + f.supply.num,
                    (f.rolled./(_.img).merge ~ (f.rolled.none && f.card.none).?("no dice".txt)) ~ f.card.any.?(" | ".txt ~ f.card./(_.img).merge)) ~ Break ~
                Hint("Union card\n" + f.card.num + " dice on it, " + f.locks + " locks",
                    (f.onStrike.?("Cats on Strike!".styled(styles.hit)).|("The End is Nigh!".styled(f)) ~ " " ~ f.card.num.hl ~ "/" ~ f.locks.hl).div) ~ Gap ~
                (Image(f.style + "-church", styles.building) *** f.all(Church).num) ~ (Image("empty-building", styles.building) *** f.pooled(Church)) ~ Break ~ Gap ~
                (Image(f.style + "-summoningcircle", styles.token) *** f.all(SummoningCircle).num) ~ (Image("empty-token", styles.token) *** f.pooled(SummoningCircle)) ~ Break ~ Gap ~
                Hint("Flames\n" + f.flames.num + " of " + Doomsayers.flames + " lit",
                    ("Flames".styled(f) ~ " " ~ f.flames.num.hl ~ "/" ~ Doomsayers.flames.hl).div) ~
                f.revealed.any.?(("Revealed".styled(f) ~ " " ~ f.revealed.num.hl).div) ~
                Div(Hint("Doomsayers\n" + f.all(f.warrior).num + " on the map\n" + f.pooled(f.warrior) + " available",
                &((Image(f.style + "-unioncat-x5", styles.wr) *** (f.all(f.warrior).num / 5)) ~ (Image(f.style + "-unioncat", styles.wr) *** (f.all(f.warrior).num % 5))) ~
                &((Image(f.style + "-unioncat-empty", styles.wr) *** (f.pooled(f.warrior) % 5)) ~ (Image(f.style + "-unioncat-x5-empty", styles.wr) *** (f.pooled(f.warrior) / 5)))), styles.warline)

            case f : Farmer =>
                (Image(f.style + "-grain", styles.token) *** f.all(Grain).num) ~ (Image("empty-token", styles.token) *** f.pooled(Grain)) ~ Break ~ Gap ~
                (Image(f.style + "-farm", styles.building) *** f.all(Farm).num) ~ (Image("empty-building", styles.building) *** f.pooled(Farm)) ~ Break ~ Gap ~
                (Image(f.style + "-windmill", styles.building) *** f.all(Windmill).num) ~ (Image("empty-building", styles.building) *** f.pooled(Windmill)) ~ Break ~ Gap ~
                game.candidates.intersect(factions).but(f)./(o => Image((o.style + "-" + o.as[WarriorFaction]./(_.warrior.id).|("vagabond")), styles.fund) ~ Image("attitude-" + f.foes.has(o).?("hostile").|("heart-full"), styles.attitude)).some./(_.join(Image("card-separator", styles.cardbackinfo)).div(styles.warline)).|("~~~" ~ Break) ~
                (game.current == f).?(Gap ~ 1.to(f.acted)./(_ => Image("action-black", styles.building)) ~ (f.acted.until(f.all(Farm).num + 2)./(_ => Image(f.style + "-action", styles.building)))) ~
                Div(Hint("Hamsters\n" + f.all(f.warrior).num + " on the map\n" + f.pooled(f.warrior) + " available",
                &((Image(f.style + "-hamster-x5", styles.wr) *** (f.all(f.warrior).num / 5)) ~ (Image(f.style + "-hamster", styles.wr) *** (f.all(f.warrior).num % 5))) ~
                &((Image(f.style + "-hamster-empty", styles.wr) *** (f.pooled(f.warrior) % 5)) ~ (Image(f.style + "-hamster-x5-empty", styles.wr) *** (f.pooled(f.warrior) / 5)))), styles.warline)

            case f : InvasiveEEE =>
                Hint("Enclaves\n" + f.peaceful.num + " Peaceful, " + f.militant.num + " Militant on the map\n" + f.available + " available",
                    (Image(f.style + "-peaceful", styles.token) *** f.peaceful.num) ~
                    (Image(f.style + "-militant", styles.token) *** f.militant.num) ~
                    (Image("empty-token", styles.token) *** f.available)) ~
                // (the Pond is with the deck and the discard pile, like the Lost Souls, as any player can draw from it)
                (game.current == f).?(Gap ~ 1.to(3)./(_ => Image("action-black", styles.building)).take(f.acted) ~ (1.to(3)./(_ => Image(f.style + "-action", styles.building))).drop(f.acted)) ~
                Div(Hint("Frogs\n" + f.all(f.warrior).num + " on the map\n" + f.pooled(f.warrior) + " available",
                &((Image(f.style + "-frog-x5", styles.wr) *** (f.all(f.warrior).num / 5)) ~ (Image(f.style + "-frog", styles.wr) *** (f.all(f.warrior).num % 5))) ~
                &((Image(f.style + "-frog-empty", styles.wr) *** (f.pooled(f.warrior) % 5)) ~ (Image(f.style + "-frog-x5-empty", styles.wr) *** (f.pooled(f.warrior) / 5)))), styles.warline)

            case f : InvasiveDDD =>
                FoxRabbitMouse./{ s =>
                    val p = 4 - f.pooled(PeacefulDDD(s))
                    val m = 4 - f.pooled(MilitantDDD(s))

                    Image("outcast-" + s + false.??("-hated"), styles.token) ~
                    0.until(4)./{ i =>
                        if (i < p)
                            Image(f.style + "-peaceful", styles.token)
                        else
                        if (i < p + m)
                            Image(f.style + "-militant", styles.token)
                        else
                            Image("empty-token" + f.latent(s)(i - p - m).is[MilitantDDD].??("-militant") + (i == 2).??("-card"), styles.token)
                    }
                }.join(Break) ~
                Gap ~
                (
                    (f.deck.num.formatted("%2d").hl.styled(styles.doubleFigures) ~ Image("deck-frog", styles.pile)).&.pointer.onClick.param("view-frog-deck", f)
                ).div(xstyles.smaller75) ~
                (game.current == f).?(Gap ~ 1.to(3)./(_ => Image("action-black", styles.building)).take(f.acted) ~ (1.to(3)./(_ => Image(f.style + "-action", styles.building))).drop(f.acted)) ~
                Div(Hint("Frogs\n" + f.all(f.warrior).num + " on the map\n" + f.pooled(f.warrior) + " available",
                &((Image(f.style + "-frog-x5", styles.wr) *** (f.all(f.warrior).num / 5)) ~ (Image(f.style + "-frog", styles.wr) *** (f.all(f.warrior).num % 5))) ~
                &((Image(f.style + "-frog-empty", styles.wr) *** (f.pooled(f.warrior) % 5)) ~ (Image(f.style + "-frog-x5-empty", styles.wr) *** (f.pooled(f.warrior) / 5)))), styles.warline)

            case f : InvasiveCCC =>
                FoxRabbitMouse./{ s =>
                    val p = 4 - f.pooled(PeacefulCCC(s))
                    val m = 4 - f.pooled(MilitantCCC(s))

                    Image("outcast-" + s + false.??("-hated"), styles.token) ~
                    0.until(4)./{ i =>
                        if (i < p)
                            Image(f.style + "-peaceful", styles.token)
                        else
                        if (i < p + m)
                            Image(f.style + "-militant", styles.token)
                        else
                            Image("empty-token" + f.latent(s)(i - p - m).is[MilitantCCC].??("-militant") + (i == 2).??("-card"), styles.token)
                    }
                }.join(Break) ~
                Gap ~
                (
                    (f.deck.num.formatted("%2d").hl.styled(styles.doubleFigures) ~ Image("deck-frog", styles.pile)).&.pointer.onClick.param("view-frog-deck", f) ~
                    (f.pile.num.formatted("%2d").hl.styled(styles.doubleFigures) ~ Image("pile-" + f.pile.any.?(f.pile.last.suit).|("empty"), styles.pile)).&.pointer.onClick.param("view-frog-discard", f)
                ).div(xstyles.smaller75) ~
                (game.current == f).?(Gap ~ 1.to(3 /*+ f.extra*/)./(_ => Image("action-black", styles.building)).take(f.acted) ~ (1.to(3)./(_ => Image(f.style + "-action", styles.building)) /*++ (0.until(f.extra)./(_ => Image("action-bird", styles.building)))*/).drop(f.acted)) ~
                Div(Hint("Frogs\n" + f.all(f.warrior).num + " on the map\n" + f.pooled(f.warrior) + " available",
                &((Image(f.style + "-frog-x5", styles.wr) *** (f.all(f.warrior).num / 5)) ~ (Image(f.style + "-frog", styles.wr) *** (f.all(f.warrior).num % 5))) ~
                &((Image(f.style + "-frog-empty", styles.wr) *** (f.pooled(f.warrior) % 5)) ~ (Image(f.style + "-frog-x5-empty", styles.wr) *** (f.pooled(f.warrior) / 5)))), styles.warline)

            case f : InvasiveBBB =>
                FoxRabbitMouse./{ s =>
                    val p = 4 - f.pooled(PeacefulBBB(s))
                    val m = 4 - f.pooled(MilitantBBB(s))

                    Image("outcast-" + s + false.??("-hated"), styles.token) ~
                    p.times(Image(f.style + "-peaceful", styles.token)) ~
                    m.times(Image(f.style + "-militant", styles.token)) ~
                    (Image("empty-token", styles.token) :: Image("empty-token-1", styles.token) :: Image("empty-token-2-card", styles.token) :: Image("empty-token-3", styles.token)).drop(p + m)

                }.join(Break) ~
                Gap ~
                (
                    (f.deck.num.formatted("%2d").hl.styled(styles.doubleFigures) ~ Image("deck-frog", styles.pile)).&.pointer.onClick.param("view-frog-deck", f) ~
                    (f.pile.num.formatted("%2d").hl.styled(styles.doubleFigures) ~ Image("pile-" + f.pile.any.?(f.pile.last.suit).|("empty"), styles.pile)).&.pointer.onClick.param("view-frog-discard", f)
                ).div(xstyles.smaller75) ~
                (game.current == f).?(Gap ~ 1.to(3 + f.extra)./(_ => Image("action-black", styles.building)).take(f.acted) ~ (1.to(3)./(_ => Image(f.style + "-action", styles.building)) ++ (0.until(f.extra)./(_ => Image("action-bird", styles.building)))).drop(f.acted)) ~
                Div(Hint("Frogs\n" + f.all(f.warrior).num + " on the map\n" + f.pooled(f.warrior) + " available",
                &((Image(f.style + "-frog-x5", styles.wr) *** (f.all(f.warrior).num / 5)) ~ (Image(f.style + "-frog", styles.wr) *** (f.all(f.warrior).num % 5))) ~
                &((Image(f.style + "-frog-empty", styles.wr) *** (f.pooled(f.warrior) % 5)) ~ (Image(f.style + "-frog-x5-empty", styles.wr) *** (f.pooled(f.warrior) / 5)))), styles.warline)

            case f : InvasiveAAA =>
                FoxRabbitMouse./{ s =>
                    val p = 4 - f.pooled(PeacefulAAA(s))
                    val m = 4 - f.pooled(MilitantAAA(s))

                    Image("outcast-" + s + false.??("-hated"), styles.token) ~
                    p.times(Image(f.style + "-peaceful", styles.token)) ~
                    m.times(Image(f.style + "-militant", styles.token)) ~
                    (Image("empty-token", styles.token) :: Image("empty-token-1", styles.token) :: Image("empty-token-2-card", styles.token) :: Image("empty-token-3", styles.token)).drop(p + m)

                }.join(Break) ~
                Gap ~
                (
                    (f.deck.num.formatted("%2d").hl.styled(styles.doubleFigures) ~ Image("deck-frog", styles.pile)).pointer.onClick.param("view-frog-deck", f) ~
                    (f.pile.num.formatted("%2d").hl.styled(styles.doubleFigures) ~ Image("pile-" + f.pile.any.?(f.pile.last.suit).|("empty"), styles.pile)).pointer.onClick.param("view-frog-discard", f)
                ).div(xstyles.smaller75) ~
                (game.current == f).?(Gap ~ 1.to(3 + f.extra)./(_ => Image("action-black", styles.building)).take(f.acted) ~ (1.to(3)./(_ => Image(f.style + "-action", styles.building)) ++ (0.until(f.extra)./(_ => Image("action-bird", styles.building)))).drop(f.acted)) ~
                Div(Hint("Frogs\n" + f.all(f.warrior).num + " on the map\n" + f.pooled(f.warrior) + " available",
                &((Image(f.style + "-frog-x5", styles.wr) *** (f.all(f.warrior).num / 5)) ~ (Image(f.style + "-frog", styles.wr) *** (f.all(f.warrior).num % 5))) ~
                &((Image(f.style + "-frog-empty", styles.wr) *** (f.pooled(f.warrior) % 5)) ~ (Image(f.style + "-frog-x5-empty", styles.wr) *** (f.pooled(f.warrior) / 5)))), styles.warline)

            case f : LegalAAA =>
                val edicts = f.edicts./(e => (
                    (e.name.styled(f)).div(styles.effect).pointer.onClick.param(e) ~ (e == RouseLoyalists).??(f.loyalists./(d => dt.CardSuitInfo(d.suit).pointer.onClick.param(d)))
                )).merge

                f.all(ConvenedAAA).num.times(Image(f.style + "-convened", styles.token)) ~ f.all(AssemblyAAA).num.times(Image(f.style + "-assembly", styles.token)) ~ (f.pooled(AssemblyAAA) + f.pooled(ConvenedAAA) - 12).times(Image("empty-token", styles.token)) ~ Break ~ Gap ~
                f.all(CommuneAAA).num.times(Image(f.style + "-commune", styles.building)) ~ f.pooled(CommuneAAA).times(Image("empty-building", styles.building)) ~ Break ~ Gap ~
                edicts ~
                Div(Hint("Bats\n" + f.all(f.warrior).num + " on the map\n" + f.pooled(f.warrior) + " available",
                &((Image(f.style + "-bat-x5", styles.wr) *** (f.all(f.warrior).num / 5)) ~ (Image(f.style + "-bat", styles.wr) *** (f.all(f.warrior).num % 5))) ~
                &((Image(f.style + "-bat-empty", styles.wr) *** (f.pooled(f.warrior) % 5)) ~ (Image(f.style + "-bat-x5-empty", styles.wr) *** (f.pooled(f.warrior) / 5)))), styles.warline)

            case f : Council =>
                val placed = f.placedAssemblies

                Hint("Assemblies\n" + f.all(GoverningAssembly).num + " Governing, " + f.all(ClosedAssembly).num + " Closed on the map\n" + (Council.maxAssemblies - placed) + " on the track\n" + (placed / 2) + " card draw icons showing",
                    0.until(Council.maxAssemblies)./(i => (i < placed).?(Image("empty-token" + (i % 2 == 1).??("-card"), styles.token)).|(Image(f.style + "-assembly", styles.token))).merge) ~ Break ~
                f.all(GoverningAssembly)./(_ => Image(f.style + "-convened", styles.token)).merge ~ f.all(ClosedAssembly)./(_ => Image(f.style + "-assembly", styles.token)).merge ~ Break ~ Gap ~
                Hint("Loyalists\n" + f.loyalists.$.num + " of " + Council.maxLoyalists,
                    (Image(f.style + "-bat", styles.wr, styles.hanging) *** f.loyalists.$.num) ~ (Image(f.style + "-bat-empty", styles.wr, styles.hanging) *** (Council.maxLoyalists - f.loyalists.$.num))) ~ Break ~
                f.revealed./(d => dt.CardSuitInfo(d.suit).pointer.onClick.param(d)).merge ~
                Div(Hint("Bats\n" + f.all(f.warrior).num + " on the map\n" + f.pooled(f.warrior) + " available",
                &((Image(f.style + "-bat-x5", styles.wr) *** (f.all(f.warrior).num / 5)) ~ (Image(f.style + "-bat", styles.wr) *** (f.all(f.warrior).num % 5))) ~
                &((Image(f.style + "-bat-empty", styles.wr) *** (f.pooled(f.warrior) % 5)) ~ (Image(f.style + "-bat-x5-empty", styles.wr) *** (f.pooled(f.warrior) / 5)))), styles.warline)

            case f : AbductAAA =>
                f.phases./(p => (Image(f.style + "-captain-" + p, styles.wr) ~ " " ~ f.characters(p).name.hl).div(styles.minister) ~ (f.items(p)./(i => Image(i.imgid, styles.ii)) ++ f.incoming(p)./(i => Image(i.exhaust.imgid, styles.ii))).merge.div(xstyles.smaller85)) ~
                Div(Hint("Skunks\n" + f.all(f.warrior).num + " on the map\n" + f.pooled(f.warrior) + " available",
                &((Image(f.style + "-skunk-x5", styles.wr) *** (f.allr(f.warrior).num / 5)) ~ (Image(f.style + "-skunk", styles.wr) *** (f.allr(f.warrior).num % 5))) ~
                &((Image(f.style + "-skunk-empty", styles.wr) *** (f.pooled(f.warrior) % 5)) ~ (Image(f.style + "-skunk-x5-empty", styles.wr) *** (f.pooled(f.warrior) / 5)))), styles.warline) ~
                Gap ~ Gap ~ f.bag./(i => Image(i.exhaust.imgid, styles.ii)).merge.div(xstyles.smaller75)

            case f : Knaves =>
                f.captains.indexed./((k, i) => Hint(k.name + "\n" + k.text, (Image(f.style + "-captain-" + k.name.toLowerCase, styles.wr) ~ " " ~ f.is(k).?(k.name.hl).|(f.retired.has(k).?(k.name.txt).|(k.name.styled(f))) ~ f.status(k)./(t => (" " + t).txt)).div(styles.minister))).merge ~
                Hint("Acclaim\n" + f.all(Acclaim).num + " on the map\n" + f.pooled(Acclaim) + " available",
                    (Image("empty-token", styles.token) *** f.all(Acclaim).num) ~ (Image(f.style + "-acclaim", styles.token) *** f.pooled(Acclaim))) ~ Break ~
                f.prisoners.any.?(Hint("Prisoners\n" + f.prisoners.num + " in the forests", prisonerLine(f, styles.wr).div)).|(Empty) ~
                Div(Hint("Skunks\n" + f.allr(f.warrior).num + " on the map\n" + f.pooled(f.warrior) + " available",
                &((Image(f.style + "-skunk-x5", styles.wr) *** (f.allr(f.warrior).num / 5)) ~ (Image(f.style + "-skunk", styles.wr) *** (f.allr(f.warrior).num % 5))) ~
                &((Image(f.style + "-skunk-empty", styles.wr) *** (f.pooled(f.warrior) % 5)) ~ (Image(f.style + "-skunk-x5-empty", styles.wr) *** (f.pooled(f.warrior) / 5)))), styles.warline)

            case f : Hero =>
                val track = f.inv.intersect(Item.track).sort./(_.item)
                val satchel = f.inv.diff(Item.track).sort
                val columns = 3 + track.count(Bag)
                val (row1, row2) = satchel.splitAt((satchel.num + 1) / 2)

                Gap ~
                f.quests.some./(_./(s => Image("quest-" + s.name, styles.token)).merge).|("~~~") ~ Break ~
                game.candidates./~(o => f.attitude.get(o)).but(Indifferent).any.?(Div(game.candidates./~(o => f.attitude.get(o).but(Indifferent)./(a => &(Image((o.style + "-" + o.asInstanceOf[WarriorFaction].warrior.id), styles.fund) ~ (a match {
                    case Hostile => Image("attitude-hostile", styles.attitude)
                    case Amiable => Image("attitude-heart-full", styles.attitude) ~ (Image("attitude-heart-empty", styles.attitude) *** f.aid.get(o).|(0))
                    case Friendly => (Image("attitude-heart-full", styles.attitude) *** 2) ~ (Image("attitude-heart-empty", styles.attitude) *** f.aid.get(o).|(0))
                    case Allied => (Image("attitude-heart-full", styles.attitude) *** 3) ~ Empty
                })))).join(Image("card-separator", styles.cardbackinfo)), styles.warline)).|("~~~" ~ Break) ~
                Gap ~
                Div(
                    track.but(Bag).any.?(Div(track.but(Bag)./(i => Image(i.imgid, styles.ii)).merge)) ~
                    Div((Image("satchel-top", styles.ii) *** columns).merge, styles.satchel) ~
                    Div(row1./(i => Image(i.imgid, styles.ii)) ~ (Image("item-x-placeholder", styles.ii) *** (columns - row1.num))) ~
                    Div(row2./(i => Image(i.imgid, styles.ii)) ~ (Image("item-x-placeholder", styles.ii) *** (columns - row2.num))) ~
                    Div((Image("satchel-bottom", styles.ii) *** columns).merge, styles.satchel) ~
                    track.%(_ == Bag).any.?(Div((Image("item-x-spacer", styles.ii) *** 3) ~ track.%(_ == Bag)./(i => Image(i.imgid, styles.ii))))
                , xstyles.smaller85)
        }

        // a Clockwork bot: its difficulty, traits and the order card it revealed this turn
        val bot : Elem = f.as[Clockwork]./{ b =>
            val st = game.states(b).asInstanceOf[ClockworkState]
            Hint("Bot, " + st.difficulty.name + " difficulty" + st.traits.any.??("\nTraits: " + st.traits./(_.name).mkString(", ")) + st.orderCard./(d => "\nOrder card: " + d.name).|(""),
                (("Bot".txt ~ " " ~ st.difficulty.name.hh ~ st.traits.any.?(" +" ~ st.traits.num.hl ~ " " ~ (st.traits.num > 1).?("traits").|("trait")).|(Empty)) ~ st.orderCard./(d => " order ".txt ~ d.name.styled(d.suit)).|(Empty)).div(xstyles.smaller85))
        }.|(Empty)

        val s = Gap ~ title ~ bot ~ vphand ~ fs.div(styles.warline) ~ effects ~ trade

        container.replace(s.div(xstyles.fillHeight).pointer.onClick.param(f), nameres, {
            case List(f, "fun-name") =>
                currentGame.ui.funNames = currentGame.ui.funNames.not
                updateStatus()

            case List(f, x) => onClick(x)
            case f : Faction => onFactionStatus(f, false)
            case x => onClick(x)
        })

        if (f == game.current)
            container.attach.parent.style.outline = "0.2ch solid #aaaaaa"
        else
        if (game.highlightFaction.has(f))
            container.attach.parent.style.outline = "0.2ch dashed #aaaaaa"
        else
            container.attach.parent.style.outline = ""
    }

    case class CardPeekByDesc(self : F) extends UndoDescriptor {
        def elem(count : Int) = "card peek".s(count).spn(xstyles.error) ~ " by " ~ factionElem(self)
    }

    override def describeActionForUndo(a : ExternalAction, self : |[F]) : $[UndoDescriptor] = $(
        a.unwrap @@ {
            case CodebreakersAction(f, _, _) => CardPeekByDesc(f)
            case a : ForcedAction =>
                a.productIterator.$.of[F] @@ {
                    case f :: _ if self.has(f).not => ActionByDesc(f)
                    case _ => NoDesc
                }
            case a => NoDesc
        }
    ).but(NoDesc).some.|(super.describeActionForUndo(a, self))

    def overlayScrollX(e : Elem) = overlayScroll(e)(styles.seeThroughInner).onClick
    def overlayFitX(e : Elem) = overlayFit(e)(styles.seeThroughInner).onClick

    def showOverlay(e : Elem, onClick : Any => Unit) {
        overlayPane.vis()

        overlayPane.replace(e, resources, onClick)
    }

    def tokenLine(id : Int => String, count : Int, rest : Int, empty : Int => String = _ => "empty-token") =
        0.until(count + rest)./(n => Image((n < count).?(id(n)).|(empty(n)))(styles.token3x)).merge.div

    def buildingLine(id : Int => String, count : Int, rest : Int, empty : Int => String = _ => "empty-building") =
        0.until(count + rest)./(n => Image((n < count).?(id(n)).|(empty(n)))(styles.building3x)).merge.div

    def itemLine(id : Int => String, count : Int, total : Int, empty : Int => String = _ => "item-x-placeholder") =
        0.until(total)./(n => Image((n < count).?(id(n)).|(empty(n)))(styles.iii)).merge.div

    def warriorLine(id : String, count : Int, rest : Int) = helper.&(
        helper.&((Image(id + "-x5"   , styles.wr3x) *** (count / 5)) ~ (Image(id              , styles.wr3x) *** (count % 5))) ~
        helper.&((Image(id + "-empty", styles.wr3x) *** (rest  % 5)) ~ (Image(id + "-x5-empty", styles.wr3x) *** (rest  / 5)))
    )

    def warriorLineExtra(id : String, al : String, count : Int, extra : Int, rest : Int) = helper.&(
        helper.&((Image(id + "-x5"   , styles.wr3x) *** (count / 5)) ~ (Image(id              , styles.wr3x) *** (count % 5))) ~
        helper.&((Image(al + "-x5"   , styles.wr3x) *** (extra / 5)) ~ (Image(al              , styles.wr3x) *** (extra % 5))) ~
        helper.&((Image(id + "-empty", styles.wr3x) *** (rest  % 5)) ~ (Image(id + "-x5-empty", styles.wr3x) *** (rest  / 5)))
    )

    // The Knaves' prisoners as figures, grouped by faction in turn order
    def prisonerLine(f : Knaves, style : Style) =
        f.prisoners.sortBy(p => game.factions.indexOf(p.faction))./(p => Image(p.imgid, style)).merge

    def warriorLineNoGroup(id : String, count : Int, rest : Int) = helper.&(
        helper.&(Image(id, styles.wr3x) *** count) ~ helper.&(Image(id + "-empty", styles.wr3x) *** rest)
    )

    // The shared deck's card back
    // Frog cards (also when held as another suit with Companions) have the Frog card back
    def frogBacked(d : DeckCard) : Boolean = d @@ {
        case DisguisedCard(c, _) => frogBacked(c)
        case d => d.suit == Frog
    }

    // The Homeland Frog cards have the official back (from the TTS Homeland mod), the playtest ones the old art
    def homelandFrogs = factions.of[InvasiveEEE].any
    def frogBackArt = homelandFrogs.?("hl-card-frog-back-art").|("card-frog-back-art")
    def frogBackIcon = homelandFrogs.?("card-back-frog-hl").|("card-back-frog")
    def frogDeckIcon = homelandFrogs.?("deck-frog-hl").|("deck-frog")

    // A faction's hand as the other players see it: the card backs, the Frog cards last
    def handBacks(f : Faction) =
        f.hand.get.sortBy(frogBacked(_))./{ d => Div(Image(frogBacked(d).?(frogBackArt).|(deckBack), styles.card), xstyles.info, xstyles.xx, xstyles.chm, xstyles.chp, styles.inline, styles.margined) }.merge

    def deckBack = game.options.of[DeckOption].lastOption @@ {
        case Some(ExilesDeck) => "card-back-art-ep"
        case Some(SquiresDeck) => "card-back-art-sd"
        case Some(FrankenDeck) => "card-back-art-fd"
        case Some(DarkDeck) => "card-back-art-dd"
        case Some(UpstartsDeck) => "card-back-art-ur"
        case Some(SorceryDeck) => "card-back-art-se"
        case _ => "card-back-art"
    }

    def boardImage(f : Faction) : |[String] = f @@ {
        case _ : Feline => Some("mc-board")
        case EE => Some("ee-board")
        case _ : Aviary => Some("ed-board")
        case DV => Some("dv-board")
        case NW => Some("nw-board")
        case _ : Marquistadors => Some("dm-board")
        case _ : Insurgent => Some("wa-board")
        case _ : Hero => Some("vb-board")
        case _ : Trader => Some("rf-board")
        case _ : Fanatic => Some("lc-board")
        case _ : Mischief => Some("cc-board")
        case _ : Underground => Some("ud-board")
        case _ : Horde => Some("lh-board")
        case _ : Expedition => Some("ki-board")
        case _ : Council => Some("tc-board-h")
        case _ : Knaves => Some("kd-board-h")
        case CU => Some("cu-board-v1")
        case CUv2 => Some("cu-board-v3")
        case _ : Caster => Some("xc-board")
        case _ : Farmer => Some("fh-board-v2")
        case _ : WarriorsWake => Some("ww-board")
        case _ : BonePatrol => Some("bp-board")
        case _ : WingedMenace => Some("wm-board")
        case _ : OrderOfTheForest => Some("of-board")
        case _ : TwelveColonies => Some("tw-board")
        case _ : OldManTinker => Some("omt-board")
        case _ : NoxiousBattery => Some("nx-board")
        case _ : UnitedDoveCorps => Some("udc-board")
        case _ : ArachnidAssociation => Some("aa-board")
        case _ : Doomsayers => Some("du-board")
        case _ : Whisperers => Some("wg-board")
        case _ : OldExpedition => Some("ok-board")
        case _ : InvasiveEEE => Some("hld-board")
        case _ : InvasiveDDD => Some("ld-board-d")
        case _ : InvasiveCCC => Some("ld-board-c")
        case _ : InvasiveBBB => Some("ld-board")
        case _ : InvasiveAAA => Some("td-board")
        case _ : LegalAAA => Some("tc-board-a")
        case _ : AbductAAA => Some("kd-board-a")
        case _ => None
    }

    def onFactionStatus(implicit faction : Faction, isMore : Boolean, chapter : |[String] = None) : Unit = {
        def desc(l : Any*) = game.desc(l : _*).div
        def more(l : Any*) = isMore.?(desc(l : _*))
        def less(l : Any*) = isMore.not.?(desc(l : _*))
        def moreGap = isMore.?(HGap)
        def lessGap = isMore.not.?(HGap)

        def info() =
            FanInfo.pnpLink(faction)./(l => desc(l) ~ HGap) ~
            less(("More Info".hh).div.div(xstyles.choice)(xstyles.xx)(xstyles.chm)(xstyles.chp)(xstyles.thu)(xlo.fullwidth)(new CustomStyle(rules.width("60ex"))(new StylePrefix("test")){}).pointer.onClick.param(faction, !isMore)) ~
            more(("Less Info".hh).div.div(xstyles.choice)(xstyles.xx)(xstyles.chm)(xstyles.chp)(xstyles.thu)(xlo.fullwidth)(new CustomStyle(rules.width("60ex"))(new StylePrefix("test")){}).pointer.onClick.param(faction, !isMore))

        def phases(l : String*) = desc(l.toList.flatMap(p => List(dt.Arrow, p.styled(styles.phase))).drop(1) : _*)

        def close : Any => Unit = {
            case (f : Faction, more : Boolean) => onFactionStatus(f, more, None)
            case _ =>
                overlayPane.invis()
                overlayPane.clear()
        }

        faction @@ {
            // a Clockwork bot: its board, difficulty, traits and order card, with a link to its chapter of the Law of Rootbotics
            case f : Clockwork if game.states.contains(f) =>
                val st = game.states(f).asInstanceOf[ClockworkState]
                val slug = f @@ {
                    case _ : MechanicalMarquise => "mechanical-marquise-20"
                    case _ : ElectricEyrie => "electric-eyrie"
                    case _ : AutomatedAlliance => "automated-alliance"
                    case _ : Vagabot => "vagabot"
                    case _ : LogicalLizards => "logical-lizards"
                    case _ : RiverfolkRobots => "riverfolk-robots"
                    case _ : DrillbitDuchy => "drillbit-duchy"
                    case _ : CogwheelCorvids => "cogwheel-corvids"
                    case _ => "new-rules"
                }

                showOverlay(overlayScrollX((
                    HGap ~
                    HGap ~
                    f.elem.larger.larger ~
                    HGap ~
                    desc("A " ~ "Clockwork".hh ~ " bot: it plays by its order card and its board's rules, draws no cards (it scores " ~ 1.vp ~ " instead) and never ambushes.") ~
                    HGap ~
                    boardImage(f)./(Image(_)(styles.factionboard)) ~
                    HGap ~
                    desc("Difficulty".hh ~ ": ") ~ Clockwork.difficultyText(f, st.difficulty)./(e => desc(e)).merge ~
                    HGap ~
                    st.traits.any.?(desc("Traits".hh) ~ st.traits./(t => desc(t.name.styled(f).styled(xstyles.bold) ~ SpacedDash ~ t.text)).merge).|(desc("No traits")) ~
                    HGap ~
                    st.orderCard./(d => desc("Order card".hh ~ ": " ~ d.name.styled(d.suit))).|(Empty) ~
                    HGap ~
                    desc("The rules: " ~ Link("https://www.therootdatabase.com/law/" + slug + "/en/", f.name + " in the Law of Rootbotics", $(xstyles.link)) ~ ", and the " ~ Link("https://www.therootdatabase.com/law/new-rules/en/", "general bot rules", $(xstyles.link)) ~ ".") ~
                    HGap ~
                    HGap
                ).div(xlo.flexvcenter)), close)

            case f if game.states.contains(f).not =>
                showOverlay(overlayScrollX((
                    HGap ~
                    HGap ~
                    HGap ~
                    f.elem.larger.larger ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    boardImage(f)./(Image(_)(styles.factionboard)) ~
                    HGap ~
                    HGap ~
                    desc("Not set up yet") ~
                    FanInfo.pnpLink(f)./(l => HGap ~ desc(l)) ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap
                ).div(xlo.flexvcenter)), close)

            case f : Underground if chapter.has("ministers") =>
                showOverlay(overlayScrollX((
                    HGap ~
                    HGap ~
                    HGap ~
                    f.name.f.larger ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    desc("Ministers".hl.larger.larger) ~
                    f.ministers./{ minister =>
                        val swayed = f.swayed.has(minister)
                        val lost = swayed.not && (f.swayed ++ f.retired).%(_.rank == minister.rank).num >= 3
                        HGap ~
                        HGap ~
                        HGap ~
                        HGap ~
                        desc() ~
                        desc(minister.name.styled(f).larger ~ swayed.?(FigureSpace ~ Image(f.style + "-crown-" + minister.rank, styles.crown)) ~ lost.?(FigureSpace ~ Image(f.style + "-crown-empty", styles.crown))) ~
                        (swayed.not && lost.not).?(desc(minister.rank.times(dt.CardBackInfo).merge, dt.Arrow, (minister.rank - 1).vp)) ~
                        HGap ~
                        Image("info:minister-" + minister.short)(styles.card) ~
                        HGap ~
                        desc(minister.long(f)) ~
                        HGap ~
                        HGap ~
                        HGap ~
                        HGap ~
                        HGap ~
                        HGap ~
                        HGap
                    } ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap
                ).div(xlo.flexvcenter)), {
                    case (f : Faction, "moods") => onFactionStatus(f, false, Some("moods"))
                    case (f : Faction, more : Boolean) => onFactionStatus(f, more, None)
                    case _ =>
                        overlayPane.invis()
                        overlayPane.clear()
                })

            case f : Underground if chapter.none =>
                val sway = min(clearings.%(f.present).num, f.hand.num)
                val potential = f.ministers.diff(f.swayed).%(_.rank <= sway).%(m => (f.swayed ++ f.retired).%(_.rank == m.rank).num < 3)

                showOverlay(overlayScrollX((
                    HGap ~
                    HGap ~
                    HGap ~
                    f.name.f.larger.larger ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    boardImage(f)./(Image(_)(styles.factionboard)) ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    desc("Recruit".styled(styles.phase), dt.Arrow, "Assembly".styled(styles.phase), dt.Arrow, "Parliament".styled(styles.phase), dt.Arrow, "Sway".styled(styles.phase), dt.Arrow, "Return Revealed".styled(styles.phase), dt.Arrow, "Craft".styled(styles.phase)) ~
                    moreGap ~
                    moreGap ~
                    moreGap ~
                    moreGap ~
                    more("Assembly".hl.larger) ~
                    more("Two times", "move".hh, Comma, "", "battle".hh, Comma, "", "build".hh, Comma, "", "recruit".hh, "or", "dig".hh, Dot) ~
                    moreGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    less("Tunnels".hl.larger) ~
                    more("Tunnel".hl.larger, "is a", "token".hh, Comma, "it", "connects".hh, "the", Burrow(f), "to the clearing it is in.") ~
                    more("Can be", "dug".hh, "in any clearing discarding a matching", "card".hh, "during", "Assembly".f, Dot) ~
                    more("If all", Tunnel.sof(f), "are on the map, an old one can be rerouted when digging.") ~
                    tokenLine(_ => f.style + "-tunnel", f.all(Tunnel).num, f.pooled(Tunnel)) ~
                    f.all(Tunnel).some./(l => desc("Connect" ~ (f.all(Tunnel).num == 1).??("s"), Burrow(f), "to", l./(_.elem).commaAnd)) ~
                    moreGap ~
                    moreGap ~
                    moreGap ~
                    moreGap ~
                    moreGap ~
                    more("Parlament".hl.larger) ~
                    more("Take an action of each", "minister".hh, "in any order.") ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    desc("Sway".hl.larger) ~
                    more("Can sway one", "Minister".f, "per turn,") ~
                    more("revealing", "cards".hh, "up to his", "rank".hh, Comma) ~
                    more("each card matching a different", "clearing".hh, "where present.") ~
                    more("Gain", "1".styled(styles.vp) ~ "/" ~ "2".styled(styles.vp) ~ "/" ~ "3".styled(styles.vp) ~ " " ~ "vp".styled(styles.vp) ~ " and a " ~ "Crown".hh ~ " swaying.") ~
                    clearings.exists(f.present).?(
                        moreGap ~
                        moreGap ~
                        moreGap ~
                        moreGap ~
                        desc("Presence in", clearings.%(f.present)./(_.elem).comma, f.hand.any.$("and", f.hand.num.hl, "card".s(f.hand.num), "in hand", potential.any.?(Comma).|(Dot))) ~
                        potential.any.?(desc("might".hh, "be able to sway",
                            $(
                                (potential.exists(_.rank == 2)).?("a " ~ "Squire".f),
                                (potential.exists(_.rank == 3)).?("a " ~ "Noble".f),
                                (potential.exists(_.rank == 4)).?("a " ~ "Lord".f)
                            ).flatten.commaOr, Dot
                        ))
                    ) ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    desc("Ministers".hl.larger) ~
                    $(2, 3, 4).%(r => f.swayed.exists(_.rank == r))./(r =>
                        desc(
                            isMore.?(r @@ {
                                case 2 => "Squires:".hh
                                case 3 => "Nobles:".hh
                                case 4 => "Lords:".hh
                            }),
                            f.swayed.%(_.rank == r)./(m => m.of(f).larger ~ FigureSpace ~ Image(f.style + "-crown-" + m.rank, styles.crown)).join(FigureSpace ~ FigureSpace ~ FigureSpace)
                        )
                    ) ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    desc("Crowns".hl.larger) ~
                    desc(f.ministers.diff(f.swayed).diff(f.retired)./(m => Image(f.style + "-crown-" + m.rank, styles.crown)).merge) ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    more("Buildings".hl.larger) ~
                    more("Can build in a", "ruled".hh, "clearing,") ~
                    more("revealing".f, "a", "matching".hh, "card during", "Assembly".f, Comma) ~
                    more("or", "any".hh, "card with", Foremole.of(f), Dot) ~
                    more("Both", Citadel.sof(f), "and", Market.sof(f), "allow", "crafting".hh, Dot) ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    less("Citadels".hl.larger) ~
                    more("Citadel".hl.larger, "is a", "building".hh, Comma, "it increases", "recruiting".hh, Dot) ~
                    buildingLine(_ => f.style + "-citadel", f.all(Citadel).num, f.pooled(Citadel), i => "empty-building-mole-" + (i > 0).?(2).|(1)) ~
                    f.all(Citadel).use { l =>
                        val r = $(1, 2, 4, 6)(l.num)
                        less("Recruit", r.hlb.larger, "Mole".s(r).f,                                          l.any.?(Comma), l.any.?((           "craft", l./(_.asset)./(dt.CraftSuit).merge))) ~
                        more("Recruit", r.hlb.larger, "Mole".s(r).f, "in", Burrow(f), "at the start of turn", l.any.?(Comma), l.any.?(("provide", "craft", l./(_.asset)./(dt.CraftSuit).merge)))
                    } ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    less("Markets".hl.larger) ~
                    more("Market".hl.larger, "is a", "building".hh, Comma, "it provides additional", "card".hh, "draw.") ~
                    buildingLine(_ => f.style + "-market", f.all(Market).num, f.pooled(Market), _ => "empty-building-card") ~
                    f.all(Market).use { l =>
                        val r = 1 + l.num
                        less("Draw", r.hlb.larger, "card".s(r).hh,                       l.any.?(Comma), l.any.?((           "craft", l./(_.asset)./(dt.CraftSuit).merge))) ~
                        more("Draw", r.hlb.larger, "card".s(r).hh, "at the end of turn", l.any.?(Comma), l.any.?(("provide", "craft", l./(_.asset)./(dt.CraftSuit).merge)))
                    } ~
                    moreGap ~
                    moreGap ~
                    moreGap ~
                    moreGap ~
                    moreGap ~
                    more("The Price of Failure".hl.larger) ~
                    more("If", "any".hh, "number of", Citadel.sof(f), "or", Market.sof(f), "are removed,") ~
                    more("the highest ranking", "Minister".f, "goes away,") ~
                    more("and a", "random card".hh, "is discarded.") ~
                    moreGap ~
                    moreGap ~
                    moreGap ~
                    moreGap ~
                    moreGap ~
                    more("Revealed Cards".hl.larger) ~
                    more("All revealed", "Bird".styled(Bird), "cards are discarded,") ~
                    more("the rest goes back to the hand.") ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    less("Moles".hl.larger) ~
                    more("Moles".hl.larger, "are", "warriors".hh, Comma, "they", "battle".hh, "and provide", "rule".hh) ~
                    desc(f.all(f.warrior).num.hl.larger, "on the map,", f.at(f.burrow).num.hl.larger, "in", Burrow(f), Comma, f.pooled(f.warrior).hl.larger, "in reserve") ~
                    HGap ~
                    warriorLineExtra(f.style + "-mole", f.style + "-young", f.all(f.warrior).num, f.at(f.burrow).num, f.pooled(f.warrior)) ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    info() ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    ("Ministers".styled(f)).div.div(xstyles.choice)(xstyles.xx)(xstyles.chm)(xstyles.chp)(xstyles.thu)(xlo.fullwidth)(new CustomStyle(rules.width("60ex"))(new StylePrefix("test")){}).pointer.onClick.param(f, "ministers") ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap
                ).div(xlo.flexvcenter)), {
                    case (f : Faction, "ministers") => onFactionStatus(f, false, Some("ministers"))
                    case (f : Faction, more : Boolean) => onFactionStatus(f, more, None)
                    case _ =>
                        overlayPane.invis()
                        overlayPane.clear()
                })


            case f : Horde if chapter.none =>
                showOverlay(overlayScrollX((
                    // Image("info:lord-of-the-hundreds-1")(styles.illustration) ~
                    HGap ~
                    HGap ~
                    HGap ~
                    f.name.f.larger.larger ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    boardImage(f)./(Image(_)(styles.factionboard)) ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    desc("Raze".styled(styles.phase), dt.Arrow, "Recruit".styled(styles.phase), f.region.none.$(dt.Arrow, "Anoint".styled(styles.phase)), dt.Arrow, "Mood".styled(styles.phase), dt.Arrow, "Craft".styled(styles.phase), dt.Arrow, "Command".styled(styles.phase), dt.Arrow, "Advance".styled(styles.phase), dt.Arrow, "Incite".styled(styles.phase), dt.Arrow, "Oppress".styled(styles.phase)) ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    less("Oppress".hl.larger) ~
                    more("Oppress".hl.larger, "scores", "clearings".hh, " where no other faction is present.") ~
                    more(1.hl, "or", 2.hl, "clearings", Dash, 1.vp, Semicolon, 3.hl, "or", 4.hl, Dash, 2.vp, Semicolon, "if", 5.hl, Dash, 3.vp, Semicolon, 6.hl, "or more", Dash, 4.vp) ~
                    clearings.%(f.present).%(f.rules).%(c => f.enemies.forall(_.present(c).not)).use(l => desc("Oppressing".f, l.any.?(l.num.hlb.larger).|("no".spn), "clearing".s(l.num), l.any.?((l.num > 1).?(Colon).|(Comma)), l./(_.elem).commaAnd)) ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    less("The".spn.larger, "Warlord".hl.larger) ~
                    more("The".spn.larger, "Warlord".hl.larger, "is a", "warrior".hh, Semicolon, "if killed in", "battle".hh, Comma, "a new one is annointed next turn") ~
                    more("If alive, each turn recruits as many", "Rats".f, "as his", "Prowess".f, Dot) ~
                    Image(f.style + "-warlord" + f.region.none.??("-empty"), styles.building3x) ~
                    f.region./(r =>
                        if (f.canPlace(r))
                            desc("The", "Warlord".f, "recruits", f.prowess.hlb.larger, "Rat".s(f.prowess).f)
                        else
                            desc("The", "Warlord".f, "won't recruit because of the", f.cantPlaceReason(r))
                    ).||(f.all(Rat).distinct.%(f.canPlace).some./(l =>
                        desc("The", "Warlord".f, "will replace", (l.num > 1).?("any").|("a"), "Rat".f, "in", l./(_.elem).commaOr, "next turn")
                    )).|(
                        desc("The", "Warlord".f, "will reappear anywhere on the map next turn")
                    ) ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    more("Mood".hl.larger, "provides a different bonus to the", "Warlord".f, "each turn.") ~
                    more("Items".hh, "in the", "Hoard".f, "prevent certain", "Moods".f, Dot) ~
                    f.region.any.?(
                        less("Mood".hl.larger) ~
                        Image("info:mood-" + f.mood)(styles.illustration) ~
                        f.mood.name.styled(f).larger ~
                        desc(f.mood.long(f))
                    ) ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    less("Mob".hl.larger) ~
                    more("Mob".hl.larger, "is a", "token".hh, Comma, "it", "razes".f, "other", "tokens".hh, "and", "buildings".hh ~ ", and gets", "items".hh, "from", "ruins".hh, Dot) ~
                    more("Can be", "incited".f, "with a "~ "card".hh, Comma, "then it can spread by itself.") ~
                    tokenLine(_ => f.style + "-mob", f.all(Mob).num, f.pooled(Mob)) ~
                    f.all(Mob).some.%(_ => f.pool(Mob))./(l => clearings.diff(l).%(c => f.connectedFor(c).intersect(l).any).%(f.canPlace)).map { l =>
                        desc("Can spread to", l./(_.elem).commaOr)
                    } ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    less("Strongholds".hl.larger) ~
                    more("Stronghold".hl.larger, "is a", "building".hh, Comma, "it recruits a", Rat.of(f), "each turn, allows", "crafting".hh, Dot) ~
                    more("Can be built with a", "card".hh, "in a", "ruled".hh, "clearing", Dot) ~
                    more("Items".hh, "can be", "crafted".hh, "either for", "victory points".styled(styles.vp), "or to put in the", "Hoard".f, Dot) ~
                    buildingLine(_ => f.style + "-stronghold", f.all(Stronghold).num, f.pooled(Stronghold)) ~
                    f.all(Stronghold).some.map(l =>
                        desc("Recruit", l.num.hlb.larger, "Rat".s(l.num).f, Comma, "craft", l./(_.asset)./(dt.CraftSuit).merge)
                    ) ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    less("The".spn.larger, "Hoard".hl.larger) ~
                    more("The".spn.larger, "Hoard".hl.larger, "stores", "items".hh, "that increase the number of actions.") ~
                    less("Command".f.larger, Dash, f.command.hlb.larger, "action".s(f.command), "to", "Command the Hundreds".styled(styles.phase)) ~
                    more("Command".hl.larger, "grants", f.command.hlb.larger, "action".s(f.command), "each turn to", "build".hh, "or", "move".hh, "or", "battle".hh, Dot) ~
                    more(Bag.name.spn(styles.itemInfo), Comma, Boots.name.spn(styles.itemInfo), Comma, Coins.name.spn(styles.itemInfo), "further increase it.") ~
                    itemLine(n => f.hoard.command(n).imgid, f.hoard.command.num, 4, n => "item-x-placeholder" + $("-2p", "-0p", "-3p", "-4p")(n)) ~
                    less("Prowess".f.larger, Dash, f.prowess.hlb.larger, "action".s(f.prowess), "to", "Advance the Warlord".styled(styles.phase)) ~
                    more("Prowess".hl.larger, "grants", f.prowess.hlb.larger, "action".s(f.prowess), "each turn to", "move".hh, "and then", "battle".hh, "with the", "Warlord".f) ~
                    more($(Sword, Hammer, Teapot, Crossbow)./(_.name.spn(styles.itemInfo)).comma, "further increase it.") ~
                    itemLine(n => f.hoard.prowess(n).imgid, f.hoard.prowess.num, 4, n => "item-x-placeholder" + $("-2p", "-0p", "-3p", "-4p")(n)) ~
                    more("Apart from "~ "crafting", "with", "Strongholds".f, Comma, "items".hh, "can also be obtained") ~
                    more("by", "razing".f, "ruins".hh, "or", "looting".f, "other factions in", "battle".hh, Dot) ~
                    HGap ~
                    HGap ~
                    game.ruins.values./~(_.items).$.sortBy(i => Item.order.indexOf(i)).distinct.diff(f.fromRuins).some./(l =>
                        desc(l./(_.name.spn(styles.itemInfo)).comma, (l.num > 1 || l.diff($(Boots, Coins)).none).?("are").|("is"), "available in the", "ruins".hh, Dot)
                    ) ~
                    factions.but(f).%(_.is[Knaves].not).%(_.forTrade.any)./(e => desc(e.forTrade./(_.item.title.spn(styles.itemInfo)).comma, "can be", "looted".f, "from", e.elem, Dot)).merge ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    less("Rats".hl.larger) ~
                    more("Rats".hl.larger, "are", "warriors".hh, Comma, "they", "battle".hh, "and provide", "rule".hh, Dot) ~
                    desc(f.all(f.warrior).num.hl.larger, "on the map,", f.pooled(f.warrior).hl.larger, "in reserve") ~
                    HGap ~
                    warriorLine(f.style + "-rat", f.all(f.warrior).num, f.pooled(f.warrior)) ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    info() ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    ("Moods".styled(f)).div.div(xstyles.choice)(xstyles.xx)(xstyles.chm)(xstyles.chp)(xstyles.thu)(xlo.fullwidth)(new CustomStyle(rules.width("60ex"))(new StylePrefix("test")){}).pointer.onClick.param(f, "moods") ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap
                ).div(xlo.flexvcenter)), {
                    case (f : Faction, "moods") => onFactionStatus(f, false, Some("moods"))
                    case (f : Faction, more : Boolean) => onFactionStatus(f, more, None)
                    case _ =>
                        overlayPane.invis()
                        overlayPane.clear()
                })

            case f : Horde if chapter.has("moods") =>
                showOverlay(overlayScrollX((
                    HGap ~
                    HGap ~
                    HGap ~
                    f.name.f.larger.larger ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    desc("Moods".hl.larger) ~
                    Mood.all./(mood =>
                        HGap ~
                        HGap ~
                        HGap ~
                        HGap ~
                        desc() ~
                        desc((mood.name.styled(f).larger ~ mood.item.but(Torch)./(i => FigureSpace ~ Image(i.imgid + (f.hoard.command ++ f.hoard.prowess).has(i).??("-exhausted"), styles.ii))).div(xlo.flexhcenter)) ~
                        HGap ~
                        Image("info:mood-" + mood)(styles.illustration) ~
                        desc(mood.long(f)) ~
                        HGap ~
                        HGap ~
                        HGap ~
                        HGap ~
                        HGap ~
                        HGap ~
                        HGap
                    ) ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap
                ).div(xlo.flexvcenter)), {
                    case (f : Faction, "moods") => onFactionStatus(f, false, Some("moods"))
                    case (f : Faction, more : Boolean) => onFactionStatus(f, more, None)
                    case _ =>
                        overlayPane.invis()
                        overlayPane.clear()
                })

            case f : Expedition if chapter.none =>
                showOverlay(overlayScrollX((
                    // Image("info:lord-of-the-hundreds-1")(styles.illustration) ~
                    HGap ~
                    HGap ~
                    HGap ~
                    f.name.f.larger.larger ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    boardImage(f)./(Image(_)(styles.factionboard)) ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    desc("Encamp".styled(styles.phase), dt.Arrow, "Decamp".styled(styles.phase), dt.Arrow, "Recruit".styled(styles.phase), dt.Arrow, "Craft".styled(styles.phase), dt.Arrow) ~
                    desc("Move".styled(styles.phase), dt.Arrow, "Battle".styled(styles.phase) ~ " then " ~ "Delve".styled(styles.phase), dt.Arrow, "Move".styled(styles.phase) ~ " or " ~ "Recover".styled(styles.phase)) ~
                    desc(dt.Arrow, "Live Off".styled(styles.phase), dt.Arrow, "Retinue".styled(styles.phase)) ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    less("Relics".hl.larger) ~
                    more("Relic".hl.larger, "is a", "token".hh, Comma, "one of the three types", Comma, Tablet.name.styled(f), Comma, Jewel.name.styled(f), "or", Idol.name.styled(f), Dot) ~
                    more("There are", "four".hh, "Relics".styled(f), "of each type", "valued", 1.styled(styles.vp), Comma, 2.styled(styles.vp), Comma, 3.styled(styles.vp), "and", 3.styled(styles.vp), Dot) ~
                    more("Recovering".styled(f), "each", "Relic".styled(f), "scores", "victory points".styled(styles.vp), "equal to its value.") ~
                    more("Each three", "Relics".styled(f), "of different", "types".hh, "additionally give", 2.vp, Dot) ~
                    more("Enemies score", 2.vp, "removing a", "Relic".styled(f), Comma, "and place it back into the forest", Dot) ~
                    Relic.types./ { rt =>
                        tokenLine(n => f.recovered(rt).$(n).imgid, f.recovered(rt).num, 4 - f.recovered(rt).num, _ => f.style + "-" + rt.name + "-empty")
                    } ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    less("Waystations".hl.larger) ~
                    more("Waystation".hl.larger, "is a", "building".hh, Comma, "it allows", "recruiting", Badger.sof(f), "and", "recovering".hh, "Relics".styled(f), Dot) ~
                    more("Also provide", "crafting".hh, Comma, "and one extra", "card".hh, "draw each", Dot) ~
                    more("A", Badger.of(f), "can", "encamp".hh, "in a clearing with a free building slot to become a", "Waystation".styled(f), Dot) ~
                    more("A", "Waystation".styled(f), "can", "decamp".hh, "to become a", Badger.of(f), "again", Dot) ~
                    // more("Decamp".hh, "is a reverse process,", "Waystation".styled(f), "becomes a", Badger.of(f), Dot) ~
                    buildingLine(n => f.wst.%(w => f.all(w).any).apply(n).imgid(f), 6 - f.wst./(f.pooled).sum, f.wst./(f.pooled).sum - 3) ~
                    f.wst./~(w => f.all(w)).some.map(l =>
                        desc("Recruit", 2.hlb.larger, Badger.sof(f), "with", l./(_.cost).distinct./(dt.CardSuit).merge, Comma, "craft", l./(_.asset)./(dt.CraftSuit).merge)
                    ) ~
                    f.wst./~(w => f.all(w)).use { l =>
                        val r = 1 + l.num
                        less("Draw", r.hlb.larger, "card".s(r).hh) ~
                        more("Draw", r.hlb.larger, "card".s(r).hh, "at the end of turn.")
                    } ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    clearings.%(f.rules).use(l => desc("Ruling".f, l.none.?("no"), "clearing".s(l.num), l.any.?((l.num > 1).?(Colon).|(Empty)), l./(_.elem).commaAnd)) ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    less("Badgers".hl.larger) ~
                    more("Badgers".hl.larger, "are", "warriors".hh, Comma, "they", "battle".hh, "and provide", "rule".hh, Dot) ~
                    more("When", "moving", "each", Badger.of(f), "can take one", "Relic".styled(f), "with him", Dot) ~
                    more(Badger.of(f), "ignore the first", "hit".styled(styles.hit), "in battle if they have a ", "Relic".styled(f), "with them", Dot) ~
                    more("At the end of turn, if more than", "three".hh, Badger.sof(f), "are in a clearing, one", Badger.of(f), "is removed", Dot) ~
                    desc(f.all(f.warrior).num.hl.larger, "on the map,", f.pooled(f.warrior).hl.larger, "in reserve") ~
                    HGap ~
                    warriorLine(f.style + "-badger", f.all(f.warrior).num, f.pooled(f.warrior)) ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    info() ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    ("Retinue".styled(f)).div.div(xstyles.choice)(xstyles.xx)(xstyles.chm)(xstyles.chp)(xstyles.thu)(xlo.fullwidth)(new CustomStyle(rules.width("60ex"))(new StylePrefix("test")){}).pointer.onClick.param(f, "retinue") ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap
                ).div(xlo.flexvcenter)), {
                    case (f : Faction, "retinue") => onFactionStatus(f, false, Some("retinue"))
                    case (f : Faction, more : Boolean) => onFactionStatus(f, more, None)
                    case _ =>
                        overlayPane.invis()
                        overlayPane.clear()
                })

            case f : Expedition if chapter.has("retinue") =>
                showOverlay(overlayScrollX((
                    HGap ~
                    HGap ~
                    HGap ~
                    f.name.f.larger.larger ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    desc("Retinue".hl.larger) ~
                    HGap ~
                    desc("Up to", 10.hh, "cards total, each card provides an", "action".hh, Dot) ~
                    desc("In the", Evening, "can either", "add".hh, "any number of", "cards".hh, "here", Comma) ~
                    desc("or", "shift".hh, "one card", "from one action to another", Dot) ~
                    Retinue.all.%(d => f.retinue(d).any || f.complete(d).any)./(d =>
                        HGap ~
                        HGap ~
                        HGap ~
                        HGap ~
                        desc(d) ~
                        HGap ~
                        d.@@ {
                            case RetinueMove =>
                                desc("Move".hh, "from a matching", "clearing".hh, Dot)
                            case BattleThenDelve =>
                                desc("Battle".hh, "in a matching", "clearing".hh, Dot) ~
                                desc("If", Badger.sof(f), "rule".hh, "the clearing after battle", Comma) ~
                                desc("or if there were no enemies", Comma) ~
                                desc("then they can", "delve".hh, "to take a", "Relic".styled(f), "from an adjacent forest", Dot) ~
                                desc("If the", "value".styled(styles.vp), "of the", "Relic".styled(f), "is more") ~
                                desc("than the number of", "ruled".hh, "clearings around the forest", Comma) ~
                                desc("the card is", "discarded".hh, "thereafter", Dot)
                            case MoveOrRecover => desc(
                                desc("Either", "Move".hh, "from a matching", "clearing".hh, Comma, "or") ~
                                desc("start", "recovering".hh, "Relics".styled(f), "from a matching", "clearing".hh, Dot) ~
                                desc("To", "recover".hh, "a", "Relic".styled(f), Comma, "a", "Waystation".styled(f), "of the matching", "type".hh, "is needed in the same clearing", Dot) ~
                                desc("Can", "recover".hh, "multiple", "Relics".styled(f), "with one", "card".hh, "if the number of", "ruled".hh, "clearings of the matching", "suit".hh, "at least equals the value of all", "Relics".styled(f), "but the last", Dot) ~
                                desc("If the value of the last", "Relic".styled(f), "exceeded that number", Comma, "the card is", "discarded".hh, "thereafter", Dot)
                            )
                        } ~
                        HGap ~
                        (f.complete(d).get ++ f.retinue(d).get)./{ d => OnClick(d, Div(d.img, xstyles.info, xstyles.xx, xstyles.chm, xstyles.chp, styles.inline, styles.margined)) }.merge ~
                        HGap ~
                        HGap ~
                        HGap ~
                        HGap ~
                        HGap ~
                        HGap ~
                        HGap
                    ) ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap

                ).div(xlo.flexvcenter)), {
                    case (f : Faction, "moods") => onFactionStatus(f, false, Some("moods"))
                    case (f : Faction, more : Boolean) => onFactionStatus(f, more, None)
                    case _ =>
                        overlayPane.invis()
                        overlayPane.clear()
                })

            case f : Caster if chapter.none =>
                showOverlay(overlayScrollX((
                    HGap ~
                    HGap ~
                    HGap ~
                    f.name.f.larger.larger ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    Image("xc-board")(styles.factionboard) ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    less("Frogs".hl.larger) ~
                    more("Frogs".hl.larger, "are", "warriors".hh, Comma, "they", "battle".hh, "and provide", "rule".hh, Dot) ~
                    desc(f.all(f.warrior).num.hl.larger, "on the map,", f.pooled(f.warrior).hl.larger, "in reserve") ~
                    HGap ~
                    warriorLine(f.style + "-frog", f.all(f.warrior).num, f.pooled(f.warrior)) ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    info() ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    ("Spells".styled(f)).div.div(xstyles.choice)(xstyles.xx)(xstyles.chm)(xstyles.chp)(xstyles.thu)(xlo.fullwidth)(new CustomStyle(rules.width("60ex"))(new StylePrefix("test")){}).pointer.onClick.param(f, "spells") ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap
                ).div(xlo.flexvcenter)), {
                    case (f : Faction, "spells") => onFactionStatus(f, false, Some("spells"))
                    case (f : Faction, more : Boolean) => onFactionStatus(f, more, None)
                    case _ =>
                        overlayPane.invis()
                        overlayPane.clear()
                })

            case f : Caster if chapter.has("spells") =>
                showOverlay(overlayScrollX((
                    HGap ~
                    HGap ~
                    HGap ~
                    f.name.f.larger.larger ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    desc("Spells".hl.larger) ~
                    HGap ~
                    f.spellbooks./(s => OnClick(s, Div(s.img, xstyles.info, xstyles.xx, xstyles.chm, xstyles.chp, styles.inline, styles.margined))) ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap

                ).div(xlo.flexvcenter)), {
                    case x => onClick(x)
                })

            case f : Utopia  =>
                showOverlay(overlayScrollX((
                    HGap ~
                    HGap ~
                    HGap ~
                    f.name.f.larger.larger ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    desc(("Bribery".hl ~ " is partially implemented" ~ " as a moral compromise on the part of the developer.").styled(xstyles.warning)) ~
                    Image(f @@ {
                        case CU => "cu-board-v1"
                        case CUv2 => "cu-board-v3"
                    } : String)(styles.factionboard) ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    less("Foxies".hl.larger) ~
                    more("Foxies".hl.larger, "are", "warriors".hh, Comma, "they", "battle".hh, "and provide", "rule".hh, Dot) ~
                    desc(f.all(f.warrior).num.hl.larger, "on the map,", f.pooled(f.warrior).hl.larger, "in reserve") ~
                    HGap ~
                    warriorLine(f.style + "-foxy", f.all(f.warrior).num, f.pooled(f.warrior)) ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    info() ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap
                ).div(xlo.flexvcenter)), {
                    case (f : Faction, more : Boolean) => onFactionStatus(f, more, None)
                    case _ =>
                        overlayPane.invis()
                        overlayPane.clear()
                })

            case f : Farmer =>
                showOverlay(overlayScrollX((
                    HGap ~
                    HGap ~
                    HGap ~
                    f.name.f.larger.larger ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    Image("fh-board-v2")(styles.factionboard) ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    less("Hamsters".hl.larger) ~
                    more("Hamsters".hl.larger, "are", "warriors".hh, Comma, "they", "battle".hh, "and provide", "rule".hh, Dot) ~
                    desc(f.all(f.warrior).num.hl.larger, "on the map,", f.pooled(f.warrior).hl.larger, "in reserve") ~
                    HGap ~
                    warriorLine(f.style + "-hamster", f.all(f.warrior).num, f.pooled(f.warrior)) ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    info() ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap
                ).div(xlo.flexvcenter)), {
                    case (f : Faction, more : Boolean) => onFactionStatus(f, more, None)
                    case _ =>
                        overlayPane.invis()
                        overlayPane.clear()
                })

            case f : Marquistadors =>
                showOverlay(overlayScrollX((
                    HGap ~
                    HGap ~
                    f.name.f.larger.larger ~
                    HGap ~
                    HGap ~
                    Image("dm-board")(styles.factionboard) ~
                    HGap ~
                    HGap ~
                    less("Treaties".hl.larger) ~
                    more("Treaties".hl.larger, "craft cards and place outposts, and in battle in clearings without outposts each matching one adds to the max rolled hits and is discarded to take a hit", Dot) ~
                    desc(f.treaties.num.hl.larger, "treaties") ~
                    f.treaties.any.?(f.treaties./(d => OnClick(d, Div(d.img, xstyles.info, xstyles.xx, xstyles.chm, xstyles.chp, styles.inline, styles.margined))).merge.div) ~
                    HGap ~
                    HGap ~
                    less("The Ship".hl.larger) ~
                    more("The Ship".hl.larger, "lands on an edge river clearing; only the", f, "can place pieces in its clearing", Dot) ~
                    desc("Deploy".hh, f.deploy.hl, "warriors,", "draw".hh, (1 + f.draws).hl, "cards") ~
                    HGap ~
                    buildingLine(_ => f.style + "-outpost", f.all(DMOutpost).num, f.pooled(DMOutpost)) ~
                    HGap ~
                    HGap ~
                    less("The Keep".hl.larger) ~
                    more("The Keep".hl.larger, Colon, "a wood moved into the ship's clearing scores the wood in the Keep and goes there; with all 8 the", f, "win", Dot) ~
                    desc(f.keep.num.hl.larger, "wood in the Keep") ~
                    HGap ~
                    warriorLine(f.style + "-marquistador", f.all(f.warrior).num, f.pooled(f.warrior)) ~
                    HGap ~
                    HGap ~
                    info() ~
                    HGap ~
                    HGap
                ).div(xlo.flexvcenter)), {
                    case (f : Faction, more : Boolean) => onFactionStatus(f, more, None)
                    case d : DeckCard => onClick(d)
                    case _ =>
                        overlayPane.invis()
                        overlayPane.clear()
                })

            case f : WingedMenace =>
                showOverlay(overlayScrollX((
                    HGap ~
                    HGap ~
                    f.name.f.larger.larger ~
                    HGap ~
                    HGap ~
                    Image("wm-board")(styles.factionboard) ~
                    HGap ~
                    HGap ~
                    less("Bats".hl.larger) ~
                    more("Bats".hl.larger, "are", "warriors".hh, Comma, "they", "battle".hh, "and provide", "rule".hh, Dot, "They spawn in", TheNexus.elem, Comma, "a clearing of no suit next to the four", "caves".hh, Comma, "where only they go", Dot) ~
                    desc(f.all(f.warrior).num.hl.larger, "on the map,", f.nexus.num.hl.larger, "in", TheNexus.elem ~ ",", f.pooled(f.warrior).hl.larger, "in reserve") ~
                    HGap ~
                    warriorLine(f.style + "-bat", f.all(f.warrior).num, f.pooled(f.warrior)) ~
                    HGap ~
                    HGap ~
                    less(FightOrFright.of(f).larger) ~
                    more(FightOrFright.of(f).larger, "At the start of each battle", f, "picks", "Fight".hh, "or", "Fright".hh, Comma, "revealed after the roll", Dot, "With", "Fright".hh ~ Comma, "their hits make enemy warriors run to an adjacent clearing instead, and they score", 1.vp, "for each if none is left", Dot) ~
                    HGap ~
                    HGap ~
                    less("Infestations".hl.larger) ~
                    more("Infestations".hl.larger, "are", "buildings".hh, "that", "craft".hh, Comma, "placed from either row of the track", Dot, "Each one off the top row adds a warrior to", "Spawn".hh, Comma, "off the bottom row a card to the draw", Dot, Squatters.of(f), "places one free where", f, "remove an enemy building", Dot) ~
                    desc("Top row".hh, f.top.hl ~ "/4,", "bottom row".hh, f.bottom.hl ~ "/4") ~
                    HGap ~
                    HGap ~
                    less("Guano".hl.larger) ~
                    more("Guano".hl.larger, "is left where", f, "would have more than four warriors in a clearing, the second and later ones costing points", Dot, "It is its own defenseless player, and anyone removing it scores", 1.vp, Dot) ~
                    game.states.contains(GuanoMess).?(desc(GuanoMess.pooled(Guano).hl, "on the track,", GuanoMess.all(Guano).num.hl, "on the map")) ~
                    HGap ~
                    HGap ~
                    less(DarkPassage.of(f).larger) ~
                    more(DarkPassage.of(f).larger, "On their turn, other players may give", f, "a card to place any number of their warriors from one", "cave".hh, "in another", Dot) ~
                    desc("Caves".hh, game.caves./(_.elem).comma) ~
                    HGap ~
                    HGap ~
                    info() ~
                    HGap ~
                    HGap
                ).div(xlo.flexvcenter)), {
                    case (f : Faction, more : Boolean) => onFactionStatus(f, more, None)
                    case _ =>
                        overlayPane.invis()
                        overlayPane.clear()
                })

            case f : ArachnidAssociation =>
                showOverlay(overlayScrollX((
                    HGap ~
                    HGap ~
                    f.name.f.larger.larger ~
                    HGap ~
                    HGap ~
                    Image("aa-board")(styles.factionboard) ~
                    HGap ~
                    HGap ~
                    less("Webs and Captives".hl.larger) ~
                    more("Webs and Captives".hl.larger, "are woven in clearings with an adult spider and on the paths next to them; attacking, the warriors the spiders' hits remove are captured on free webs (", Hunters.of(f), "), and so is a warrior moving along a path with an empty web; captives on webs next to an adult spider are consumed in Birdsong", Dot) ~
                    desc((f.all(SpiderWeb).num + f.all(SpiderWebFull).num).hl, "webs in clearings,", f.paths.num.hl, "on paths;", f.held.num.hl, "captives", f.held.any.?("(" ~ f.held./(h => h._3.piece.of(h._3.faction)).comma ~ ")")) ~
                    HGap ~
                    HGap ~
                    less("Mutations".hl.larger) ~
                    more("Mutations".hl.larger, "are gained by consuming captives:", AAMutation.all./(m => m.of(f) ~ " (" ~ m.text ~ ")").comma, Dot) ~
                    desc((if (f.mutations.none) "none".hh else f.mutations./(_.of(f)).comma.merge : Elem)) ~
                    HGap ~
                    HGap ~
                    info() ~
                    HGap ~
                    HGap
                ).div(xlo.flexvcenter)), {
                    case (f : Faction, more : Boolean) => onFactionStatus(f, more, None)
                    case _ =>
                        overlayPane.invis()
                        overlayPane.clear()
                })

            case f : UnitedDoveCorps =>
                showOverlay(overlayScrollX((
                    HGap ~
                    HGap ~
                    f.name.f.larger.larger ~
                    HGap ~
                    HGap ~
                    Image("udc-board")(styles.factionboard) ~
                    HGap ~
                    HGap ~
                    less("Ceasefire and Peace".hl.larger) ~
                    more("Ceasefire and Peace".hl.larger, "tokens: on their turn, the others can't battle or remove the Corps' pieces where a ceasefire is (", CivilianSafety.of(f), "); the Corps can't battle where its peace is, and loses a refugee card at random when a peace token is removed (", UpholdThePeace.of(f), ")", Dot) ~
                    desc(f.ceasefires.num.hl, "ceasefire", Comma, f.peace.num.hl, "peace on the map", Comma, f.tokensLeft.hl, "left") ~
                    HGap ~
                    HGap ~
                    less("Refugees".hl.larger) ~
                    more("Refugees".hl.larger, "are cards the Corps keeps aside: added in Evening from the clearings with peace and clinics, and for each enemy building or token removed in a battle (", HostageRescue.of(f), "); in Birdsong those matching a peace clearing score", 1.vp, Comma, 3.vp, Comma, 5.vp, "or", 7.vp, Dot) ~
                    desc(f.refugees.num.hl, "cards") ~
                    HGap ~
                    HGap ~
                    info() ~
                    HGap ~
                    HGap
                ).div(xlo.flexvcenter)), {
                    case (f : Faction, more : Boolean) => onFactionStatus(f, more, None)
                    case _ =>
                        overlayPane.invis()
                        overlayPane.clear()
                })

            case f : NoxiousBattery =>
                showOverlay(overlayScrollX((
                    HGap ~
                    HGap ~
                    f.name.f.larger.larger ~
                    HGap ~
                    HGap ~
                    Image("nx-board")(styles.factionboard) ~
                    HGap ~
                    HGap ~
                    less("The Cannon".hl.larger) ~
                    more("The Cannon".hl.larger, "fires in Birdsong at a clearing next to it: a cannonball from", "the Bore".hh, "scores as many points as are loaded, then removes a piece of an enemy for each cannonball there; a move with it ignores rule", Dot, "Damaged, it can't fire or be hit; an enemy removing it undamaged scores", 1.vp, "and the loaded cannonballs roll away", Dot) ~
                    desc("The Cannon is in", f.cannon./(_.elem).|("none".txt), f.damaged.?("(damaged)"), Comma, f.bore.num.hl, "of", 3.hl, "cannonballs loaded") ~
                    HGap ~
                    HGap ~
                    less("Scent Marks".hl.larger) ~
                    more("Scent Marks".hl.larger, "are sprayed in Evening where", 2.hl, "skunks are; at the end of each enemy's turn its warriors and pawns leave every clearing with one (", FoulStench.of(f), ")", Dot, "Each mark off the track draws or loads more", Dot) ~
                    desc(f.marks.num.hl, "on the map", Comma, "draw", f.draws.hl, Comma, "load", f.loads.hl) ~
                    HGap ~
                    HGap ~
                    info() ~
                    HGap ~
                    HGap
                ).div(xlo.flexvcenter)), {
                    case (f : Faction, more : Boolean) => onFactionStatus(f, more, None)
                    case _ =>
                        overlayPane.invis()
                        overlayPane.clear()
                })

            case f : OldManTinker =>
                showOverlay(overlayScrollX((
                    HGap ~
                    HGap ~
                    f.name.f.larger.larger ~
                    HGap ~
                    HGap ~
                    Image("omt-board")(styles.factionboard) ~
                    HGap ~
                    HGap ~
                    less("Robots".hl.larger) ~
                    more("Robots".hl.larger, "are never removed: each gear on a robot's", "R.S.I.".hh, "is a warrior in its clearing, ruling, battling and moving with it; a hit knocks a gear off into the clearing, and a robot with none is", "broken".hh, Dot, "The", BreakageDie.elem, "deal a hit to each robot rolled", Dot) ~
                    TinkerRobots.robots./(b => desc(b.of(f), f.robotAt(b)./(c => "in ".txt ~ c.elem), "with", f.rsi(b).hl, "gears", (f.rsi(b) == 0).?("(broken)"))).merge ~
                    HGap ~
                    HGap ~
                    less("Production".hl.larger) ~
                    more("Production".hl.larger, "places as many tokens as the level at each factory, gears or drones as the marker shows, scoring", 1.vp, "for each factory; drones are warriors, gears are tokens", Dot, Meltdown.of(f), "lowers the level when factories are removed", Dot) ~
                    desc("Level", f.level.hl, Comma, f.drones.?("drones").|("gears").hh, Comma, f.tokensLeft.hl, "of", 20.hl, "tokens in the supply") ~
                    HGap ~
                    HGap ~
                    less("The Old Man".hl.larger) ~
                    more("The Old Man".hl.larger, "ignores rule, moves between clearings and forests carrying up to three gears, and is a token in battle (the remover scores", 1.vp ~ ", and he goes to a forest nearby); the Tinker crafts with the gears in his clearing", Dot) ~
                    desc("The Old Man is in", f.oldMan./(_.elem).|("none".txt)) ~
                    HGap ~
                    HGap ~
                    info() ~
                    HGap ~
                    HGap
                ).div(xlo.flexvcenter)), {
                    case (f : Faction, more : Boolean) => onFactionStatus(f, more, None)
                    case _ =>
                        overlayPane.invis()
                        overlayPane.clear()
                })

            case f : TwelveColonies =>
                showOverlay(overlayScrollX((
                    HGap ~
                    HGap ~
                    f.name.f.larger.larger ~
                    HGap ~
                    HGap ~
                    Image("tw-board")(styles.factionboard) ~
                    HGap ~
                    HGap ~
                    less("The Law".hl.larger) ~
                    more("The Law".hl.larger, "is put to every player's vote each Birdsong: the Colonies keep one of the", 3.hl, "Laws they drew in Evening, players nominate and second targets for an Election, then vote with their", "ballots".hh, "in two rounds; the Colonies break ties", Dot) ~
                    desc("In effect:", f.law./(_.elem).|("none".txt), f.target./(t => "electing ".txt ~ t.elem)) ~
                    f.law./(l => desc(l.text)) ~
                    f.law./(l => Image("tw-law-" + l.image)(styles.card)) ~
                    f.kept./(l => desc("A Law is kept, face down, for the next Birdsong")) ~
                    HGap ~
                    HGap ~
                    less("Ballots".hl.larger) ~
                    more("Ballots".hl.larger, "come from the", "Public Trust".hh, "(12 in all); in Evening each player gets", 1.hl, "back, the Colonies first and then from the lowest score, and during the vote they are bought by removing warriors", Dot) ~
                    desc(factions./(e => e.elem ~ " " ~ f.ballotsOf(e).hl).comma, Comma, "Public Trust".hh, f.trust.hl) ~
                    HGap ~
                    HGap ~
                    less("Snakes and Turtles".hl.larger) ~
                    more("Snakes".hl.larger, "are warriors.", "Turtles".hh, "deal no hits and move only with their own steps, onto a path and off it; a path with a turtle costs any other player a matching card", Comma, HardShelled.of(f), "ignores a hit where a turtle is", Dot) ~
                    desc(f.all(f.warrior).num.hl.larger, "snakes on the map,", f.pooled(f.warrior).hl.larger, "in reserve;", f.all(Turtle).num.hl, "turtles in clearings,", f.onPaths.num.hl, "on paths") ~
                    HGap ~
                    warriorLine(f.style + "-snake", f.all(f.warrior).num, f.pooled(f.warrior)) ~
                    HGap ~
                    HGap ~
                    less("Capitols and Commons".hl.larger) ~
                    more("Capitols".hl.larger, "and", "Commons".hh, "are placed by", "Colonize".hh, "with cards matching the clearing and the Law; they recruit with a ballot, and", "Claim".hh, "scores", 1.vp, "for each Capitol", Dot) ~
                    desc(f.all(Capitol).num.hl, "Capitols,", f.all(Common).num.hl, "Commons") ~
                    HGap ~
                    HGap ~
                    info() ~
                    HGap ~
                    HGap
                ).div(xlo.flexvcenter)), {
                    case (f : Faction, more : Boolean) => onFactionStatus(f, more, None)
                    case _ =>
                        overlayPane.invis()
                        overlayPane.clear()
                })

            case f : OrderOfTheForest =>
                showOverlay(overlayScrollX((
                    HGap ~
                    HGap ~
                    f.name.f.larger.larger ~
                    HGap ~
                    HGap ~
                    Image("of-board")(styles.factionboard) ~
                    HGap ~
                    HGap ~
                    less("Devotees".hl.larger) ~
                    more("Devotees".hl.larger, "are", "warriors".hh, Comma, "they", "battle".hh, "and provide", "rule".hh, Dot) ~
                    desc(f.all(f.warrior).num.hl.larger, "on the map,", f.pooled(f.warrior).hl.larger, "in reserve") ~
                    HGap ~
                    warriorLine(f.style + "-devotee", f.all(f.warrior).num, f.pooled(f.warrior)) ~
                    HGap ~
                    HGap ~
                    less(HighPriests.of(f).larger) ~
                    more(HighPriests.of(f).larger, "move ignoring rule and never rule; in battle they are warriors, removed last. Removed, they go to", TheAltar.elem, "and give an ability (", Martyrs.of(f), "): fox an extra hit defending, mouse", "Minister".hh, "twice, rabbit a card at the start of Evening, bird", 1.vp, "more for", TheRanks.elem, Dot) ~
                    desc("On", TheAltar.elem ~ ":", f.altar.none.?("none".txt).|(f.altar.$./(_.piece.of(f)).comma)) ~
                    HGap ~
                    HGap ~
                    less("The Order Card".hl.larger) ~
                    more("The Order Card".hl.larger, "is", "the Foreseen".hh, "revealed in Birdsong; Daylight actions must be taken in clearings matching it, and it goes into the hand in Evening instead of a draw", Dot) ~
                    desc("Order Card".styled(f) ~ ":", f.card./(_.elem).|("none".txt)) ~
                    HGap ~
                    HGap ~
                    less(TheRanks.elem.larger) ~
                    more(TheRanks.elem.larger, "hold up to", 10.hl, "enemy warriors that", "Witness".hh, "turned to the Order's side, scoring", 1.vp, Comma, 2.vp, "or", 3.vp, "in Evening for 2, 5 or 9 of them", Dot, Reclamation.of(f), "lets an enemy that removes Order warriors on its turn send back as many of one player's", Dot) ~
                    desc(f.ranks.num.hl, "warriors in", TheRanks.elem) ~
                    HGap ~
                    HGap ~
                    less(PowerOfFaith.of(f).larger) ~
                    more(PowerOfFaith.of(f).larger, "Soup".hh, "and", "coins".hh, "tokens are not defenseless: each can deal up to one rolled hit", Dot) ~
                    HGap ~
                    HGap ~
                    info() ~
                    HGap ~
                    HGap
                ).div(xlo.flexvcenter)), {
                    case (f : Faction, more : Boolean) => onFactionStatus(f, more, None)
                    case _ =>
                        overlayPane.invis()
                        overlayPane.clear()
                })

            case f : BonePatrol =>
                showOverlay(overlayScrollX((
                    HGap ~
                    HGap ~
                    f.name.f.larger.larger ~
                    HGap ~
                    HGap ~
                    Image("bp-board")(styles.factionboard) ~
                    HGap ~
                    HGap ~
                    less("Pugs".hl.larger) ~
                    more("Pugs".hl.larger, "are", "warriors".hh, Comma, "they", "battle".hh, "and provide", "rule".hh, Dot, "They only move to or from the clearing of", Alpha.of(f), "(" ~ Obedient.of(f) ~ ")", Dot) ~
                    desc(f.all(f.warrior).num.hl.larger, "on the map,", f.pooled(f.warrior).hl.larger, "in reserve") ~
                    HGap ~
                    warriorLine(f.style + "-pug", f.all(f.warrior).num, f.pooled(f.warrior)) ~
                    HGap ~
                    HGap ~
                    less(Alpha.of(f).larger) ~
                    more(Alpha.of(f).larger, "deals an extra", "hit".styled(styles.hit), "attacking, is never removed and moves only on", f, "turn", Dot, f, "always rule its clearing, and the enemies need one more", "hit".styled(styles.hit), "than", f, "have other warriors there to remove their buildings and tokens", Dot) ~
                    f.alpha./(c => desc("In", c)) ~
                    HGap ~
                    HGap ~
                    less("Bones".hl.larger) ~
                    more("Bones".hl.larger, "are buried around the map, where other players can't touch them, fetched in", "Evening".hh, Comma, "and recalled from clearings with a", Stash.of(f), "and a warrior for", 2.vp, "each", Dot) ~
                    desc("Bone Collection".styled(f), FoxRabbitMouse./(s => s.elem ~ " " ~ f.collected(s).hl ~ "/3").join(", ")) ~
                    desc("Rollover".styled(f), f.rollover.num.hl, "bones") ~
                    HGap ~
                    HGap ~
                    less("Stashes".hl.larger) ~
                    more("Stashes".hl.larger, "recruit and recall bones, and each one off the track uncovers a scout or draws", Dot) ~
                    desc("Scout".hh, f.scouts.hl, Comma, "draw".hh, f.draws.hl) ~
                    HGap ~
                    HGap ~
                    info() ~
                    HGap ~
                    HGap
                ).div(xlo.flexvcenter)), {
                    case (f : Faction, more : Boolean) => onFactionStatus(f, more, None)
                    case _ =>
                        overlayPane.invis()
                        overlayPane.clear()
                })

            case f : WarriorsWake =>
                showOverlay(overlayScrollX((
                    HGap ~
                    HGap ~
                    f.name.f.larger.larger ~
                    HGap ~
                    HGap ~
                    Image("ww-board")(styles.factionboard) ~
                    HGap ~
                    HGap ~
                    less("Vultures".hl.larger) ~
                    more("Vultures".hl.larger, "are", "warriors".hh, Comma, "they", "battle".hh, "and provide", "rule".hh, Dot, "One is placed where enemy warriors are removed from a clearing without", f, "pieces", "(" ~ StenchOfDeath.of(f) ~ ")", Dot) ~
                    desc(f.all(f.warrior).num.hl.larger, "on the map,", f.pooled(f.warrior).hl.larger, "in reserve") ~
                    HGap ~
                    warriorLine(f.style + "-wakevulture", f.all(f.warrior).num, f.pooled(f.warrior)) ~
                    HGap ~
                    HGap ~
                    less("Despair".hl.larger) ~
                    more("Despair".hl.larger, "tokens keep buildings out of their clearings", "(" ~ LoomingShadow.of(f) ~ ")", Comma, "craft in", "Consume".hh, Comma, "and each one off the track adds to", "Scavenge".hh, Dot) ~
                    desc(f.all(Despair).num.hl.larger, "on the map,", f.pooled(Despair).hl.larger, "on the track") ~
                    desc("Scavenge".hh, "looks at", f.looks.hl, "and takes", f.takes.hl, f.shuffles.?("and may shuffle cards back")) ~
                    HGap ~
                    HGap ~
                    less("The Mess".hl.larger) ~
                    more("The Mess".hl.larger, "holds the warriors removed in", "Frenzy".hh, "(any faction's) until", "Feast".hh, "returns 2 or more enemy ones for points or", "Consume".hh, "returns any one for an action", Dot) ~
                    desc(f.mess.num.hl.larger, "warriors,", f.enemyMess.num.hl.larger, "enemy") ~
                    f.mess.$.any.?(f.mess.$./(u => Image(u.piece.imgid(u.faction), styles.fund)).merge.div) ~
                    HGap ~
                    HGap ~
                    info() ~
                    HGap ~
                    HGap
                ).div(xlo.flexvcenter)), {
                    case (f : Faction, more : Boolean) => onFactionStatus(f, more, None)
                    case _ =>
                        overlayPane.invis()
                        overlayPane.clear()
                })

            case f : Whisperers =>
                showOverlay(overlayScrollX((
                    HGap ~
                    HGap ~
                    f.name.f.larger.larger ~
                    HGap ~
                    HGap ~
                    Image("wg-board")(styles.factionboard) ~
                    HGap ~
                    HGap ~
                    less("Insight".hl.larger) ~
                    more("Insight".hl.larger, "markers are placed face down in", "Evening".hh, Comma, "and revealed on other players' turns when what they foretell happens there, for", 1.vp, Comma,
                        "Build".hh, "(an enemy building),", "Craft".hh, "(an enemy crafting),", "Martyr".hh, "(an enemy removing a", GuildWhisperer.of(f) ~ ")", "and", "Carnage".hh, "(an enemy removing a third player's pieces)", Dot) ~
                    desc(f.insight.size.hl.larger, "face down on the map,", f.salvage.num.hl.larger, "Salvage") ~
                    HGap ~
                    HGap ~
                    less("Favored Suit".hl.larger) ~
                    more("Favored Suit".hl.larger, "gives a warrior each time an enemy spends or discards a card of that suit from hand", Dot) ~
                    desc(f.favored./(_.suit.elem).merge, f.favoredBox.num.hl, "in the", "Favored".styled(f), "box") ~
                    HGap ~
                    HGap ~
                    less("Midnight".hl.larger) ~
                    more("Midnight".hl.larger, "actions are taken between other players' turns:", MidnightAssassinate.elem, Comma, MidnightInstigate.elem, Comma, MidnightInfiltrate.elem, Comma, MidnightInterrogate.elem, "and", MidnightManipulate.elem, Dot) ~
                    HGap ~
                    warriorLine(f.style + "-guildwhisperer", f.all(f.warrior).num + f.inForests, f.pooled(f.warrior)) ~
                    HGap ~
                    HGap ~
                    info() ~
                    HGap ~
                    HGap
                ).div(xlo.flexvcenter)), {
                    case (f : Faction, more : Boolean) => onFactionStatus(f, more, None)
                    case _ =>
                        overlayPane.invis()
                        overlayPane.clear()
                })

            case f : Doomsayers =>
                showOverlay(overlayScrollX((
                    HGap ~
                    HGap ~
                    f.name.f.larger.larger ~
                    HGap ~
                    HGap ~
                    Image("du-board")(styles.factionboard) ~
                    HGap ~
                    HGap ~
                    less("Demand dice".hl.larger) ~
                    more("Demand dice".hl.larger, "are rolled in", "Birdsong".hh, Comma, "and spent in", "Daylight".hh, "to", DemandCrusade.elem, Comma, DemandConsecrate.elem, "and", DemandCraft.elem, Dot,
                        "A", DemandStrike.elem, "goes on the union card, which goes on strike when it holds more dice than its locks", Dot) ~
                    desc("Rolled:", f.rolled.none.?("none".txt).|(f.rolled./(_.img).merge)) ~
                    desc("Union card:", f.onStrike.?("Cats on Strike!".styled(styles.hit)).|("The End is Nigh!".styled(f)), f.card.num.hl, "of", f.locks.hl, "locks", f.card.any.?(f.card./(_.img).merge)) ~
                    HGap ~
                    HGap ~
                    less("Churches".hl.larger) ~
                    more("Churches".hl.larger, "uncover locks and cards on the track", Comma, "each card drawing 1 more in", "Evening".hh, Dot) ~
                    desc(f.all(Church).num.hl.larger, "on the map,", f.locks.hl, "locks,", f.bonus.hl, "extra cards") ~
                    HGap ~
                    HGap ~
                    less("Flames".hl.larger) ~
                    more("Flames".hl.larger, "are lit in forests surrounded by churches and summoning circles", "(" ~ ApocalypseMeow.of(f) ~ ")", Comma, "and with all", Doomsayers.flames.hl, "lit the next one brings", TheEnd.of(f), Dot) ~
                    desc(f.flames.num.hl.larger, "of", Doomsayers.flames.hl, "lit") ~
                    HGap ~
                    warriorLine(f.style + "-unioncat", f.all(f.warrior).num, f.pooled(f.warrior)) ~
                    HGap ~
                    HGap ~
                    info() ~
                    HGap ~
                    HGap
                ).div(xlo.flexvcenter)), {
                    case (f : Faction, more : Boolean) => onFactionStatus(f, more, None)
                    case _ =>
                        overlayPane.invis()
                        overlayPane.clear()
                })

            case f : OldExpedition =>
                showOverlay(overlayScrollX((
                    HGap ~
                    HGap ~
                    HGap ~
                    f.name.f.larger.larger ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    Image("ok-board")(styles.factionboard) ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    less("Badgers".hl.larger) ~
                    more("Badgers".hl.larger, "are", "warriors".hh, Comma, "they", "battle".hh, "and provide", "rule".hh, Dot) ~
                    desc(f.all(f.warrior).num.hl.larger, "on the map,", f.pooled(f.warrior).hl.larger, "in reserve") ~
                    HGap ~
                    warriorLine(f.style + "-badger", f.all(f.warrior).num, f.pooled(f.warrior)) ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    info() ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap
                ).div(xlo.flexvcenter)), {
                    case (f : Faction, more : Boolean) => onFactionStatus(f, more, None)
                    case _ =>
                        overlayPane.invis()
                        overlayPane.clear()
                })

            case f : InvasiveEEE if chapter.has("deck") =>
                showOverlay(overlayScrollX((Frog.elem ~ " Cards").hl.div ~
                    Deck.frogEEE./{ d => OnClick(d, Div(d.img, xstyles.info, xstyles.xx, xstyles.chm, xstyles.chp, styles.inline, styles.margined)) }.merge), onClick)

            case f : InvasiveEEE =>
                showOverlay(overlayScrollX((
                    HGap ~
                    HGap ~
                    HGap ~
                    f.elem.larger.larger ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    Image("hld-board")(styles.factionboard) ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    less("Frogs".hl.larger) ~
                    more("Frogs".hl.larger, "are", "warriors".hh, Comma, "they", "battle".hh, "and provide", "rule".hh, Dot) ~
                    desc(f.all(f.warrior).num.hl.larger, "on the map,", f.pooled(f.warrior).hl.larger, "in reserve") ~
                    HGap ~
                    warriorLine(f.style + "-frog", f.all(f.warrior).num, f.pooled(f.warrior)) ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    less("Enclaves".hl.larger) ~
                    more(PeacefulEEE.of(f), "add the", Frog, "suit to their clearing,", MilitantEEE.of(f), "cover it with the", Frog, "suit", Dot) ~
                    desc(f.peaceful.num.hl.larger, "Peaceful,", f.militant.num.hl.larger, "Militant,", f.available.hl.larger, "available") ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    info() ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    ("Frog Cards".styled(f)).div.div(xstyles.choice)(xstyles.xx)(xstyles.chm)(xstyles.chp)(xstyles.thu)(xlo.fullwidth)(new CustomStyle(rules.width("60ex"))(new StylePrefix("test")){}).pointer.onClick.param(f, "deck") ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap
                ).div(xlo.flexvcenter)), {
                    case (f : Faction, "deck") => onFactionStatus(f, false, Some("deck"))
                    case (f : Faction, more : Boolean) => onFactionStatus(f, more, None)
                    case _ =>
                        overlayPane.invis()
                        overlayPane.clear()
                })

            case f : InvasiveDDD if chapter.has("deck") =>
                showOverlay(overlayScrollX((Frog.elem ~ " Cards").hl.div ~
                    Deck.frogDDD./{ d => OnClick(d, Div(d.img, xstyles.info, xstyles.xx, xstyles.chm, xstyles.chp, styles.inline, styles.margined)) }.merge), onClick)

            case f : InvasiveDDD =>
                showOverlay(overlayScrollX((
                    HGap ~
                    HGap ~
                    HGap ~
                    f.elem.larger.larger ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    Image("ld-board-d")(styles.factionboard) ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    less("Frogs".hl.larger) ~
                    more("Frogs".hl.larger, "are", "warriors".hh, Comma, "they", "battle".hh, "and provide", "rule".hh, Dot) ~
                    desc(f.all(f.warrior).num.hl.larger, "on the map,", f.pooled(f.warrior).hl.larger, "in reserve") ~
                    HGap ~
                    warriorLine(f.style + "-frog", f.all(f.warrior).num, f.pooled(f.warrior)) ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    info() ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    ("Frog Deck".styled(f)).div.div(xstyles.choice)(xstyles.xx)(xstyles.chm)(xstyles.chp)(xstyles.thu)(xlo.fullwidth)(new CustomStyle(rules.width("60ex"))(new StylePrefix("test")){}).pointer.onClick.param(f, "deck") ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap
                ).div(xlo.flexvcenter)), {
                    case (f : Faction, "deck") => onFactionStatus(f, false, Some("deck"))
                    case (f : Faction, more : Boolean) => onFactionStatus(f, more, None)
                    case _ =>
                        overlayPane.invis()
                        overlayPane.clear()
                })

            case f : InvasiveCCC if chapter.has("deck") =>
                showOverlay(overlayScrollX((Frog.elem ~ " Cards").hl.div ~
                    Deck.frogCCC./{ d => OnClick(d, Div(d.img, xstyles.info, xstyles.xx, xstyles.chm, xstyles.chp, styles.inline, styles.margined)) }.merge), onClick)

            case f : InvasiveCCC =>
                showOverlay(overlayScrollX((
                    HGap ~
                    HGap ~
                    HGap ~
                    f.elem.larger.larger ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    Image("ld-board-c")(styles.factionboard) ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    less("Frogs".hl.larger) ~
                    more("Frogs".hl.larger, "are", "warriors".hh, Comma, "they", "battle".hh, "and provide", "rule".hh, Dot) ~
                    desc(f.all(f.warrior).num.hl.larger, "on the map,", f.pooled(f.warrior).hl.larger, "in reserve") ~
                    HGap ~
                    warriorLine(f.style + "-frog", f.all(f.warrior).num, f.pooled(f.warrior)) ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    info() ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    ("Frog Deck".styled(f)).div.div(xstyles.choice)(xstyles.xx)(xstyles.chm)(xstyles.chp)(xstyles.thu)(xlo.fullwidth)(new CustomStyle(rules.width("60ex"))(new StylePrefix("test")){}).pointer.onClick.param(f, "deck") ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap
                ).div(xlo.flexvcenter)), {
                    case (f : Faction, "deck") => onFactionStatus(f, false, Some("deck"))
                    case (f : Faction, more : Boolean) => onFactionStatus(f, more, None)
                    case _ =>
                        overlayPane.invis()
                        overlayPane.clear()
                })

            case f : InvasiveBBB =>
                showOverlay(overlayScrollX((
                    HGap ~
                    HGap ~
                    HGap ~
                    f.elem.larger.larger ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    Image("ld-board")(styles.factionboard) ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    less("Frogs".hl.larger) ~
                    more("Frogs".hl.larger, "are", "warriors".hh, Comma, "they", "battle".hh, "and provide", "rule".hh, Dot) ~
                    desc(f.all(f.warrior).num.hl.larger, "on the map,", f.pooled(f.warrior).hl.larger, "in reserve") ~
                    HGap ~
                    warriorLine(f.style + "-frog", f.all(f.warrior).num, f.pooled(f.warrior)) ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    info() ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap
                ).div(xlo.flexvcenter)), {
                    case (f : Faction, more : Boolean) => onFactionStatus(f, more, None)
                    case _ =>
                        overlayPane.invis()
                        overlayPane.clear()
                })

            case f : InvasiveAAA =>
                showOverlay(overlayScrollX((
                    HGap ~
                    HGap ~
                    HGap ~
                    f.elem.larger.larger ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    Image("td-board")(styles.factionboard) ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    less("Frogs".hl.larger) ~
                    more("Frogs".hl.larger, "are", "warriors".hh, Comma, "they", "battle".hh, "and provide", "rule".hh, Dot) ~
                    desc(f.all(f.warrior).num.hl.larger, "on the map,", f.pooled(f.warrior).hl.larger, "in reserve") ~
                    HGap ~
                    warriorLine(f.style + "-frog", f.all(f.warrior).num, f.pooled(f.warrior)) ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    info() ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap
                ).div(xlo.flexvcenter)), {
                    case (f : Faction, more : Boolean) => onFactionStatus(f, more, None)
                    case _ =>
                        overlayPane.invis()
                        overlayPane.clear()
                })

            case f : Council =>
                showOverlay(overlayScrollX((
                    HGap ~
                    HGap ~
                    HGap ~
                    f.elem.larger.larger ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    boardImage(f)./(Image(_)(styles.factionboard)) ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    less("Bats".hl.larger) ~
                    more("Bats".hl.larger, "are", "warriors".hh, Comma, "they", "battle".hh, "and provide", "rule".hh, Dot) ~
                    desc(f.all(f.warrior).num.hl.larger, "on the map,", f.loyalists.$.num.hl.larger, "loyalists,", f.pooled(f.warrior).hl.larger, "in reserve") ~
                    HGap ~
                    warriorLine(f.style + "-bat", f.all(f.warrior).num, f.pooled(f.warrior)) ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    info() ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap
                ).div(xlo.flexvcenter)), {
                    case (f : Faction, more : Boolean) => onFactionStatus(f, more, None)
                    case _ =>
                        overlayPane.invis()
                        overlayPane.clear()
                })

            case f : Knaves =>
                showOverlay(overlayScrollX((
                    HGap ~
                    HGap ~
                    HGap ~
                    f.elem.larger.larger ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    boardImage(f)./(Image(_)(styles.factionboard)) ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    f.captains./(k => desc(k.elem.larger, k.items./(i => Image(i.imgid, styles.ii)).merge, f.is(k).?("(acting)".hl), f.status(k)./(_.txt)) ~ desc(k.text) ~ HGap).merge ~
                    HGap ~
                    HGap ~
                    less("Skunks".hl.larger) ~
                    more("Skunks".hl.larger, "are", "warriors".hh, Comma, "they", "battle".hh, "and provide", "rule".hh, Dot) ~
                    desc(f.allr(f.warrior).num.hl.larger, "on the map,", f.pooled(f.warrior).hl.larger, "in reserve") ~
                    HGap ~
                    warriorLine(f.style + "-skunk", f.allr(f.warrior).num, f.pooled(f.warrior)) ~
                    HGap ~
                    HGap ~
                    desc(f.all(Acclaim).num.hl.larger, "acclaim on the map,", f.pooled(Acclaim).hl.larger, "in reserve,", f.prisoners.num.hl.larger, "prisoners") ~
                    f.prisoners.any.?(HGap ~ prisonerLine(f, styles.wr3x).div).|(Empty) ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    info() ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap
                ).div(xlo.flexvcenter)), {
                    case (f : Faction, more : Boolean) => onFactionStatus(f, more, None)
                    case _ =>
                        overlayPane.invis()
                        overlayPane.clear()
                })

            case f : LegalAAA if chapter.has("deck") =>
                showOverlay(overlayScrollX(("Edicts").styled(f).div ~
                    EdictsAAA.deck./{ d => OnClick(d, Div(Image(d.id, styles.card), xstyles.info, xstyles.xx, xstyles.chm, xstyles.chp, styles.inline, styles.margined)) }.merge), onClick)

            case f : LegalAAA =>
                showOverlay(overlayScrollX((
                    HGap ~
                    HGap ~
                    HGap ~
                    f.elem.larger.larger ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    Image("tc-board-a")(styles.factionboard) ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    Image("tc-board-a-back")(styles.factionboard) ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    less("Bats".hl.larger) ~
                    more("Bats".hl.larger, "are", "warriors".hh, Comma, "they", "battle".hh, "and provide", "rule".hh, Dot) ~
                    desc(f.all(f.warrior).num.hl.larger, "on the map,", f.pooled(f.warrior).hl.larger, "in reserve") ~
                    HGap ~
                    warriorLine(f.style + "-bat", f.all(f.warrior).num, f.pooled(f.warrior)) ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    ("Edicts".styled(f)).div.div(xstyles.choice)(xstyles.xx)(xstyles.chm)(xstyles.chp)(xstyles.thu)(xlo.fullwidth)(new CustomStyle(rules.width("60ex"))(new StylePrefix("test")){}).pointer.onClick.param(f, "deck") ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    info() ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap
                ).div(xlo.flexvcenter)), {
                    case (f : Faction, "deck") => onFactionStatus(f, false, Some("deck"))
                    case (f : Faction, more : Boolean) => onFactionStatus(f, more, None)
                    case _ =>
                        overlayPane.invis()
                        overlayPane.clear()
                })


            case f : AbductAAA =>
                showOverlay(overlayScrollX((
                    HGap ~
                    HGap ~
                    HGap ~
                    f.elem.larger.larger ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    Image("kd-board-a")(styles.factionboard) ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    less("Skunks".hl.larger) ~
                    more("Skunks".hl.larger, "are", "warriors".hh, Comma, "they", "battle".hh, "and provide", "rule".hh, Dot) ~
                    desc(f.allr(f.warrior).num.hl.larger, "on the map,", f.pooled(f.warrior).hl.larger, "in reserve") ~
                    HGap ~
                    warriorLine(f.style + "-skunk", f.allr(f.warrior).num, f.pooled(f.warrior)) ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    info() ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap
                ).div(xlo.flexvcenter)), {
                    case (f : Faction, more : Boolean) => onFactionStatus(f, more, None)
                    case _ =>
                        overlayPane.invis()
                        overlayPane.clear()
                })

            case f : Feline =>
                showOverlay(overlayScrollX((
                    HGap ~
                    HGap ~
                    HGap ~
                    f.elem.larger.larger ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    boardImage(f)./(Image(_)(styles.factionboard)) ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    phases("Place Wood", "Craft", "Actions", "Draw") ~
                    more("Up to three Daylight actions:", "Battle".hh, Comma, "March".hh, Comma, "Recruit".hh, Comma, "Build".hh, "or", "Overwork".hh, Comma, "and one more for each", "bird".hh, "card spent", Dot) ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    less("Cats".hl.larger) ~
                    more("Cats".hl.larger, "are", "warriors".hh, Comma, "they", "battle".hh, "and provide", "rule".hh, Dot) ~
                    more("Field Hospitals".hh, Colon, "when cats are removed, a matching card can be spent to place them at the", "Keep".hh, Dot) ~
                    desc(f.all(f.warrior).num.hl.larger, "on the map,", f.pooled(f.warrior).hl.larger, "in reserve") ~
                    HGap ~
                    warriorLine(f.style + "-cat", f.all(f.warrior).num, f.pooled(f.warrior)) ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    less("Buildings".hl.larger) ~
                    more("Buildings".hl.larger, "cost", "wood".hh, "and score more for each one built", Dot) ~
                    buildingLine(_ => f.style + "-sawmill", f.all(Sawmill).num, f.pooled(Sawmill)) ~
                    buildingLine(_ => f.style + "-workshop", f.all(Workshop).num, f.pooled(Workshop)) ~
                    buildingLine(_ => f.style + "-recruiter", f.all(Recruiter).num, f.pooled(Recruiter)) ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    less("Wood".hl.larger) ~
                    more("Wood".hl.larger, "is placed at each", "sawmill".hh, "in Birdsong and spent to", "build".hh, Dot) ~
                    tokenLine(_ => f.style + "-wood", f.all(Wood).num, f.pooled(Wood)) ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    more("The Keep".hl.larger, Colon, "only the", f.elem, "can place pieces in its clearing", Dot) ~
                    f.all(Keep).none.?(desc("The", "Keep".hh, "has been removed")) ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    info() ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap
                ).div(xlo.flexvcenter)), close)

            case f : Aviary =>
                showOverlay(overlayScrollX((
                    HGap ~
                    HGap ~
                    HGap ~
                    f.elem.larger.larger ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    boardImage(f)./(Image(_)(styles.factionboard)) ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    phases("Emergency Orders", "Add to the Decree", "A New Roost", "Craft", "Resolve the Decree", "Score", "Draw") ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    f.leader./(l => desc("Leader", l.name.hl.larger)) ~
                    HGap ~
                    less("Decree".hl.larger) ~
                    more("Decree".hl.larger, "is resolved left to right; if an action cannot be taken, the Eyrie falls into", "Turmoil".hh, Dot) ~
                    Decree.all./(d => desc(d.name.hh, f.todo(d)./(s => dt.CardSuitInfo(s)).merge)).merge ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    less("Hawks".hl.larger) ~
                    more("Hawks".hl.larger, "are", "warriors".hh, Comma, "they", "battle".hh, "and provide", "rule".hh, Dot) ~
                    more("Lords of the Forest".hh, Colon, "the Eyrie rules clearings where it is tied for presence", Dot) ~
                    desc(f.all(f.warrior).num.hl.larger, "on the map,", f.pooled(f.warrior).hl.larger, "in reserve") ~
                    HGap ~
                    warriorLine(f.style + "-hawk", f.all(f.warrior).num, f.pooled(f.warrior)) ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    less("Roosts".hl.larger) ~
                    more("Roosts".hl.larger, "score at the end of each turn and add to the cards drawn", Dot) ~
                    buildingLine(_ => f.style + "-roost", f.all(Roost).num, f.pooled(Roost)) ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    (f == EE).?(
                        less("Cardinals".hl.larger) ~
                        more("Cardinals".hl.larger, "are mixed into the supply and drawn at random; on their own turns the other factions may move them as their own, ignoring rule", "(" ~ TheRedMenace.of(f) ~ ")", Dot) ~
                        desc(f.all(EECardinal).num.hl.larger, "on the map,", f.pooled(EECardinal).hl.larger, "in reserve") ~
                        HGap ~
                        more("Caravans".hh, Colon, "face up ones craft in", "Evening".hh, Comma, "and they move with the warriors", "(" ~ RovingCaravans.of(f) ~ ")", Dot) ~
                        desc(f.all(EECaravan).num.hl.larger, "face up,", f.all(EECaravanDown).num.hl.larger, "face down")
                    ).|(
                    more("Disdain for Trade".hh, Colon, "crafted items score only 1 VP unless the leader is the", "Builder".hh, Dot)) ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    info() ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap
                ).div(xlo.flexvcenter)), close)

            case f : Insurgent =>
                showOverlay(overlayScrollX((
                    HGap ~
                    HGap ~
                    HGap ~
                    f.elem.larger.larger ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    boardImage(f)./(Image(_)(styles.factionboard)) ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    phases("Revolt", "Spread Sympathy", "Craft", "Mobilize", "Train", "Military Operations", "Draw") ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    less("Sympathy".hl.larger) ~
                    more("Sympathy".hl.larger, "is spread by spending matching", "supporters".hh, "and scores more the more is on the map", Dot) ~
                    more("Outrage".hh, Colon, "a faction that removes sympathy or moves into a sympathetic clearing must add a matching card to the", "supporters".hh, Dot) ~
                    tokenLine(_ => f.style + "-sympathy", f.all(Sympathy).num, f.pooled(Sympathy)) ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    less("Bases".hl.larger) ~
                    more("Bases".hl.larger, "are placed by a", "revolt".hh, Comma, "which removes all enemy pieces in the clearing", Dot) ~
                    FoxRabbitMouse./(s => f.all(Base(s)).any.?(Image(f.style + "-base-" + s.name)(styles.building3x)).|(Image("empty-building")(styles.building3x))).merge.div ~
                    desc(f.supporters.num.hl.larger, "supporter".s(f.supporters.num), f.supporters.get.%(frogBacked(_)).num.use(n => (n > 0).?("(" ~ n.hl ~ " " ~ Frog.elem ~ ")")), FoxRabbitMouse.forall(s => f.all(Base(s)).none).?("(at most 5 without a base)")) ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    less("Critters".hl.larger) ~
                    more("Critters".hl.larger, "are", "warriors".hh, Comma, "they", "battle".hh, "and provide", "rule".hh, Dot) ~
                    more("Officers".hh, "each allow one", "military operation".hh, "in Evening", Dot) ~
                    more("Guerrilla War".hh, Colon, "as defender, the Alliance deals hits equal to the higher roll", Dot) ~
                    desc(f.all(f.warrior).num.hl.larger, "on the map,", f.officers.num.hl.larger, "officer".s(f.officers.num) + ",", f.pooled(f.warrior).hl.larger, "in reserve") ~
                    HGap ~
                    warriorLineNoGroup(f.style + "-critter", f.all(f.warrior).num, f.pooled(f.warrior)) ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    info() ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap
                ).div(xlo.flexvcenter)), close)

            case f : Hero =>
                showOverlay(overlayScrollX((
                    HGap ~
                    HGap ~
                    HGap ~
                    f.elem.larger.larger ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    boardImage(f)./(Image(_)(styles.factionboard)) ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    phases("Refresh", "Slip", "Actions", "Rest", "Draw") ~
                    more("Daylight actions exhaust items:", "Move".hh, Comma, "Battle".hh, Comma, "Explore".hh, Comma, "Aid".hh, Comma, "Quest".hh, Comma, "Strike".hh, Comma, "Repair".hh, Comma, "Craft".hh, "and the special action of the character", Dot) ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    f.character./(c => desc(c.name.styled(f).larger) ~ resources.images.hasSource(c.img).?(Image(c.img)(styles.illustration))) ~
                    HGap ~
                    less("Items".hl.larger) ~
                    more("Items".hl.larger, "are exhausted to take actions and refreshed in Birdsong; damaged items are mended by", "repairing".hh, Dot) ~
                    f.inv./(i => Image(i.imgid, styles.iii)).merge.div ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    desc(f.quests.num.hl.larger, "quest".s(f.quests.num), "completed") ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    more("Nimble".hh, Colon, "the Vagabond moves regardless of rule", Dot) ~
                    more("Lone Wanderer".hh, Colon, "the Vagabond is not a warrior and cannot be removed", Dot) ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    info() ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap
                ).div(xlo.flexvcenter)), close)

            case f : Trader =>
                showOverlay(overlayScrollX((
                    HGap ~
                    HGap ~
                    HGap ~
                    f.elem.larger.larger ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    boardImage(f)./(Image(_)(styles.factionboard)) ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    phases("Protectionism", "Score Dividends", "Gather Funds", "Actions", "Discard", "Set Costs") ~
                    more("Funds are spent in Daylight to", "Craft".hh, Comma, "Move".hh, Comma, "Battle".hh, Comma, "Draw".hh, Comma, "Recruit".hh, "or", "Establish a Trade Post".hh, Dot) ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    less("Funds".hl.larger) ~
                    more("Funds".hl.larger, "are the warriors other factions pay for", "services".hh, Comma, "gathered from", "Payments".hh, "in Birdsong", Dot) ~
                    desc(f.payments.$.num.hl.larger, "in payments,", f.funds.$.num.hl.larger, "in funds,", f.commited.$.num.hl.larger, "committed") ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    less("Trade Posts".hl.larger) ~
                    more("Trade Posts".hl.larger, "score when placed; while any are on the map, funds pay", "dividends".hh, Dot) ~
                    FoxRabbitMouse./~(s => (Image(f.style + "-trade-post-" + s.name)(styles.token3x) *** f.all(TradePost(s)).num) ++ (Image("empty-token")(styles.token3x) *** f.pooled(TradePost(s)))).merge.div ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    less("Otters".hl.larger) ~
                    more("Otters".hl.larger, "are", "warriors".hh, Comma, "they", "battle".hh, "and provide", "rule".hh, Dot) ~
                    more("Swimmers".hh, Colon, "the Riverfolk treat rivers as paths and move along them ignoring rule", Dot) ~
                    desc(f.all(f.warrior).num.hl.larger, "on the map,", f.pooled(f.warrior).hl.larger, "in reserve") ~
                    HGap ~
                    warriorLine(f.style + "-" + f.warrior, f.all(f.warrior).num, f.pooled(f.warrior)) ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    more("For Sale".hh, Colon, "the hand is public; other factions buy cards, riverboats and mercenaries at the set prices", Dot) ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    info() ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap
                ).div(xlo.flexvcenter)), close)

            case f : Fanatic =>
                showOverlay(overlayScrollX((
                    HGap ~
                    HGap ~
                    HGap ~
                    f.elem.larger.larger ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    boardImage(f)./(Image(_)(styles.factionboard)) ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    phases("Adjust the Outcast", "Discard Lost Souls", "Conspiracies", "Rituals", "Return Revealed", "Craft", "Draw") ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    f.outcast./(s => desc(f.hated.?("Hated Outcast").|("Outcast").hh, s.elem)) ~
                    desc(f.lost.num.hl.larger, "lost soul".s(f.lost.num)) ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    less("Gardens".hl.larger) ~
                    more("Gardens".hl.larger, "are built by rituals and score more the more of a suit are on the map", Dot) ~
                    more("Pilgrims".hh, Colon, "the Lizards rule any clearing with a garden", Dot) ~
                    FoxRabbitMouse./(s => buildingLine(_ => f.style + "-garden-" + s.name, f.all(Garden(s)).num, f.pooled(Garden(s)))).merge ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    less("Lizards".hl.larger) ~
                    more("Lizards".hl.larger, "are", "warriors".hh, Comma, "they", "battle".hh, "and provide", "rule".hh, Dot) ~
                    more("Revenge".hh, Colon, "lizards removed while defending become", "acolytes".hh, Comma, "who perform", "conspiracies".hh, Dot) ~
                    desc(f.all(f.warrior).num.hl.larger, "on the map,", f.acolytes.num.hl.larger, "acolyte".s(f.acolytes.num) + ",", f.pooled(f.warrior).hl.larger, "in reserve") ~
                    HGap ~
                    warriorLine(f.style + "-lizard", f.all(f.warrior).num, f.pooled(f.warrior)) ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    more("Hatred of Birds".hh, Colon, "bird cards are not wild for rituals", Dot) ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    info() ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap
                ).div(xlo.flexvcenter)), close)

            case f : Mischief =>
                showOverlay(overlayScrollX((
                    HGap ~
                    HGap ~
                    HGap ~
                    f.elem.larger.larger ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    boardImage(f)./(Image(_)(styles.factionboard)) ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    phases("Craft", "Flip", "Recruit", "Actions", "Exert", "Draw") ~
                    more("Up to three Daylight actions:", "Plot".hh, Comma, "Trick".hh, Comma, "Move".hh, "or", "Battle".hh, Dot) ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    less("Plots".hl.larger) ~
                    more("Plots".hl.larger, "are placed face down and score when", "flipped".hh, Comma, "each one costing one more warrior than the last", Dot) ~
                    more("Exposure".hh, Colon, "another faction can show a matching card to guess a face-down plot and remove it if right", Dot) ~
                    ((Plot.all./~(p => Image(f.style + "-" + p.name)(styles.token3x) *** f.all(p).diff(f.hidden).num)) ++ (Image(f.style + "-plot")(styles.token3x) *** f.hidden.num) ++ (Image("empty-token")(styles.token3x) *** (Plot.all./(f.pooled).sum - f.hidden.num))).merge.div ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    less("Ravens".hl.larger) ~
                    more("Ravens".hl.larger, "are", "warriors".hh, Comma, "they", "battle".hh, "and provide", "rule".hh, Dot) ~
                    more("Nimble".hh, Colon, "the Corvids move regardless of rule", Dot) ~
                    more("Embedded Agents".hh, Colon, "defending in a clearing with a face-down plot deals an extra hit", Dot) ~
                    desc(f.all(f.warrior).num.hl.larger, "on the map,", f.pooled(f.warrior).hl.larger, "in reserve") ~
                    HGap ~
                    warriorLine(f.style + "-raven", f.all(f.warrior).num, f.pooled(f.warrior)) ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    info() ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap
                ).div(xlo.flexvcenter)), close)

            case f =>
                println("no faction status overlay for " + f + " " + isMore + " " + chapter)
        }
    }

    def onHirelingStatus(implicit faction : Hireling, isMore : Boolean) : Unit = {
        def desc(l : Any*) = game.desc(l : _*).div
        def more(l : Any*) = isMore.?(desc(l : _*))
        def less(l : Any*) = isMore.not.?(desc(l : _*))
        def moreGap = isMore.?(HGap)
        def lessGap = isMore.not.?(HGap)

        def info() =
            less(("More Info".hh).div.div(xstyles.choice)(xstyles.xx)(xstyles.chm)(xstyles.chp)(xstyles.thu)(xlo.fullwidth)(new CustomStyle(rules.width("60ex"))(new StylePrefix("test")){}).pointer.onClick.param(faction, !isMore)) ~
            more(("Less Info".hh).div.div(xstyles.choice)(xstyles.xx)(xstyles.chm)(xstyles.chp)(xstyles.thu)(xlo.fullwidth)(new CustomStyle(rules.width("60ex"))(new StylePrefix("test")){}).pointer.onClick.param(faction, !isMore))

        faction @@ {
            case f : StreetBand.type =>
                showOverlay(overlayScrollX((
                    (Image("info:street-band-1")(styles.illustration) ~ Image("info:street-band-2")(styles.illustration)).div ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    f.name.f.larger.larger ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    desc("Enchant".hl.larger) ~
                    more("Enemy factions can't leave the", "clearing".hh, "with a ", Weasel.of(f), "on the same turn they", "entered".hh, "it") ~
                    more("They can leave the clearing freely", "before".hh, "entering") ~
                    more("Killing all", Weasel.sof(f), "in a clearing ends the spell there") ~
                    f.enchanted.some./(l => desc("Enchanted clearing".s(l.num), (l.num > 1).?(Colon).|(Dash), l./(_.elem).commaAnd)) ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    desc(Daylight) ~
                    desc("Place a", Weasel.of(f), "in any clearing") ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    desc("Weasels".hl.larger) ~
                    desc(f.all(f.warrior).num.hl.larger, "on the map,", f.pooled(f.warrior).hl.larger, "in reserve") ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    warriorLineNoGroup(f.style + "-weasel", f.all(f.warrior).num, f.pooled(f.warrior)) ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    info() ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap
                ).div(xlo.flexvcenter)), {
                    case (f : Hireling, more : Boolean) => onHirelingStatus(f, more)
                    case _ =>
                        overlayPane.invis()
                        overlayPane.clear()
                })

            case f : BanditGangs.type =>
                showOverlay(overlayScrollX((
                    (Image("info:bandit-gangs-1")(styles.illustration) ~ Image("info:bandit-gangs-2")(styles.illustration)).div ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    f.name.f.larger.larger ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    desc(Daylight) ~
                    less("Recruit own", "warriors".hh, "at each", f.warrior.of(f)) ~
                    more("Recruit controller's faction", "warriors".hh) ~
                    more("in each clearing where", f, "are present,") ~
                    more("one for each", f.warrior.of(f)) ~
                    desc("~".hl, "or", "~".hl) ~
                    less("Place", f.warrior.of(f), "with their controller") ~
                    more("Place", f.warrior.of(f), "anywhere where controllers's faction is present") ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    desc("Quills".hl.larger) ~
                    more(f, "can't be battled if their controller is present") ~
                    f.presence.intersect(f.owner.?(_.presence)).some./(l => desc("Can't be battled in", l./(_.elem).commaAnd)) ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    desc("Porcupines".hl.larger) ~
                    desc(f.all(f.warrior).num.hl.larger, "on the map,", f.pooled(f.warrior).hl.larger, "in reserve") ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    warriorLineNoGroup(f.style + "-porcupine", f.all(f.warrior).num, f.pooled(f.warrior)) ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    info() ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap
                ).div(xlo.flexvcenter)), {
                    case (f : Hireling, more : Boolean) => onHirelingStatus(f, more)
                    case _ =>
                        overlayPane.invis()
                        overlayPane.clear()
                })

            case f : MoleArtisians.type =>
                showOverlay(overlayScrollX((
                    Image("info:mole-artisians")(styles.illustration) ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    f.name.f.larger.larger ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    less("Crafted", "item cards".hh, "return to the hand at the end of turn") ~
                    more("The", "controller".hh, "can", "reveal".hh, "an item card when", "crafting".hh, Comma, "instead of", "discarding".hh, "it.") ~
                    more("At the end of", Evening, "all cards revealed this way go back to the hand.") ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    more("Works", "multiple".hh, "times per turn.") ~
                    more("The", "controller".hh, "can end their turn with six or more cards.") ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    info() ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap
                ).div(xlo.flexvcenter)), {
                    case (f : Hireling, more : Boolean) => onHirelingStatus(f, more)
                    case _ =>
                        overlayPane.invis()
                        overlayPane.clear()
                })

            case f : RatSmugglers.type =>
                showOverlay(overlayScrollX((
                    Image("info:rat-smugglers")(styles.illustration) ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    f.name.f.larger.larger ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    desc(Daylight) ~
                    desc("The", "controller".hh, "can discard a", "card".hh, "with an", "item".hh, "on it to", "move".hh, "or", "battle".hh) ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    more("Works", "multiple".hh, "times per turn") ~
                    more("It is", "not".hh, "necessary to be able to", "craft".hh, "the card") ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    info() ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap
                ).div(xlo.flexvcenter)), {
                    case (f : Hireling, more : Boolean) => onHirelingStatus(f, more)
                    case _ =>
                        overlayPane.invis()
                        overlayPane.clear()
                })

            case f : StoicProtector.type =>
                showOverlay(overlayScrollX((
                    // Image("info:stoic-protector")(styles.illustration) ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    f.name.f.larger.larger ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    less("Prevents", "battle".hh, "or", "removal".hh) ~
                    more("Where", Deer.of(f), "is present, enemies cannot battle or remove", "controller's".hh, "faction pieces.") ~
                    more("If enemies deal", "hits".styled(styles.hit), "defending in", "battle".hh, Comma, "those are negated.") ~
                    more(Deer.of(f), "itself cannot be battled or removed too.") ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    desc("Start".hl, "of", Birdsong) ~
                    less("Move", Deer.of(f), "ignoring rule") ~
                    more("Move", Deer.of(f), "to any adjanced clearing regardless of", "rule".hh, Dot) ~
                    more(Snare.of(CC), "prevents movement", Dot) ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    more("When hired for the first time,", Deer.of(f), "is placeed in any clearing with owner's faction pieces.") ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    desc("Deer".hl.larger) ~
                    Image(f.style + "-deer", styles.wr3x) ~
                    HGap ~
                    HGap ~
                    HGap ~
                    info() ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap
                ).div(xlo.flexvcenter)), {
                    case (f : Hireling, more : Boolean) => onHirelingStatus(f, more)
                    case _ =>
                        overlayPane.invis()
                        overlayPane.clear()
                })

            case f : ForestPatrol.type =>
                showOverlay(overlayScrollX((
                    Image("info:forest-patrol")(styles.illustration) ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    f.name.f.larger.larger ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    desc(Daylight) ~
                    desc(StrayCat.sof(f), "can", "move".hh, "and then can", "battle".hh, "anywhere") ~
                    desc("~".hl, "or", "~".hl) ~
                    desc("Place all", StrayCat.sof(f), "from the", "hospital".hh, "to any clearing with", StrayCat.of(f)) ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~

                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    desc("Patrols".hl.larger) ~
                    desc(clearings./~(f.at).num.hl.larger, "on the map,", f.hospital.num.hl.larger, "in the", "hospital".hh) ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    warriorLineNoGroup(f.style + "-stray-cat", clearings./~(f.at).num, f.hospital.num) ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    more("Whenever any number of", StrayCat.sof(f), "are removed,", "one".hh, "of them goes to the", "hospital".hh) ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    info() ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap
                ).div(xlo.flexvcenter)), {
                    case (f : Hireling, more : Boolean) => onHirelingStatus(f, more)
                    case _ =>
                        overlayPane.invis()
                        overlayPane.clear()
                })

            case f : LastDynasty.type =>
                showOverlay(overlayScrollX((
                    Image("info:last-dynasty")(styles.illustration) ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    f.name.f.larger.larger ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    desc(Daylight) ~
                    more("If", f, "is not present on the map, place all", f.warrior.sof(f)) ~
                    more("in a clearing on the map edge and", "battle".hh) ~
                    less("Respawn all", f.warrior.sof(f), "if none and ", "battle".hh) ~
                    desc("~".hl, "or else", "~".hl) ~
                    more("If", f, "rules".hh, "its clearing,", "move".hh, "all", Vulture.sof(f), "and then", "battle".hh) ~
                    less("If", "rule".hh, "then", "move".hh, "all", "and", "battle".hh) ~
                    desc("~".hl, "or else", "~".hl) ~
                    more("Battle".hh, "and then", "battle".hh, "again if able") ~
                    less("Battle".hh, "twice") ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    more("On Setup".hl.larger) ~
                    more("Place all", f.warrior.sof(f), "in a clearing on the map edge") ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    desc("Vultures".hl.larger) ~
                    desc(f.all(f.warrior).num.hl.larger, "on the map,", f.pooled(f.warrior).hl.larger, "in reserve") ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    warriorLineNoGroup(f.style + "-vulture", f.all(f.warrior).num, f.pooled(f.warrior)) ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    info() ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap
                ).div(xlo.flexvcenter)), {
                    case (f : Hireling, more : Boolean) => onHirelingStatus(f, more)
                    case _ =>
                        overlayPane.invis()
                        overlayPane.clear()
                })

            case f : SpringUprising.type =>
                showOverlay(overlayScrollX((
                    Image("info:spring-uprising")(styles.illustration) ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    f.name.f.larger.larger ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    desc("Start".hl, "of", Birdsong) ~
                    desc("Roll between", Fox, ", ", Rabbit, "and", Mouse) ~
                    desc("In a matching", "clearing".hh) ~
                    desc("Place", Animal.of(f)) ~
                    desc("~".hl, "or", "~".hl) ~
                    desc("Remove", Animal.of(f), "and all enemy pieces") ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    desc("Insurgent".hl.larger) ~
                    more("To battle", f, "attacker", "must".hh, "first discard a", "card".hh, "matching their", "clearing") ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    more("On Take".hl.larger) ~
                    more("If", f, "is not present on the map,") ~
                    more("roll between", Fox, ", ", Rabbit, "and", Mouse, "and place", Animal.of(f), "in a matching clearing") ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    more("On Setup".hl.larger) ~
                    more("Roll between", Fox, ", ", Rabbit, "and", Mouse, " twice and place", Animal.sof(f), "in a matching clearings") ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    desc("Animals".hl.larger) ~
                    desc(f.all(f.warrior).num.hl.larger, "on the map,", f.pooled(f.warrior).hl.larger, "in reserve") ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    warriorLineNoGroup(f.style + "-animal", f.all(f.warrior).num, f.pooled(f.warrior)) ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    info() ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap
                ).div(xlo.flexvcenter)), {
                    case (f : Hireling, more : Boolean) => onHirelingStatus(f, more)
                    case _ =>
                        overlayPane.invis()
                        overlayPane.clear()
                })

            case f : TheExile.type =>
                showOverlay(overlayScrollX((
                    Image("info:the-exile")(styles.illustration) ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    f.name.f.larger.larger ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    desc(Daylight) ~
                    less("Exhaust", 1.hl, "item to", "move".hh, Bear.of(f)) ~
                    less("Exhaust", 2.hl, "items to", "battle".hh, "with", Bear.of(f)) ~
                    more("Exhaust", 1.hl, "item to", "move".hh, Bear.of(f), "to an adjanced forest.") ~
                    more("Exhaust", 2.hl, "items to", "battle".hh, "with", Bear.of(f), "in an adjanced clearing.") ~
                    more("Deals", "hits".styled(styles.hit), "up to the number of", "items".hh, Dot) ~
                    more("Taken", "hits".styled(styles.hit), "exhaust".hh, "items, or", "remove".hh, "items if all are exhausted.") ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    less("Give items to score", 1.vp, "and draw a", "card".hh) ~
                    more("All players on their turn can give a crafted", "item".hh, "to score", 1.vp, "and draw a", "card".hh, Dot) ~
                    more("Requires a faction piece in a clearing adjanced to the forest with the", Bear.of(f), Dot) ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    desc("Items".hl.larger) ~
                    itemLine(n => (n < f.exhausted.num).?(f.exhausted(n).imgid + "-exhausted").|(f.ready(n - f.exhausted.num).imgid), f.exhausted.num + f.ready.num, f.exhausted.num + f.ready.num) ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    desc("Bear".hl.larger) ~
                    Image(f.style + "-bear", styles.wr3x) ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    info() ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap
                ).div(xlo.flexvcenter)), {
                    case (f : Hireling, more : Boolean) => onHirelingStatus(f, more)
                    case _ =>
                        overlayPane.invis()
                        overlayPane.clear()
                })

            case f : RiverfolkFlotilla.type =>
                showOverlay(overlayScrollX((
                    Image("info:flotilla")(styles.illustration) ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    f.name.f.larger.larger ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    desc(Birdsong) ~
                    less("All faction present draw a card") ~
                    less(Flotilla.of(f), "moves along the river, and then may battle") ~
                    more("Each player with factions pieces at the", Flotilla.of(f), "may draw a card.") ~
                    more(Flotilla.of(f), "must move along the river, ignoring rule.") ~
                    more("Then ", Flotilla.of(f), "may battle, dealing up to", 3.hits, Dot) ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    more(Flotilla.of(f), "is a pawn, it cannot be battled or removed.") ~
                    less(Flotilla.of(f), "cannot be battled or removed") ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    desc("Flotilla".hl.larger) ~
                    Image(f.style + "-flotilla", styles.wr3x) ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    info() ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap ~
                    HGap
                ).div(xlo.flexvcenter)), {
                    case (f : Hireling, more : Boolean) => onHirelingStatus(f, more)
                    case _ =>
                        overlayPane.invis()
                        overlayPane.clear()
                })

            case f =>
                onClick(("view-hireling-card", f))
        }
    }

    // A hireling's card, as its side in play reads, and who has it
    def hirelingStatusLine(h : Hireling) : Elem =
        game.unhired.has(h).?("In the supply".hl).|(
            h.owner./(o => "Controlled by " ~ o.elem ~ " (" ~ o.contracts.count(h).hl ~ " control marker".s(o.contracts.count(h)) ~ ")").|("Hired".hl)
        )

    def showHirelings() {
        val markers = game.thresholds./(n => $(4, 8, 12).has(n).?(Image("hireling-tab-" + n, styles.hirelingmarker)).|(n.vp)).merge

        showOverlay(overlayScrollX(
            "Hirelings".hl.larger.div ~
            game.thresholds.any.?(("Next hireling at " ~ game.thresholds./(_.vp).comma.merge).div).|("All hirelings have been taken".txt.div) ~
            markers.div ~
            HGap ~
            (game.hirelings ++ game.unhired).distinct.but(InfectedHorde).but(TrapLayer).but(LegendBeast).but(GuanoMess)./(h =>
                OnClick(("view-hireling-card", h), (
                    Image("hireling-card:" + h.style + "-card", styles.hirelingcard) ~
                    (h.elem ~ (h.demoted).?(" (demoted)").|(" (staunch)")).div ~
                    hirelingStatusLine(h).div
                ).div(styles.margined).div(xstyles.choice)(xstyles.xx)(xstyles.chm)(xstyles.chp)(styles.inline).pointer)
            ).merge
        ), onClick)
    }

    def onClickMore(f : Any) = f @@ {
        case f : Faction => println("onClickMore: " + f)

        case Nil =>
            overlayPane.invis()
            overlayPane.clear()
    }

    override def onClick(a : Any) = a @@ {
        // In pass and play, only the notifications of the player holding the device are seen by a tap
        case _ if { seen = passing.?(seen ++ game.notifications.diff(seen).%(n => passedTo.exists(n.factions.has))).|(game.notifications) ; saveSeen() ; false } =>

        case "view-hirelings" =>
            showHirelings()

        case ("view-hireling-card", h : Hireling) =>
            showOverlay(overlayScrollX(
                Image("hireling-card:" + h.style + "-card", styles.hirelingcardbig) ~
                (h.elem ~ (h.demoted).?(" (demoted)").|(" (staunch)")).div ~
                (game.hirelings ++ game.unhired).has(h).?(hirelingStatusLine(h).div) ~
                HGap ~
                ("All Hirelings".hh).div.div(xstyles.choice)(xstyles.xx)(xstyles.chm)(xstyles.chp)(xstyles.thu)(xlo.fullwidth).pointer.onClick.param("view-hirelings")
            ), onClick)

        case ("view-monster", m : LegendMonster) =>
            showOverlay(overlayFitX(
                Image("monster-card-" + m.id, styles.landmarkcard) ~ Image("monster-card-" + m.id + "-weapon", styles.landmarkcard) ~
                (m.elem ~ (game.monster.has(m) && game.monsterHealth > 0).?(" (health " ~ (game.monsterHealth > 1).?(game.monsterHealth.hl).|("the ghost".hh) ~ ")")).div
            ), onClick)

        // a Simple Landmark has no card: its piece, its rule and where the game stands with it (2026-11-28, asked for)
        case ("view-landmark", p : Piece, r : Region) if simpleLandmark(p).any =>
            val l = simpleLandmark(p).get
            def line(e : Elem) = e.div(xstyles.info)(xstyles.xx)(xstyles.chm)(xstyles.chp)(xstyles.thu)(styles.extrachp)
            val c = r.as[Clearing]
            val rulers = c./~(c => factions.%(game.states.contains).%(_.rules(c)))
            val present = c./~(c => factions.%(game.states.contains).%(_.present(c)))
            def names(l : $[Faction]) = l./(_.elem).some./(_.reduce(_ ~ ", " ~ _)).|("nobody".txt)
            val image = p @@ {
                case SimpleForge => "simple-forge"
                case SimpleMarket => "simple-market"
                case RoyalTree => "royal-tree"
                case _ => game.tower.any.?("birdsong-tower-inverted").|("tower")
            }

            val now : Elem = l @@ {
                case BirdsongTowerLandmark => line("Rules " ~ r.elem ~ " now: " ~ names(rulers))
                case SimpleForgeLandmark => line("Can craft with it now: " ~ names(present))
                case SimpleMarketLandmark => line("Can use it now: " ~ names(present) ~ " (on their own turn, once a turn)")
                case RoyalTreeLandmark => line("Rules " ~ r.elem ~ " now: " ~ names(rulers) ~ "; on their own turn: " ~ names(present))
            }

            showOverlay(overlayScrollX(
                ("Simple Landmark: ".txt ~ l.name.hh ~ " in " ~ r.elem).div ~
                Image(image, styles.landmarkpiece).div ~
                l.explain.drop(1)./(e => line(e)).merge ~
                now ~
                line("Setup".hh ~ ": " ~ l.explain.head)
            ), onClick)

        case ("view-landmark", p : Piece, r : Region) =>
            showOverlay(overlayFitX(
                landmarkCard(p)./(c => Image("landmark-card:" + c, styles.landmarkcard)).|(Empty) ~
                ((p == LostCity).?("Lost City").|(p.name).hh ~ " in " ~ r.elem).div
            ), onClick)

        // the Outsiders maps' own rules, with where the game stands (root/outsiders-maps.scala)
        case "view-map-rules" =>
            def para(e : Elem) = e.div(xstyles.info)(xstyles.xx)(xstyles.chm)(xstyles.chp)(xstyles.thu)(styles.extrachp)

            val settling = OutsidersMaps.settling(game).?(
                ("Deep Woods".styled(styles.forest) ~ " " ~ SpacedDash ~ " " ~ "Settling".hh).div ~
                OutsidersMaps.settlingRules./(para).merge ~
                para("Settled".hh ~ ": " ~ game.settled.keys.$.some./(_./(c => c.elem ~ " (" ~ game.mapping(c)./(_.elem).merge ~ ", " ~ game.slots(c).hl ~ " " ~ (game.slots(c) == 1).?("slot").|("slots") ~ ")").reduce(_ ~ ", " ~ _)).|("none yet".txt)) ~
                para("Unsettled".hh ~ ": " ~ game.clearings.%(c => OutsidersMaps.unsettled(c)(game)).some./(_./(_.elem).reduce(_ ~ ", " ~ _)).|("none".txt)) ~
                para("Settlers left".hh ~ ": " ~ FoxRabbitMouse./(s => s.elem ~ " " ~ OutsidersMaps.settlersLeft(s)(game).hl).reduce(_ ~ ", " ~ _) ~ "; clearing tiles left: " ~ game.settleTiles.num.hl ~ " and " ~ game.settleRuinTiles.num.hl ~ " " ~ "R".hh)
            ).|(Empty)

            val water = OutsidersMaps.water(game).?(
                ("Wastelands".styled(Rabbit) ~ " " ~ SpacedDash ~ " " ~ "Water and Barren Trails".hh).div ~
                OutsidersMaps.waterRules./(para).merge ~
                para("Barren trails".hh ~ ": " ~ WastelandsBoard.barren./{ case (a, b) => a.elem ~ " - " ~ b.elem }.reduce(_ ~ ", " ~ _)) ~
                para("Water".hh ~ ": " ~ factions./(f => f.elem ~ " " ~ OutsidersMaps.waterOf(f)(game).hl).reduce(_ ~ ", " ~ _) ~ "; in the supply: " ~ (game.waterSupply < 0).?(game.players.num).|(game.waterSupply).hl)
            ).|(Empty)

            // the map's rules off in this game: the Map Rules button is shown on both maps all the same, so say so (2026-11-19)
            val off =
                (game.board == DeepWoodsBoard && OutsidersMaps.settling(game).not).?(
                    ("Deep Woods".styled(styles.forest) ~ " " ~ SpacedDash ~ " " ~ "Settling".hh).div ~
                    para("Off in this game: every clearing tile is on the clearing of its number from the start, so there is nothing to settle.".txt)
                ).|(Empty) ~
                (game.board == WastelandsBoard && OutsidersMaps.water(game).not).?(
                    ("Wastelands".styled(Rabbit) ~ " " ~ SpacedDash ~ " " ~ "Water and Barren Trails".hh).div ~
                    para("Off in this game: the barren trails are plain paths, and there is no Water.".txt)
                ).|(Empty)

            showOverlay(overlayScrollX(settling ~ water ~ off), onClick)

        case ("view-water", kind) =>
            // Words as separate pieces, so a long sentence wraps between them
            def line(l : Any*) = game.desc(l.$./~{ case s : String => s.split(' ').$.%(_.nonEmpty) ; case x => $(x) } : _*).div(xstyles.info)(xstyles.xx)(xstyles.chm)(xstyles.chp)(xstyles.thu)(styles.extrachp)

            val lake = game.board == LakeBoard
            val water = lake.?("the lake").|("rivers")
            val riverside = game.riverside

            def inDeck(e : CardEffect) = game.playingDeck.of[CraftEffectCard].exists(_.effect == e) && game.outOfGameCards.$.of[CraftEffectCard].exists(_.effect == e).not
            def hired(h : Hireling) = (game.hirelings ++ game.unhired).has(h)

            // What uses the water in this game, listed only when it is in play
            val uses =
                factions.of[Trader]./(f => line(f.elem, "warriors move along", water, "as if it were a path, and recruit in any clearing by the water; other players may buy", "Riverboats".hl, "from them to do the same for a turn")) ++
                factions.of[CommonInvasive]./(f => line(f.elem, "warriors move along", water, "as if it were a path")) ++
                hired(RiverfolkFlotilla).$(line(RiverfolkFlotilla.elem, "sets up by the water and moves along", water)) ++
                hired(RiverRoamers).$(line(RiverRoamers.elem, "place their pieces in clearings by the water")) ++
                hired(OtterDivers).$(line(OtterDivers.elem, "let their controller move into or out of a clearing by the water without ruling it")) ++
                inDeck(BoatBuilders).$(line("Boat Builders".hl, "(a card) lets the player who crafted it move along", water, "as if it were a path")) ++
                inDeck(Riversteads).$(line("Riversteads".hl, "(a card) makes its owner draw a card at the start of Birdsong for each clearing by the water with their pieces, then it is discarded")) ++
                game.ferry./(c => line("The", "Ferry".hl, "in", c.elem, "carries one player a turn from its clearing to another by the water; the Ferry goes along and the player draws a card"))

            val header = kind @@ {
                case c : Clearing => (c.name.hh ~ " (flooded)").div
                case "scenery" => "Water".hh.div
                case _ => lake.?("The Lake").|("The River").hh.div
            }

            val body = kind @@ {
                case "scenery" =>
                    line("This water is only scenery: it isn't part of the river, and nothing in the game uses it")

                case c : Clearing if board.floodPaths(c).any =>
                    line(c.elem, "is flooded: it isn't a clearing, and the paths on its flood marker make", board.floodPaths(c)./{ case (a, b) => game.desc(a.elem, "and", b.elem) }.commaAnd, "adjacent")

                case c : Clearing =>
                    line(c.elem, "is flooded: it isn't a clearing, and no piece can go there") ~
                    line("The clearings around it,", game.desc(board.connected(c).intersect(game.clearings)./(_.elem).commaAnd) ~ ",", "are by the water, and linked to each other along it") ~
                    uses.merge

                case _ =>
                    line(lake.?("The lake").|("A river"), "isn't a path: pieces only move along it with what is listed below") ~
                    riverside.any.?(line("Clearings by the water:", riverside./(_.elem).commaAnd)).|(Empty) ~
                    uses.some./(_.merge).|(line("Nothing in this game uses", lake.?("the lake").|("the river")))
            }

            showOverlay(overlayScrollX(header ~ body), onClick)

        case ("view-blizzard", a : Clearing, b : Clearing) =>
            def line(l : Any*) = game.desc(l.$./~{ case s : String => s.split(' ').$.%(_.nonEmpty) ; case x => $(x) } : _*).div(xstyles.info)(xstyles.xx)(xstyles.chm)(xstyles.chp)(xstyles.thu)(styles.extrachp)

            val now = game.blizzard.headOption
            val here = now.exists(_ == (a, b))
            val blocks = line("No piece can move between those two clearings, along a path or the river, and they aren't adjacent while the blizzard is there")
            val spots = game.board.blizzard./{ case (c, d) => game.desc(c.elem, "and", d.elem, now.has((c, d)).?("(the blizzard now)".hl).|(Empty)) }

            showOverlay(overlayScrollX(
                here.?("Blizzard".hh).|("Blizzard spot".hh).div ~
                here.?(
                    line("The blizzard blocks the way between", a.elem, "and", b.elem) ~ blocks
                ).|(
                    line("This snowflake marks a spot the blizzard may move to, between", a.elem, "and", b.elem) ~
                    now./{ case (c, d) => line("The blizzard now blocks the way between", c.elem, "and", d.elem) ~ blocks }.|(Empty)
                ) ~
                line("Each time every player has taken a turn, a die is rolled and the blizzard moves to one of its", game.board.blizzard.num.toString, "spots at random (it may stay where it is):") ~
                spots./(_.div(xstyles.info)(xstyles.xx)(xstyles.chm)(xstyles.chp)(xstyles.thu)(styles.extrachp)).merge
            ), onClick)

        // what is in a clearing or a forest, tapped on the map with no choice about it (2026-11-30, asked for): its pieces by
        // faction, drawn as on the map (so face-down relics, plots and insight stay face down), who rules it, its building
        // slots and what it is next to
        case ("view-region", r : Region) =>
            def line(e : Elem) = e.div(xstyles.info)(xstyles.xx)(xstyles.chm)(xstyles.chp)(xstyles.thu)(styles.extrachp)
            def names(l : $[Elem]) = l.some./(l => game.desc(l.commaAnd)).|("none".txt)

            val figures = currentGame.ui.graveyard.?(game.graveyard.get(r).|(Nil)).|(game.displayRegion(r))
            val owners = figures./(_.faction).distinct

            val pieces = owners./{ f =>
                val mine = figures.%(_.faction == f)./(_.piece).distinct./{ p =>
                    val n = figures.count(o => o.faction == f && o.piece == p)
                    Image(DrawItem(r, f, p, 0, 0).icon.key, styles.regionpiece) ~ (n > 1).?(("×" + n).hl).|(Empty) ~ " " ~ (f == Neutral).?(p.name.hl).|(p.of(f))
                }
                line((f == Neutral).?("On the map".hh).|(f.elem) ~ ": " ~ mine.reduce(_ ~ ", " ~ _))
            }

            val body = r @@ {
                case c : Clearing =>
                    val rulers = factions.%(game.states.contains).%(_.rules(c))
                    line("Clearing".hh ~ (game.mapping.get(c)./(_./(_.elem)).|($).some./(l => ", " ~ l.reduce(_ ~ " and " ~ _)).|(Empty))) ~
                    line("Ruled by".hh ~ ": " ~ names(rulers./(_.elem))) ~
                    line("Building slots".hh ~ ": " ~ game.slots(c).hl ~ ", free " ~ game.freeSlots(c).hl) ~
                    line("Adjacent clearings".hh ~ ": " ~ names(game.connected(c)./(_.elem))) ~
                    line("Forests beside it".hh ~ ": " ~ names(game.board.forests.%(f => game.board.fromForest(f).has(c))./(_.elem)))
                case f : Forest =>
                    line("Forest".hh) ~
                    line("Clearings around it".hh ~ ": " ~ names(game.fromForest(f)./(_.elem)))
                case _ => Empty
            }

            showOverlay(overlayScrollX(
                r.elem.div ~
                body ~
                pieces.some./(_.merge).|(line("Nothing is here".txt))
            ), onClick)

        case ("notifications", Some(f : Faction)) =>
            seen = $
            seenBefore = 0
            showNotifications($(f))

        case ("notifications", Some(f : PlayerN)) =>
            seen = $
            seenBefore = 0
            showNotifications(currentGame.ptf.get(f).$)

        case ("notifications", None) =>
            seen = $
            seenBefore = 0
            showNotifications(factions)

        // The "looked at" of a hand look in the log: the cards seen, for the faction that saw them (or anyone once the game is over)
        case PeekedHandView(f, o, l) =>
            val viewer = game.isOver || lastSelf./(fix).has(f) || (callbacks.hotseat && (passing.not || passedTo./(fix).has(f)))

            if (viewer)
                showOverlay(overlayScrollX((f.elem ~ " looked at " ~ o.elem ~ " cards").div ~
                    l./{ d => OnClick(d, Div(d.img, xstyles.info, xstyles.xx, xstyles.chm, xstyles.chp, styles.inline, styles.margined)) }.merge), onClick)
            else
                showOverlay(overlayScrollX((f.elem ~ " looked at " ~ o.elem ~ " cards").div ~
                    ("Only " ~ f.elem ~ " saw them.").div(xstyles.info)), onClick)

        case ("view-scorelog", f : Faction) =>
            showOverlay(overlayScrollX((f.name.styled(f) ~ " scored").div ~
                f.scorelog./(_.div(xstyles.info)(xstyles.xx)(xstyles.chm)(xstyles.chp)(xstyles.thu)(styles.extrachp)).merge), onClick)

        // the Warriors Wake's Hoarders: the discard pile is on their board, and only they look through it
        case "view-discard" if WarriorsWake.hoarded && game.isOver.not && factions.of[WarriorsWake].exists(f => lastSelf./(fix).has(f) || (callbacks.hotseat && (passing.not || passedTo./(fix).has(f)))).not =>
            showOverlay(overlayScrollX("Discard Pile".hl.div ~
                (game.pile.num.hl ~ " cards, on the " ~ factions.of[WarriorsWake].first.elem ~ " board (" ~ WakeHoarders.of(factions.of[WarriorsWake].first) ~ ")").div(xstyles.info)), onClick)

        case "view-discard" =>
            showOverlay(overlayScrollX("Discard Pile".hl.div ~
                game.pile./{ d => OnClick(d, Div(d.img, xstyles.info, xstyles.xx, xstyles.chm, xstyles.chp, styles.inline, styles.margined)) }.merge), onClick)

        case ("view-frog-discard", f : InvasiveCCC) =>
            showOverlay(overlayScrollX((Frog.elem ~ " Discard Pile").hl.div ~
                f.pile./{ d => OnClick(d, Div(d.img, xstyles.info, xstyles.xx, xstyles.chm, xstyles.chp, styles.inline, styles.margined)) }.merge), onClick)

        case ("view-frog-discard", f : InvasiveBBB) =>
            showOverlay(overlayScrollX((Frog.elem ~ " Discard Pile").hl.div ~
                f.pile./{ d => OnClick(d, Div(d.img, xstyles.info, xstyles.xx, xstyles.chm, xstyles.chp, styles.inline, styles.margined)) }.merge), onClick)

        case ("view-frog-discard", f : InvasiveAAA) =>
            showOverlay(overlayScrollX((Frog.elem ~ " Discard Pile").hl.div ~
                f.pile./{ d => OnClick(d, Div(d.img, xstyles.info, xstyles.xx, xstyles.chm, xstyles.chp, styles.inline, styles.margined)) }.merge), onClick)

        case "view-dominances" =>
            showOverlay(overlayScrollX("Dominances".hl.div ~
                game.dominances./{ d => OnClick(d, Div(d.img, xstyles.info, xstyles.xx, xstyles.chm, xstyles.chp, styles.inline, styles.margined)) }.merge), onClick)

        case "view-quests" =>
            showOverlay(overlayScrollX("Quests".hl.div ~
                game.quests.take(3)./{ q => OnClick(q, Div(q.img, xstyles.info, xstyles.xx, xstyles.chm, xstyles.chp, styles.inline, styles.margined)) }.merge), onClick)

        case "view-deck" =>
            // a Frog card on top shows its back
            val frogOnTop = homelandFrogs && game.deck.get.headOption.exists(Deck.frogEEE.has)

            showOverlay(overlayScrollX("Draw Deck".hl.div ~
                1.to(game.deck.num)./{ n => Div(Image((n == 1 && frogOnTop).?(frogBackArt).|(deckBack), styles.card), xstyles.info, xstyles.xx, xstyles.chm, xstyles.chp, styles.inline, styles.margined) }.merge), onClick)

        case ("view-frog-deck", f : InvasiveEEE) =>
            showOverlay(overlayScrollX(("Pond".styled(f) ~ " (top card first)").div ~
                f.pond.get.reverse./{ d => OnClick(d, Div(d.img, xstyles.info, xstyles.xx, xstyles.chm, xstyles.chp, styles.inline, styles.margined)) }.merge), onClick)

        case ("view-frog-deck", f : InvasiveDDD) =>
            showOverlay(overlayScrollX((Frog.elem ~ " Deck").hl.div ~
                Deck.frogDDD./{ d => OnClick(d, Div(d.img, xstyles.info, xstyles.xx, xstyles.chm, xstyles.chp, styles.inline, styles.margined)) }.merge), onClick)

        case ("view-frog-deck", f : InvasiveCCC) =>
            showOverlay(overlayScrollX((Frog.elem ~ " Draw Deck").hl.div ~
                1.to(f.deck.num)./{ n => Div(Image("card-frog-back-art", styles.card), xstyles.info, xstyles.xx, xstyles.chm, xstyles.chp, styles.inline, styles.margined) }.merge), onClick)

        case ("view-frog-deck", f : InvasiveBBB) =>
            showOverlay(overlayScrollX((Frog.elem ~ " Draw Deck").hl.div ~
                1.to(f.deck.num)./{ n => Div(Image("card-frog-back-art", styles.card), xstyles.info, xstyles.xx, xstyles.chm, xstyles.chp, styles.inline, styles.margined) }.merge), onClick)

        case ("view-frog-deck", f : InvasiveAAA) =>
            showOverlay(overlayScrollX((Frog.elem ~ " Draw Deck").hl.div ~
                1.to(f.deck.num)./{ n => Div(Image("card-frog-back-art", styles.card), xstyles.info, xstyles.xx, xstyles.chm, xstyles.chp, styles.inline, styles.margined) }.merge), onClick)

        case ("view-hand", f : Trader) =>
            showOverlay(overlayScrollX((f.name.styled(f) ~ " hand").div ~
                f.hand./{ d => OnClick(d, Div(d.img, xstyles.info, xstyles.xx, xstyles.chm, xstyles.chp, styles.inline, styles.margined)) }.merge), onClick)

        case ("view-hand", f : Fanatic) =>
            showOverlay(overlayScrollX((f.name.styled(f) ~ " hand").div ~
                handBacks(f) ~
                f.revealed./{ d => OnClick(d, Div(d.img, xstyles.info, xstyles.xx, xstyles.chm, xstyles.chp, styles.inline, styles.margined)) }.merge), onClick)

        case ("view-hand", f : Underground) =>
            showOverlay(overlayScrollX((f.name.styled(f) ~ " hand").div ~
                handBacks(f) ~
                f.revealed./{ d => OnClick(d, Div(d.img, xstyles.info, xstyles.xx, xstyles.chm, xstyles.chp, styles.inline, styles.margined)) }.merge), onClick)

        case ("view-hand", f : Faction) =>
            showOverlay(overlayScrollX((f.name.styled(f) ~ " hand").div ~
                handBacks(f)), onClick)

        case ("view-decree", f : Aviary) =>
            showOverlay(overlayScrollX(
                Decree.all.%(d => f.decree(d).any)./(d =>
                    Div(d.name.hl) ~
                    f.decree(d).get./{ d => OnClick(d, Div(d.img, xstyles.info, xstyles.xx, xstyles.chm, xstyles.chp, styles.inline, styles.margined)) }.merge
                ).merge
            ), onClick)

        case ("view-retinue", f : Expedition) =>
            showOverlay(overlayScrollX(
                Retinue.all.%(d => f.retinue(d).any || f.complete(d).any)./(d =>
                    Div(d.elem) ~
                    (f.complete(d).get ++ f.retinue(d).get)./{ d => OnClick(d, Div(d.img, xstyles.info, xstyles.xx, xstyles.chm, xstyles.chp, styles.inline, styles.margined)) }.merge
                ).merge
            ), onClick)

        case ("view-lost-souls", f : Fanatic) =>
            showOverlay(overlayScrollX(
                Div("Lost Souls".hl ~ f.lost.some./(l => SpacedDash ~ FoxRabbitMouse./~(s => f.lost.count(_.suit == s).use(n => (n > 0).?(n.hlb ~ " " ~ s.elem))).join(", "))) ~
                f.lost./{ d => OnClick(d, Div(d.img, xstyles.info, xstyles.xx, xstyles.chm, xstyles.chp, styles.inline, styles.margined)) }.merge
            ), onClick)

        case ("view-leaders", f : Aviary) =>
            def lc(l : Leader) = convertActions(Some(f), $(InfoLeaderAction(f, l)), null)./(_.option).merge
            showOverlay(overlayScrollX(
                f.leader./("Leader".hl.div ~ lc(_)).|(Empty) ~
                f.contenders.some./(" ".pre.div ~ "Available".hl.div ~ _./(lc).merge).|(Empty) ~
                f.retired.some./(" ".pre.div ~ "Deposed".hl.div ~ _./(lc).merge).|(Empty)
            ), onClick)

        case "view-items" =>
            val craftable = $(Bag, Boots, Crossbow, Sword, Teapot, Coins, Bag, Boots, Hammer, Sword, Teapot, Coins)
            var available = game.uncrafted

            var uncrafted : $[Elem] = $

            craftable.foreach { c =>
                if (available.has(c)) {
                    available :-= c
                    uncrafted :+= Image(c.imgid, styles.iii)
                }
                else
                    uncrafted :+= Image(c.imgid + "-empty", styles.iii)
            }

            val items = (uncrafted.take(6) ~ Break ~ uncrafted.drop(6)).div(styles.margined) ~
                game.options.has(DarkDeck).?(Break ~ "Dark Deck shared supply".hl.div ~ DarkDeckExpansion.supply./(c => Image(c.imgid + game.uncrafted.has(c).not.??("-empty"), styles.iii)).merge.div(styles.margined)).|(Empty)

            val ruins = game.ruins.values./~(_.items).$.sortBy(i => Item.order.indexOf(i))

            showOverlay(overlayScrollX("Craftable Items".hl.div ~ items ~ ruins.some./(Break ~ "In Ruins".hl.div ~ _./(i => Image(i.imgid, styles.iii)).merge).|(Empty)), onClick)

        case (f : Faction, h : Hireling) =>
            onHirelingStatus(h, false)

        case (f : Faction, e : Effect) =>
            val s = f.stuck.collect {
                case d @ CraftEffectCard(_, _, _, ee) if ee == e => d
            }

            if (s.any)
                onClick(s(0))
            else
                println("no info for effect " + e)

        case FaithfulRetainer =>
            showOverlay(overlayFitX(Image("artwork:" + "faithful-retainer", xstyles.artwork)), onClick)

        case d : DeckCard if Deck.art(d.id) != d.id =>
            // a card drawn with another deck's art (Capitalists' Sappers, the Frankendeck's and Dark Deck's ambushes and dominances)
            showOverlay(overlayFitX(Image(Deck.art(d.id), xstyles.artwork)), onClick)

        case d : DeckCard =>
            if (resources.images.hasSource("artwork:" + d.id))
                showOverlay(overlayFitX(Image("artwork:" + d.id, xstyles.artwork)), onClick)
            else
                showOverlay(overlayFitX(Image(d.id, xstyles.artwork)), onClick)

        case s : EdictAAA =>
            showOverlay(overlayFitX(Image(s.id, xstyles.artwork)), onClick)

        case s : Spell =>
            showOverlay(overlayFitX(Image("xc-spell-" + s.name, xstyles.artwork)), onClick)

        case q : Quest =>
            showOverlay(overlayFitX(Image("artwork:" + q.id, xstyles.artwork)), onClick)

        case l : Leader =>
            showOverlay(overlayFitX(Image("ed-" + l.name, xstyles.artwork)), onClick)

        case c : Character =>
            showOverlay(overlayFitX(Image("vb-char-" + c.name, xstyles.artwork)), onClick)

        case Nil =>
            overlayPane.invis()
            overlayPane.clear()

        // a card tapped in the log (the log line's action number is dropped by the runner)
        case List(x) => onClick(x)

        case x =>
            println("unknown onClick: " + x)
    }

    def gameStatus(container : Container) {
        val hor = container.node.clientWidth > container.node.clientHeight * 3 + 1

        val quests = game.quests.any.?((game.quests.take(3)./(q => Image("quest-" + q.suit.name, styles.token) ~ " " ~ q.elem).join(Break).div(hor.not.?(styles.centerquest))).pointer.onClick.param("view-quests"))

        // Homeland Lilypad Diaspora: Frog cards have their own back, so a Frog card on top of the shared deck shows
        val diaspora = factions.of[InvasiveEEE].%(game.states.contains).starting
        val frogOnTop = diaspora.any && game.deck.get.headOption.exists(Deck.frogEEE.has)

        val pond = diaspora./(f => Hint("Pond\n" + f.pond.num + " " + Frog.name + " cards",
            (f.pond.num.formatted("%2d").hl.styled(styles.doubleFigures) ~ Image(f.pond.any.?("pile-frog").|("pile-empty"), styles.pile)).&.pointer.onClick.param("view-frog-deck", f)))

        val discard =
            (
                (game.deck.num.formatted("%2d").hl.styled(styles.doubleFigures) ~ Image(frogOnTop.?("deck-frog-hl").|("deck"), styles.pile)).pointer.onClick.param("view-deck") ~
                Gap ~
                (game.pile.num.formatted("%2d").hl.styled(styles.doubleFigures) ~ Image("pile-" + game.pile.any.?(game.pile.last.suit).|("empty"), styles.pile)).pointer.onClick.param("view-discard") ~
                pond.filter(_ => hor.not)./(Gap ~ _)
            ).div(xlo.flexhcenter)(hor.?(styles.verdeck))

        val dominances = game.dominances./(d => Image(d.id, styles.dominance)).merge.pointer.onClick.param("view-dominances")

        val craftable = $(Bag, Boots, Crossbow, Sword, Teapot, Coins, Bag, Boots, Hammer, Sword, Teapot, Coins)
        var available = game.uncrafted

        var uncrafted : $[Elem] = $

        craftable.foreach { c =>
            if (available.has(c)) {
                available :-= c
                uncrafted :+= Image(c.imgid, styles.ii)
            }
            else
                uncrafted :+= Image(c.imgid + "-empty", styles.ii)
        }

        val items = (uncrafted.take(6).merge.div(xlo.flexhcenter)(xlo.flexnowrap) ~ uncrafted.drop(6).merge.div(xlo.flexhcenter)(xlo.flexnowrap)).div(xlo.pointer).onClick.param("view-items")

        // The Dark Deck's shared supply, beside the item tracker (it has no slots there)
        val darkItems = game.options.has(DarkDeck).?(DarkDeckExpansion.supply./(c => Image(c.imgid + game.uncrafted.has(c).not.??("-empty"), styles.ii)).merge.div(xlo.flexhcenter)(xlo.flexnowrap).div(xlo.pointer).onClick.param("view-items"))

        // The items are on the item tracker when the board trackers are shown, the piles and dominances on the map with Card Piles on the map
        val s = $(showTrackers.not.?(items), darkItems, quests, pilesOnMap.not.?(discard), pond.filter(_ => hor && pilesOnMap.not)./(_.div(xlo.flexhcenter)), pilesOnMap.not.?(dominances)).flatten.but(Empty)./(_.div(styles.skipline)).merge

        container.replace((s.div(xlo.flexhcenter)(styles.gstatus)), resources, onClick)
    }

    // The game status pane (items, quests, piles, dominances) is left out of the layout when it would be empty
    def gameStatusShown = showTrackers.not || pilesOnMap.not || game.quests.any

    var laidOutGameStatus : |[Boolean] = None

    def updateStatus() {
        if (laidOutGameStatus.any && laidOutGameStatus != |(gameStatusShown)) {
            laidOutGameStatus = |(gameStatusShown)
            resize()
            return
        }

        laidOutGameStatus = |(gameStatusShown)

        0.until(arity).foreach { n =>
            if (game.ordering.contains(n))
                factionStatus(game.ordering(n), statusBitmaps(n))
            else
            if (game.seating.any)
                statusBitmaps(n).replace(Div(Div(resources.getName(game.seating(n))./(hrf.Champion.mark(_, _.hh)).|(game.seating(n).name.hh)), styles.smallname, xlo.pointer).div(xstyles.fillHeight).pointer.onClick.param(game.seating(n)), resources, {
                    case f : Faction if boardImage(f).any => onFactionStatus(f, false)
                    case _ =>
                })
            else
                statusBitmaps(n).replace(Div(Div(""), styles.smallname, xlo.pointer), resources)
        }

        gameStatus(statusGame)

        if (overlayPane.visible)
            overlayPane.vis()
        else
            overlayPane.invis()

        if (settingsPane.visible)
            settingsPane.vis()
        else
            settingsPane.invis()

        drawMap()
    }

    var highlight : |[UserAction] = None

    val zoom = 0.72

    // In full screen the map keeps the height it had in the window, and the room it gains goes to the other panes
    // (2026-10-14): the browser's height before full screen is remembered per screen width, or taken as 90%
    var mapMaxHeight : Int = Int.MaxValue

    def fullScreen = dom.document.fullscreenElement != null || (dom.window.innerHeight >= dom.window.screen.height && dom.window.innerWidth >= dom.window.screen.width)

    override def resize() {
        val width = dom.window.innerWidth.~
        val height = dom.window.innerHeight.~
        val key = settingsKey + ".windowed-height." + width

        mapMaxHeight = Int.MaxValue

        try {
            if (fullScreen.not)
                Local.set(key, height.toString)
            else
            if (width > height)
                mapMaxHeight = Local.get(key, "").toIntOption.filter(_ < height).|((height * 0.9).round.toInt)
        }
        catch { case e : Throwable => }

        super.resize()
    }

    def layoutsFor(mapMaxHeight : Int) = $(Layout("base", $(
                BasicPane("status", 12.2+0.8+0.8-0.8-0.8, 16.4, Priorities(top = 2, right = 2, maxXscale = 1.8, maxYscale = 1.4)),
                BasicPane("status-game-a", 10.5+0.5, 10, Priorities(grow = -1, maxXscale = 1.8, maxYscale = 2.4)),
                BasicPane("status-game-b", 35, 4.4, Priorities(top = 1, grow = -1, maxXscale = 3.0, maxYscale = 3.2)),
                BasicPane("log-a", 30, 10*4/4, Priorities(grow = 1, bottom = 1, top = -1, right = 1)),
                BasicPane("log-b", 20, 22*4/4, Priorities(grow = 1, bottom = 1, top = -1, right = 1)),
                BasicPane("map-small", 60*0.82*2*2, 55*0.82*2*2, Priorities(top = 3, left = 1, grow = -1, maxXscale = 1.2, maxYscale = 1.2)),
                BasicPane("action-a", 48, 22+2-1, Priorities(bottom = 2, right = 2, grow = 2)),
                BasicPane("action-b", 41, 38, Priorities(bottom = 2, right = 2, grow = 1, maxXscale = 1.2))
            )
            ./(p => p.copy(kX = p.kX * zoom, kY = p.kY * zoom))
        )
    )./~(l =>
        l.copy(name = l.name + "-fulldim", panes = l.panes./{
            case p : BasicPane if p.name == "map-small" => FullDimPane(p.name, p.kX, p.kY, p.pr, mapMaxHeight)
            case p => p
        }, boost = 1.1) ::
        l.copy(name = l.name + "-plus20", panes = l.panes./{
            case p : BasicPane if p.name == "map-small" => BasicPane(p.name, p.kX * 1.2, p.kY * 1.2, p.pr)
            case p => p
        }, boost = 1.04) ::
        l.copy(name = l.name + "-minus20", panes = l.panes./{
            case p : BasicPane if p.name == "map-small" => BasicPane(p.name, p.kX * 0.8, p.kY * 0.8, p.pr)
            case p => p
        }, boost = 0.88) ::
        l.copy(name = l.name + "-normal")
    )./~(l =>
        l.copy(name = l.name + "-verdouble", boost = l.boost * 0.99, panes = l.panes./~{
            case p : BasicPane if p.name == "status" => Some(p.copy(name = "status-verdouble", kY = p.kY * ((arity + 1) / 2), kX = p.kX * 2))
            case p : BasicPane if p.name.startsWith("status-game") && arity % 2 == 1 => None
            case p => Some(p)
        }) ::
        l.copy(name = l.name + "-hordouble", boost = l.boost * 0.99, panes = l.panes./~{
            case p : BasicPane if p.name == "status" => Some(p.copy(name = "status-hordouble", kX = p.kX * ((arity + 1) / 2), kY = p.kY * 2))
            case p : BasicPane if p.name.startsWith("status-game") && arity % 2 == 1 => None
            case p => Some(p)
        }) ::
        l.copy(name = l.name + "-horizontal", boost = l.boost * 1.02, panes = l.panes./{
            case p : BasicPane if p.name == "status" => p.copy(name = "status-horizontal", kX = p.kX * arity)
            case p => p
        }) ::
        l.copy(name = l.name + "-vertical", panes = l.panes./{
            case p : BasicPane if p.name == "status" => p.copy(name = "status-vertical", kY = p.kY * arity)
            case p => p
        })
    )./~(l =>
        l.copy(name = l.name + "-actionA", panes = l.panes./~{
            case p : BasicPane if p.name == "action-a" => Some(p.copy(name = "action"))
            case p : BasicPane if p.name == "action-b" => None
            case p => Some(p)
        }) ::
        l.copy(name = l.name + "-actionB", panes = l.panes./~{
            case p : BasicPane if p.name == "action-a" => None
            case p : BasicPane if p.name == "action-b" => Some(p.copy(name = "action"))
            case p => Some(p)
        }) ::
        $
    )./~(l =>
        l.copy(name = l.name + "-logA", panes = l.panes./~{
            case p : BasicPane if p.name == "log-a" => Some(p.copy(name = "log"))
            case p : BasicPane if p.name == "log-b" => None
            case p => Some(p)
        }) ::
        l.copy(name = l.name + "-logB", panes = l.panes./~{
            case p : BasicPane if p.name == "log-a" => None
            case p : BasicPane if p.name == "log-b" => Some(p.copy(name = "log"))
            case p => Some(p)
        }) ::
        $
    )./~(l =>
        l.copy(name = l.name + "-gameStatusA", panes = l.panes./~{
            case p : BasicPane if p.name == "status-game-a" => Some(p.copy(name = "status-game"))
            case p : BasicPane if p.name == "status-game-b" => None
            case p => Some(p)
        }) ::
        l.copy(name = l.name + "-gameStatusB", boost = l.boost * 1.001, panes = l.panes./~{
            case p : BasicPane if p.name == "status-game-a" => None
            case p : BasicPane if p.name == "status-game-b" => Some(p.copy(name = "status-game"))
            case p => Some(p)
        }) ::
        $
    )

    def layouter = layouters.getOrElseUpdate((mapMaxHeight, gameStatusShown), {
        val layouts = layoutsFor(mapMaxHeight)

        if (gameStatusShown)
            Layouter(layouts.%(l => hrf.HRF.param("layout").none || hrf.HRF.param("layout").get == l.name), processLayout)
        else
            Layouter(layouts.%(_.name.endsWith("-gameStatusA"))./(l => l.copy(panes = l.panes.%(_.name != "status-game"))).%(l => hrf.HRF.param("layout").none || hrf.HRF.param("layout").get == l.name), (ff : $[Fit]) => processLayout(ff).%(_.name != "status-game"))
    })

    val layouters = mutable.Map[(Int, Boolean), Layouter]()

    val processLayout : $[Fit] => $[Fit] = _./~{
        case f if f.name == "map-small" => $(f, f.copy(name = "overlay"))
        case f if f.name == "action" => $(f, f.copy(name = "undo"), f.copy(name = "settings"))
        case f if f.name == "status-horizontal" => 1.to(arity)./(n => f.copy(name = "status-" + n, x = f.x + ((n - 1) * f.width  / arity.toDouble).round.toInt, width  = (n * f.width  / arity.toDouble).round.toInt - ((n - 1) * f.width  / arity.toDouble).round.toInt))
        case f if f.name == "status-vertical"   => 1.to(arity)./(n => f.copy(name = "status-" + n, y = f.y + ((n - 1) * f.height / arity.toDouble).round.toInt, height = (n * f.height / arity.toDouble).round.toInt - ((n - 1) * f.height / arity.toDouble).round.toInt))
        case f if f.name == "status-hordouble" =>
            val c = ((arity + 1) / 2)
            1.to(c * 2)./(n => f.copy(name = "status-" + (n > arity).?("game").|(n.toString),
                x = f.x + (((n - 1) % c) * f.width / c.toDouble).round.toInt,
                width = (n * f.width / c.toDouble).round.toInt - ((n - 1) * f.width / c.toDouble).round.toInt,
                y = f.y + (n - 1) / c * (f.height / 2),
                height = (n > c).?(f.height - f.height / 2).|(f.height / 2))
            )
        case f if f.name == "status-verdouble" =>
            val c = ((arity + 1) / 2)
            1.to(c * 2)./(n => f.copy(name = "status-" + (n > arity).?("game").|((((n - 1) % c) * 2 + (n - 1) / c + 1).toString),
                y = f.y + (((n - 1) % c) * f.height / c.toDouble).round.toInt,
                height = (n * f.height / c.toDouble).round.toInt - ((n - 1) * f.height / c.toDouble).round.toInt,
                x = f.x + (n - 1) / c * (f.width / 2),
                width = (n > c).?(f.width - f.width / 2).|(f.width / 2))
            )
        case f => $(f)
    }

    val settingsKey = Meta.settingsKey

    def layoutKey = "v" + 2 + "." + gameStatusShown.not.??("no-game-status.") + (mapMaxHeight < Int.MaxValue).??("map-" + mapMaxHeight + ".") + "arity-" + arity

    override def info(self : |[Player], aa : $[UserAction]) = {
        val ii = currentGame.info($, self, aa)
        ii.any.??($(ZOption(Empty, Break)) ++ convertActions(self.of[Faction], ii)) ++
            (currentGame.isOver && hrf.HRF.flag("replay").not).$(
                ZBasic(Break ~ Break ~ Break, "Save Replay As File".hh, () => {
                    showOverlay(overlayScrollX("Saving Replay...".hl.div).onClick, null)

                    callbacks.saveReplay {
                        overlayPane.invis()
                        overlayPane.clear()
                    }
                }).copy(clear = false)
            ) ++
            // A few dozen KB, small enough for Discord, opened on this site (Quine.saveSmall)
            (currentGame.isOver && hrf.HRF.flag("replay").not && hrf.HRF.offline.not).$(
                ZBasic(Break, "Save Small Replay File".hh, () => {
                    showOverlay(overlayScrollX("Saving Replay...".hl.div).onClick, null)

                    callbacks.saveSmallReplay {
                        overlayPane.invis()
                        overlayPane.clear()
                    }
                }).copy(clear = false)
            ) ++
            (hrf.HRF.param("lobby").none && hrf.HRF.offline.not).$(
                ZBasic(Break ~ Break ~ Break, "Save Game Online".hh, () => {
                    showOverlay(overlayScrollX("Save Game Online".hlb(xstyles.larger125) ~
                        ("Save".hlb).div.div(xstyles.choice)(xstyles.xx)(xstyles.chm)(xstyles.chp)(xstyles.thu)(xlo.fullwidth)(xstyles.width60ex).pointer.onClick.param("***") ~
                        ("Save and replace bots with humans".hh).div.div(xstyles.choice)(xstyles.xx)(xstyles.chm)(xstyles.chp)(xstyles.thu)(xlo.fullwidth)(xstyles.width60ex).pointer.onClick.param("///") ~
                        ("Save as a single-player multi-handed game".hh).div.div(xstyles.choice)(xstyles.xx)(xstyles.chm)(xstyles.chp)(xstyles.thu)(xlo.fullwidth)(xstyles.width60ex).pointer.onClick.param("###") ~
                        ("Cancel".txt).div.div(xstyles.choice)(xstyles.xx)(xstyles.chm)(xstyles.chp)(xstyles.thu)(xlo.fullwidth)(xstyles.width60ex).pointer.onClick.param("???")
                    ).onClick, {
                        case "***" => callbacks.saveReplayOnline(false, false) { url => onClick(Nil) }
                        case "///" => callbacks.saveReplayOnline(true , false) { url => onClick(Nil) }
                        case "###" => callbacks.saveReplayOnline(true , true ) { url => onClick(Nil) }
                        case _ => onClick(Nil)
                    })
                }).copy(clear = false)
            ) ++
            $(ZBasic(Break ~ Break, "Notifications".spn, () => { onClick("notifications", self) }).copy(clear = false)).%(_ => self.any || game.isOver) ++
            $(ZBasic(Break ~ Break, "Map Rules".spn, () => { onClick("view-map-rules") }).copy(clear = false)).%(_ => game.board == DeepWoodsBoard || game.board == WastelandsBoard) ++
            $(ZBasic(Break ~ Break, "Hirelings".spn, () => { onClick("view-hirelings") }).copy(clear = false)).%(_ => game.hirelings.but(InfectedHorde).but(TrapLayer).but(LegendBeast).but(GuanoMess).any || game.unhired.any) ++
            $(ZBasic(Break ~ Break, "Interface".spn, () => { callbacks.editSettings { updateStatus() } }).copy(clear = false)) ++
            $(ZBasic(Break ~ Break, "Notes".spn, () => { callbacks.notes() }).copy(clear = false)).%(_ => callbacks.canNotes) ++
            $(ZBasic(Break ~ Break, "Report a Bug".spn, () => { callbacks.reportBug() }).copy(clear = false)).%(_ => callbacks.canReportBug) ++
            $(ZBasic(Break ~ Break, "Main Menu".spn, () => { callbacks.returnToTitle() }).copy(clear = false)).%(_ => callbacks.canReturnToTitle) ++
            $(ZBasic(Break ~ Break, "My Online Games".spn, () => { callbacks.myGames() }).copy(clear = false)).%(_ => callbacks.canMyGames) ++
            // "Resign", last: ends an online game for everyone, the player losing (Callbacks.resign; 2026-12-11)
            $(ZBasic(Break ~ Break, "Resign".spn, () => { callbacks.resign(currentGame) }).copy(clear = false)).%(_ => callbacks.canResign)
    }

    override def preinfo(self : |[Player], aa : $[UserAction]) = {
        val ii = currentGame.preinfo($, self, aa)
        ii.any.??(convertActions(self, ii))
    }

    var seen : $[Notification] = $

    // How many notifications this browser has seen in an online game is kept in its storage, so opening the game again
    // shows only those that came since, not every notification of the game (2026-10-31); they are only added to,
    // newest first, so the oldest seenBefore of them were seen before the page was opened
    def seenKey = hrf.HRF.lobby.%(_ => hrf.HRF.replay.not)./(settingsKey + ".notifications-seen." + _)

    var seenBefore = seenKey./~(k => try { Local.get(k, "").toIntOption } catch { case e : Throwable => None }).|(0)

    def saveSeen() {
        seenKey.foreach { k =>
            try { Local.set(k, game.notifications.num.toString) } catch { case e : Throwable => }
        }
    }

    override def showNotifications(self : $[F]) : Unit = {
        val newer = game.notifications
        val older = seen ++ newer.takeRight(seenBefore)

        val display = newer.diff(older).%(_.factions.intersect(self ++ self./(fix)).any)./~(n => convertActions(self.single, n.infos)).some./~(_ :+ ZOption(Empty, Break))

        if (display.none)
            return

        overlayPane.vis()

        overlayPane.attach.clear()

        val ol = overlayPane.attach.appendContainer(overlayScrollX(Content), resources, onClick)

        val asker = new NewAsker(ol, resources.images.get)

        asker.zask(display)(resources)
    }

    def fix(f : Player) = f @@ {
        case f : PlayerN => game.ptf.get(f).|(f)
        case f => f
    }

    override def wait(self : $[Player], factions : $[Player], message : Elem) {
        val was = lastWaiting
        val outlined = mapChoices.any

        tapFollow = None
        tapMarked = None

        lastThen = null
        lastActions = $
        lastActionsOffset = 0
        lastActionsChosen = None
        lastWaiting = factions

        if (was != lastWaiting)
            sayCurrentActions(false)

        // In pass and play, every human player on the device is self, so notifications wait for each one's own turn
        showNotifications(passing.?($[F]()).|(self))

        super.wait(self./(fix), factions./(fix), message)

        // the outlines of the last choices go
        if (outlined)
            drawMap()
    }

    override val allSwitches = $(
        UseAutoAssignHits,
        AutoSkipAmbushIfNone,
        SkipAmbushSuit(Fox),
        SkipAmbushSuit(Rabbit),
        SkipAmbushSuit(Mouse),
        SkipAmbushSuit(Frog),
        SkipFieldHospitalsCount(1),
        SkipFieldHospitalsSuit(Fox),
        SkipFieldHospitalsSuit(Rabbit),
        SkipFieldHospitalsSuit(Mouse),
        UsePartisansSuit(Fox),
        UsePartisansSuit(Rabbit),
        UsePartisansSuit(Mouse),
        SkipPartisansSuit(Fox),
        SkipPartisansSuit(Rabbit),
        SkipPartisansSuit(Mouse)
    ) ++
    Meta.factions./~{
        case f : Hero => HeroExpansion.characters(options)./(c => PickFactionIfAvailable(FactionCharacterChoice(f, c)))
        case f => $(PickFactionIfAvailable(FactionChoice(f)))
    }

    override def switchesFor(f : Player) : $[hrf.meta.GameOption] =
        f.as[PlayerN]./~(f => allSwitches.%{
            case _ if "autopick" != "meaningless" => false
            case PickFactionIfAvailable(p) if game.ptf.contains(f) => false
            case PickFactionIfAvailable(p) if game.playChoices.has(p) => true
            case _ => false
        }) ++
        fix(f).as[Faction]./~(f => allSwitches.%{
            case PickFactionIfAvailable(s) => false
            case _ if game.states.contains(f).not => false
            // Only where the game's setup leaves it to the players (2026-11-12): elsewhere they change nothing
            // nor in a Live Game, where everyone is there to answer and their Interface settings apply (Discord root-feedback, 2026-12-03)
            case AutoSkipAmbushIfNone => options.has(BluffMode).not && options.has(LiveGameMode).not && game.autoSkipAmbush.not
            case UseAutoAssignHits => options.has(LiveGameMode).not && game.autoAssignHits.not && game.autoHits.not
            case _ if callbacks.settings.has(NoOutOfTurn) => false
            // a skip set beforehand doesn't pause the game, which shows the player held an ambush: none in Bluff Mode or a Live Game (2026-11-23)
            case SkipAmbushSuit(_) if options.has(BluffMode) || options.has(LiveGameMode) => false
            // frog clearings come only with a frog faction (asked for on 2026-11-23, Tournament 1)
            case SkipAmbushSuit(Frog) if factions.of[CommonInvasive].none => false
            case SkipAmbushSuit(_) if f.hand.none => false
            case SkipAmbushSuit(s) if callbacks.settings.has(BasicOutOfTurn) && (f.hand.has(Ambush(Bird)) || f.hand.has(Ambush(s))) => false
            case SkipAmbushSuit(s) if f.is[Hero] => f.as[Hero]./~(_.region.as[Clearing]).?(_.cost.matched(s))
            case SkipAmbushSuit(_) => true
            case SkipFieldHospitalsCount(_) if f.is[Feline].not => false
            case SkipFieldHospitalsCount(_) if f.hand.none => false
            case SkipFieldHospitalsCount(_) => true
            case SkipFieldHospitalsSuit(_) if f.is[Feline].not => false
            case SkipFieldHospitalsSuit(_) if f.hand.none => false
            case SkipFieldHospitalsSuit(s) if callbacks.settings.has(BasicOutOfTurn) && f.hand.exists(_.matches(s)) => false
            case SkipFieldHospitalsSuit(_) => true
            case UsePartisansSuit(s) if callbacks.settings.has(BasicOutOfTurn) && f.hand.exists(_.matches(s).not) => false
            case SkipPartisansSuit(s) => f.has(Partisans(s))
            case UsePartisansSuit(s) => f.has(Partisans(s))
        })

    def isEnabled(f : Faction, s : hrf.meta.GameOption) = callbacks.switches.getSwitches.has(     Meta.writeFaction(f) + " "  + Meta.writeOption(s))
    def isEnabled(f : PlayerN, s : hrf.meta.GameOption) = callbacks.switches.getSwitches.has(MetaAdset.writeFaction(f) + " "  + MetaAdset.writeOption(s))

    override def switchesOn(f : Player) : $[hrf.meta.GameOption] =
        fix(f).as[Faction]./~(f => allSwitches.%(isEnabled(f, _))) ++
             f.as[PlayerN]./~(f => allSwitches.%(isEnabled(f, _)))

    override def enableSwitch(f : Player, s : hrf.meta.GameOption) {
        s @@ {
            case UsePartisansSuit(s) => disableSwitch(f, SkipPartisansSuit(s))
            case SkipPartisansSuit(s) => disableSwitch(f, UsePartisansSuit(s))
            case PickFactionIfAvailable(p) => f.as[PlayerN].foreach { f =>
                switchesFor(f).but(s).of[PickFactionIfAvailable].%(isEnabled(f, _)).foreach(disableSwitch(f, _))
            }
            case _ =>
        }

        fix(f).as[Faction].foreach(f => callbacks.switches.enableSwitch(     Meta.writeFaction(f) + " "  + Meta.writeOption(s)))
             f.as[PlayerN].foreach(f => callbacks.switches.enableSwitch(MetaAdset.writeFaction(f) + " "  + MetaAdset.writeOption(s)))
    }

    override def disableSwitch(f : Player, s : hrf.meta.GameOption) {
        fix(f).as[Faction].foreach(f => callbacks.switches.disableSwitch(     Meta.writeFaction(f) + " "  + Meta.writeOption(s)))
             f.as[PlayerN].foreach(f => callbacks.switches.disableSwitch(MetaAdset.writeFaction(f) + " "  + MetaAdset.writeOption(s)))
    }

    override def shadowAsk(faction : Player, actions : $[UserAction]) : |[UserAction] =
        fix(faction).as[Faction]./~(shadowCheck(_, actions)) ||
        fix(faction).as[PlayerN]./~(shadowCheck(_, actions))

    def shadowCheck(f : PlayerN, actions : $[UserAction]) : |[UserAction] = {
        lazy val expand = actions./~{
            case a : HalfExplode => a.expand(None)
            case _ : Info => $
            case _ : Hidden => $
            case a => $(a)
        }./~{
            case _ : Info => None
            case _ : Hidden => None
            case a => Some(a)
        }

        val test = hrf.HRF.flag("async-test")

        val r = random() / test.?(8).|(1)

        if (r < 0.20)
            expand./(_.unwrap).of[SelectFactionAction].%(a => isEnabled(f, PickFactionIfAvailable(a.f))).foreach { a =>
                if (test) alog("auto select faction".hl, 0, _ => {})

                return expand.%(_.unwrap == a).single
            }

        None
    }

    def shadowCheck(f : Faction, actions : $[UserAction]) : |[UserAction] = {
        if (game.turn <= 0)
            return None

        lazy val choice = actions./~{
            case _ : Info => None
            case _ : Hidden => None
            case a => Some(a)
        }

        lazy val expand = actions./~{
            case a : HalfExplode => a.expand(None)
            case _ : Info => $
            case _ : Hidden => $
            case a => $(a)
        }./~{
            case _ : Info => None
            case _ : Hidden => None
            case a => Some(a)
        }

        lazy val clearing = actions.of[HiddenClearing]./(_.clearing).single

        val test = hrf.HRF.flag("async-test")

        // The two in-game switches every player sees act at once: any client that is open takes the only choice
        if (actions.has(HiddenAmbush) && choice.num == 1 && isEnabled(f, AutoSkipAmbushIfNone) && options.has(BluffMode).not) {
            if (test) alog("auto skip ambush if none".hl, 0, _ => {})

            return Some(choice(0))
        }

        if (actions.has(HiddenAssignHits) && isEnabled(f, UseAutoAssignHits)) {
            if (test) alog("auto assign hits".hl, 0, _ => {})

            val variants = HitsVariants.distinct(expand.of[XXObjectsSelectedAction[Figure]])

            if (variants.num == 1)
                return Some(variants(0))
        }

        val r = random() / test.?(8).|(1)

        if (r < 0.02)
            if (actions.has(HiddenAmbush) && options.has(BluffMode).not && options.has(LiveGameMode).not && clearing.exists(c => c.suits.forall(s => isEnabled(f, SkipAmbushSuit(s))))) {
                if (test) alog("auto skip ambush".hl, 0, _ => {})

                return Some(choice.last)
            }

        if (r < 0.08)
            actions./(_.unwrap).of[FieldHospitalsIgnoreAction].%(a => a.c.suits.forall(s => isEnabled(f, SkipFieldHospitalsSuit(s)))).foreach { a =>
                if (test) alog("auto skip field hospitals".hl, 0, _ => {})

                return Some(a.wrap)
            }

        if (r < 0.08)
            actions./(_.unwrap).of[FieldHospitalsIgnoreAction].%(a => isEnabled(f, SkipFieldHospitalsCount(1)) && f.as[Feline].?(_.limbo(a.c).$.%(_.piece.is[Warrior]).num) <= 1).foreach { a =>
                if (test) alog("auto skip field hospitals".hl, 0, _ => {})

                return Some(a.wrap)
            }

        if (r < 0.08)
            actions./(_.unwrap).of[PartisansAction].%(a => isEnabled(f, UsePartisansSuit(a.s))).foreach { a =>
                if (test) alog("auto use partisans".hl, 0, _ => {})

                return Some(a)
            }

        if (r < 0.08)
            actions./(_.unwrap).of[PartisansAction].%(a => isEnabled(f, SkipPartisansSuit(a.s))).foreach { a =>
                if (test) alog("auto skip partisans".hl, 0, _ => {})

                expand.but(a).single.foreach { r =>
                    return Some(r)
                }
            }

        None
    }

    var lastActions : $[UserAction] = $
    var lastThen : UserAction => Unit = null
    var lastActionsOffset : Int = 0
    var lastActionsChosen : |[Int] = None
    var lastWaiting : $[Player] = $

    override def ask(faction : |[Player], actions0 : $[UserAction], then : UserAction => Unit) {
        // Movement: Classic shows the old list of every combination in place of the counter
        val actions = callbacks.settings.has(MoveClassic).?(actions0.%(a => a.is[MoveCounterPart].not || a.is[MoveExplodeAction])./~{ case e : MoveExplodeAction => e.all ; case a => $(a) }).|(actions0)

        val follow = tapFollow
        tapFollow = None
        tapMarked = None

        lastActions = actions
        lastThen = then
        lastActionsOffset = 0
        lastActionsChosen = None
        lastWaiting = $

        lazy val choice = actions./~{
            case _ : Info => None
            case _ : Hidden => None
            case a => Some(a)
        }

        lazy val expand = actions./~{
            case a : HalfExplode => a.expand(None)
            case _ => $
        }./~{
            case _ : Info => None
            case _ : Hidden => None
            case a => Some(a)
        }

        // The in-game switches (a player's choice for this game, honoured on every device) count as well as the settings
        lazy val asked = faction./(fix)./~(_.as[Faction])

        // With Bluff Mode every attacked player answers themselves, so the pause gives nothing away
        if (actions.has(HiddenAmbush) && choice.num == 1 && options.has(BluffMode).not && (callbacks.settings.has(AutoAmbush) || asked.exists(isEnabled(_, AutoSkipAmbushIfNone)))) {
            scalajs.js.timers.setTimeout(0) { then(choice(0)) }
            return
        }

        if (actions.has(HiddenAssignHits) && (callbacks.settings.has(AutoAssignHits) || asked.exists(isEnabled(_, UseAutoAssignHits)))) {
            val variants = HitsVariants.distinct(expand.of[XXObjectsSelectedAction[Figure]])

            if (variants.num == 1) {
                scalajs.js.timers.setTimeout(0) { then(variants(0)) }
                return
            }
        }

        if (game.turn < hrf.HRF.paramInt("fastsetup").|(0) && game.over.none) {
            val all = game.explode(actions, false, None)
            scalajs.js.timers.setTimeout(0) { then(all.shuffle(0)) }
            return
        }

        if (passing && game.over.none && faction./(fix).exists(f => passedTo.has(f).not)) {
            passTo(fix(faction.get), () => ask(faction, actions0, then))
            return
        }

        if (Speech.enabled)
            sayCurrentActions(false)

        showNotifications(faction.$)

        super.ask(faction, actions, then)

        // the clearings to tap, outlined
        drawMap()

        // a tap's choice opened this one: the choice about the same clearing, if it alone is
        // (or the one choice that names it and opens more, as "Move from" with one clearing left to move from)
        follow.foreach { c =>
            tapKeys.%(_._2.has(c))./(_._1).some.|(mapChoices.%(a => a.isSoft && ownClearings(a)._1.has(c))) match {
                // never the battle's target: it is confirmed on its button, even with one enemy (2026-12-09, asked for)
                case List(a : BattleConfirmAction) =>
                case List(a) => scalajs.js.timers.setTimeout(0) { if (lastActions.has(a)) takeFromMap(a, c) }
                case _ =>
            }
        }
    }

    // Pass and play: in a local game with several human players, the action pane (hand, choices, notifications)
    // is hidden behind a "Pass to <faction>" screen each time another of them is asked, until that player taps it
    def passing = callbacks.hotseat && callbacks.settings.has(NoPassScreen).not

    var passedTo : |[Player] = None

    def passTo(f : Player, reveal : () => Unit) {
        lastSelf = None
        lastActions = $
        lastThen = null

        overlayPane.invis()
        overlayPane.clear()

        preasker.zask($)(resources)
        asker.zask($(
            ZOption(Div("Pass to " ~ factionElem(f))(xlo.fullwidth), Div("Only this player should look. Their hand and choices stay hidden until they tap below.", ZBasic.info)(xlo.fullwidth)),
            ZBasic(Empty, "Show Hand and Choices".hlb, () => {
                passedTo = |(f)
                reveal()
            })
        ))(resources)
        postasker.zask($)(resources)
        hideSwitches()
    }

    override def updateHighlight(a : |[UserAction]) {
        if (callbacks.settings.has(HighlightClearings)) {
            highlight = a
            updateStatus()
        }
        else
            highlight = None
    }

    override def styleAction(faction : |[F], actions : $[UserAction], a : UserAction, unavailable : Boolean, view : |[Any]) : $[Style] =
        // The Move counter: "−", the count and "+" side by side, sized to their text (they were full-width, tall empty boxes on a phone)
        if (a.is[MoveCountAction] || a.is[MoveCountInfo])
            $(a.is[MoveCountInfo].?(xstyles.info).|(unavailable.?(xstyles.info).|(xstyles.choice)), xstyles.xx, xstyles.chp, xstyles.chm, styles.moveCount) ++
                unavailable.?(xstyles.unavailableText).$ ++
                (faction @@ {
                    case Some(f : Faction) => $(elem.borders.get(f))
                    case Some(f : PlayerN) => game.ptf.get(f)./(elem.borders.get).$
                    case _ => $()
                }) ++
                (unavailable.not && a.is[MoveCountAction]).$(xlo.pointer)
        else
        view @@ {
            case _ if unavailable.not => $()
            case Some(_ : QuasiItem) => $(styles.unquasi)
            case Some(_ : Figure) => $(styles.unquasi)
            case Some(_) => $(xstyles.unavailableCard)
            case _ => $(xstyles.unavailableText)
        } ++
        a @@ {
            case _ : Info => $(xstyles.info)
            case _ if unavailable => $(xstyles.info)
            case _ => $(xstyles.choice)
        } ++
        $(xstyles.xx, xstyles.chp, xstyles.chm) ++
        faction @@ {
            case Some(f : Faction) => $(elem.borders.get(f))
            case Some(f : PlayerN) => game.ptf.get(f)./(elem.borders.get).$
            case _ => $()
        } ++
        a @@ {
            case a : Selectable if a.selected => $(styles.selected)
            case _ => $()
        } ++
        view @@ {
            case Some(_ : Character)  => $(styles.inline, styles.charback) ++ a.selected.?(styles.selchar)
            case Some(_ : PlayChoice) => $(styles.inline, styles.charback) ++ a.selected.?(styles.selchar)
            case Some(_ : Figure)                    => $(styles.inline, styles.quasi) ++ a.selected.?(styles.selfigure)
            case Some(x : QuasiItem) if x.figure.any => $(styles.inline, styles.quasi) ++ a.selected.?(styles.selfigure)
            case Some(_ : QuasiItem)                 => $(styles.inline, styles.quasi) ++ a.selected.?(styles.selquasi)
            case Some(_) => $(styles.inline)
            case _ => $(xstyles.thu, xstyles.thumargin, xlo.fullwidth)
        } ++
        a @@ {
            case _ if unavailable => $()
            case _ : Extra[_] => $()
            case _ : Choice | _ : Cancel | _ : Back | _ : OnClickInfo => $(xlo.pointer)
            case _ => $()
        }

}
