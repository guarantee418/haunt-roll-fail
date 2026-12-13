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

package object elem {
    import hrf.elem._


    object styles extends BaseStyleMapping("nort") {
        import rules._

        val color = rules.color

        // Placeholder clan colors
        Bear --> color("#c08a52")
        Boar --> color("#8fbf4a")
        Goat --> color("#e3d28a")
        Raven --> color("#7f93e6")
        Snake --> color("#45b89f")
        Stag --> color("#e0b13a")
        Wolf --> color("#d9574a")
        Dragon --> color("#c0392b")
        Horse --> color("#b07d4f")
        Kraken --> color("#3fa7c9")
        Lynx --> color("#b9a07a")
        Ox --> color("#a0522d")
        Rat --> color("#8fa060")
        Squirrel --> color("#d98c3a")
        Lion --> color("#d9a62b")
        Eagle --> color("#e0b52c")

        Blue --> color(Blue.ink)
        Red --> color(Red.ink)
        Yellow --> color(Yellow.ink)
        Purple --> color(Purple.ink)
        Green --> color(Green.ink)
        Orange --> color(Orange.ink)

        Food --> color("#e04848")
        Wood --> color("#c98a4b")
        Lore --> color("#8fa8d6")

        object title extends CustomStyle()

        // The clan picker's grid
        object pickIcon extends CustomStyle(height("7ex"), display("block"), margin.left("auto"), margin.right("auto"))
        // Adset: the draft's clans, as in the clan picker's grid
        // The turn choices on one row (turnButton in nort/ui.scala), six to a row, or three to a row (two rows) when a sixth
        // of the pane is narrower than "Upgrade" (the clamp picks a third then, as its middle value is huge)
        object turnButton extends CustomStyle(display("inline-flex"), width("clamp(calc(16.666% - 1.6ex), calc((4.8em - 16.666%) * 10000), calc(33.333% - 1.6ex))"), justify.content("center"), align.items("center"), vertical.align("top"), box.sizing("content-box"), min.height("4ex"))
        object turnButtonText extends CustomStyle(text.align("center"), line.height("1.15"))
        // The buttons under the action pane (Interface, Report a Bug, Main Menu ...) side by side
        object menuRowButton extends CustomStyle(display("inline-flex"), width("calc(33.333% - 1.6ex)"), justify.content("center"), align.items("center"), vertical.align("top"))
        object draftTile extends CustomStyle(display("inline-flex"), vertical.align("top"))
        // The units counter of the figure picker (nort/figures.scala): "−", "3 of 5 units", "+" on one row
        object figureCount extends CustomStyle(display("inline-flex"), width("27%"), justify.content("center"), align.items("center"), vertical.align("middle"))
        object pickRandomBox extends CustomStyle(height("7ex"), display("flex"), align.items("center"), justify.content("center"))
        object pickRandom extends CustomStyle(font.size("300%"), line.height("1"))
        object menuIcon extends CustomStyle(height("2.4em"), vertical.align("middle"), margin.right("1ex"))
        object menuBoard extends CustomStyle(display("block"), width("60ex"), max.width("100%"), margin.left("auto"), margin.right("auto"))
        object menuWarchiefCard extends CustomStyle(display("block"), width("24ex"), max.width("60%"), margin.left("auto"), margin.right("auto"), margin.top("2ex"))
        object menuText extends CustomStyle(max.width("60ex"), margin.left("auto"), margin.right("auto"), margin.top("1ex"), text.align("center"))
        // The Tutorial's lessons: paragraphs, the notes about this site, and the tip above the choices in the practice game
        object tutorialText extends CustomStyle(max.width("60ex"), margin.left("auto"), margin.right("auto"), margin.top("1ex"), text.align("left"))
        object tutorialSite extends CustomStyle(SimpleCSSRule("border-left", "0.5ex solid #8fbf6f"), padding.left("1ex"))
        object tutorialTip extends CustomStyle(text.align("left"), SimpleCSSRule("border-left", "0.5ex solid #8fbf6f"))
        object menuCard extends CustomStyle(display("inline-block"), width("30%"), max.width("15ex"), margin("0.5ex"), vertical.align("top"))
        object card extends CustomStyle(display("inline-block"), width("22ex"), max.width("90%"), margin("0.3ex"))
        // At most a fifth of the action pane (--nort-hand-five, handFive in ui.scala), less each card's frame and margins (2.4ex), so five fit on a line
        object handCard extends CustomStyle(display("block"), SimpleCSSRule("-webkit-touch-callout", "none"), SimpleCSSRule("user-select", "none"), SimpleCSSRule("-webkit-user-select", "none"), width("var(--nort-hand-card, min(22ex, calc(var(--nort-hand-five, 100vw) - 2.4ex)))"))
        // Copies of the same card in hand, stacked (Card.handStack): each layer leaves room up and to the right for the copy behind
        object stackLayer extends CustomStyle(display("block"), width("fit-content"), position("relative"), padding.top("calc(0.1 * var(--nort-hand-card, min(22ex, calc(var(--nort-hand-five, 100vw) - 2.4ex))))"), padding.right("calc(0.1 * var(--nort-hand-card, min(22ex, calc(var(--nort-hand-five, 100vw) - 2.4ex))))"))
        // The copies behind: darker, with a light edge, so they don't blur into the card in front
        object stackBack extends CustomStyle(position("absolute"), top("0"), right("0"), filter("brightness(0.5)"), outline.color("#ffffffa0"), outline.style("solid"), outline.width("1px"), SimpleCSSRule("outline-offset", "-1px"))
        // The card in front casts a shadow up and to the right, onto the copies behind
        object stackFront extends CustomStyle(display("block"), width("fit-content"), position("relative"), filter("drop-shadow(0.25ex -0.25ex 0.4ex #000000e0)"))
        // How many copies, in the front card's bottom right corner (over the art, clear of the card's text at the top)
        object stackCount extends CustomStyle(position("absolute"), right("4%"), bottom("3%"), padding("0.1em 0.5em"), border.radius("0.8em"), background.color("#000000c8"), SimpleCSSRule("border", "2px solid #e8b84a"), color("#ffffff"), font.weight("bold"), font.size("calc(0.17 * var(--nort-hand-card, min(22ex, calc(var(--nort-hand-five, 100vw) - 2.4ex))))"), line.height("1.2"), SimpleCSSRule("pointer-events", "none"))
        // Training Fields Action cards: seven of them, so smaller than hand cards outside the ultrawide layout
        object drillCard extends CustomStyle(display("block"), width("var(--nort-hand-card, 12ex)"))
        // Raid cards are landscape: twice a hand card's width
        object raidHandCard extends CustomStyle(display("block"), width("calc(2 * var(--nort-hand-card, 22ex))"), max.width("100%"))
        // Icons in text; a number just before one stays on its line (GluesToNumber)
        object inlineIcon extends CustomStyle(height("1.4em"), vertical.align("middle")) with GluesToNumber
        // A player panel line of numbers and icons, kept on one row
        object panelLine extends CustomStyle(white.space("nowrap"))
        // The four card counts in a compact panel: a little smaller, so the row fits as the three resources do
        object cardLine extends CustomStyle(font.size("80%"))
        // The card icons without most of the clear space beside the tilted card
        object cardIcon extends CustomStyle(margin.left("-0.14em"), margin.right("-0.14em"))
        // The Stacked player panels: each icon above its number
        object stackedItem extends CustomStyle(display("inline-block"), text.align("center"), margin.left("0.4ex"), margin.right("0.4ex"))
        // The resources with the next harvest and the Winter costs under them, one column per resource (the panel's "ledger")
        object ledger extends CustomStyle(display("grid"), SimpleCSSRule("grid-template-columns", "auto auto auto auto auto"), SimpleCSSRule("align-items", "stretch"), SimpleCSSRule("justify-items", "stretch"), SimpleCSSRule("width", "max-content"), margin.left("auto"), margin.right("auto"), margin.bottom("0.3ex"), white.space("nowrap"), SimpleCSSRule("border-top", "1px solid rgba(255, 255, 255, 0.3)"), SimpleCSSRule("border-left", "1px solid rgba(255, 255, 255, 0.3)"))
        // Each cell draws its right and bottom grid lines, the table its top and left ones
        object ledgerCell extends CustomStyle(padding("0.1ex 0.3ex"), display("flex"), SimpleCSSRule("align-items", "center"), SimpleCSSRule("justify-content", "center"), SimpleCSSRule("border-right", "1px solid rgba(255, 255, 255, 0.3)"), SimpleCSSRule("border-bottom", "1px solid rgba(255, 255, 255, 0.3)"))
        // Compact panels: a little smaller, so the season icons' column fits beside the three resources (as cardLine does for the cards)
        object ledgerCompact extends CustomStyle(font.size("90%"))
        // The Lion Kingdom's ledger, with a column for its Faith (LionFaith)
        object ledgerFaith extends CustomStyle(SimpleCSSRule("grid-template-columns", "auto auto auto auto auto auto"))
        // The Dragon's sacrifice, which no column holds, on its own row under the harvest's; zero width with a full
        // minimum, so they wrap within the columns instead of widening them
        object ledgerMaybe extends CustomStyle(opacity("0.55"))
        // The warchief in the player panels: grayed out while it isn't on the map
        object onBoard extends CustomStyle(white.space("nowrap"))
        object offBoard extends CustomStyle(white.space("nowrap"), filter("grayscale(1)"), opacity("0.45"))
        // The same for rules text that wraps (Clan Fame upgrades, Military paths): nowrap ran it off a phone's screen
        object onBoardWrap extends CustomStyle()
        object offBoardWrap extends CustomStyle(filter("grayscale(1)"), opacity("0.45"))
        object ledgerGain extends CustomStyle(color("#7ccf62"))
        object ledgerLoss extends CustomStyle(color("#e5574a"))
        // Nothing in that column this harvest or winter
        object ledgerNone extends CustomStyle(opacity("0.35"))
        // The harvest row once this year's harvest is collected (trading, Winter): it only forecasts next year's
        object ledgerPast extends CustomStyle(filter("grayscale(1)"), opacity("0.45"))
        object buildIcon extends CustomStyle(height("2.6em"), vertical.align("middle"), margin.right("1ex"))
        // The end screen: the winners' clan cards, and warchief cards with the Warchiefs module
        object winnerCard extends CustomStyle(display("inline-block"), width("18ex"), margin("0.5ex"), vertical.align("top"))
        object winnerLine extends CustomStyle(font.size("120%"), margin.bottom("0.5ex"))
        // The end screen's fame table: a column of row names, then one per clan (fameCols<n>: n columns in all), the winners' gold
        object fameTable extends CustomStyle(display("grid"), SimpleCSSRule("width", "fit-content"), max.width("100%"), SimpleCSSRule("overflow-x", "auto"), margin("1ex auto"), white.space("nowrap"), SimpleCSSRule("border-top", "1px solid rgba(255, 255, 255, 0.3)"), SimpleCSSRule("border-left", "1px solid rgba(255, 255, 255, 0.3)"))
        object fameCols2 extends CustomStyle(SimpleCSSRule("grid-template-columns", "repeat(2, auto)"))
        object fameCols3 extends CustomStyle(SimpleCSSRule("grid-template-columns", "repeat(3, auto)"))
        object fameCols4 extends CustomStyle(SimpleCSSRule("grid-template-columns", "repeat(4, auto)"))
        object fameCols5 extends CustomStyle(SimpleCSSRule("grid-template-columns", "repeat(5, auto)"))
        object fameCols6 extends CustomStyle(SimpleCSSRule("grid-template-columns", "repeat(6, auto)"))
        object fameCols7 extends CustomStyle(SimpleCSSRule("grid-template-columns", "repeat(7, auto)"))
        object fameCell extends CustomStyle(padding("0.3ex 0.6ex"), display("flex"), SimpleCSSRule("align-items", "center"), SimpleCSSRule("justify-content", "center"), SimpleCSSRule("border-right", "1px solid rgba(255, 255, 255, 0.3)"), SimpleCSSRule("border-bottom", "1px solid rgba(255, 255, 255, 0.3)"))
        // The clan names wrap ("Dragon / Clan"), so four or more clans fit a phone's action pane; a winner's star above its name
        object fameHead extends CustomStyle(white.space("normal"), SimpleCSSRule("text-align", "center"), SimpleCSSRule("flex-direction", "column"))
        object fameStar extends CustomStyle(color("#ffc400"))
        object fameLabel extends CustomStyle(SimpleCSSRule("justify-content", "flex-start"))
        object fameWinner extends CustomStyle(SimpleCSSRule("background-color", "rgba(255, 196, 0, 0.22)"))
        object fameTotal extends CustomStyle(font.size("115%"), SimpleCSSRule("border-top", "2px solid rgba(255, 255, 255, 0.5)"))
        object loreCard extends CustomStyle(display("block"), width("36ex"), max.width("100%"), margin.left("auto"), margin.right("auto"))

        object zoomCard extends CustomStyle(height("100%"), width("100%"), objectFit("contain"))

        // The court strip keeps its cards at full height and scrolls sideways when they don't fit. The cards' height comes from
        // the pane (container query units), not a percentage, so their width isn't sized from the images' natural size
        object strip extends CustomStyle(height("100%"), overflow.x("auto"), overflow.y("hidden"), SimpleCSSRule("container-type", "size"))
        object stripRow extends CustomStyle(display("flex"), justify.content("safe center"), height("100%"), padding("0.5ex"), box.sizing("border-box"))
        object stripGroup extends CustomStyle(display("flex"), flex.direction("column"), flex.shrink("0"), height("100%"), margin.left("1ex"), margin.right("1ex"))
        object stripTitle extends CustomStyle(text.align("center"), white.space("nowrap"), margin.bottom("0.3ex"))
        object stripCards extends CustomStyle(display("flex"), justify.content("center"), align.items("center"), flex.grow("1"), min.height("0"))
        object stripCard extends CustomStyle(height("calc(100cqh - 1.2em - 1.6ex)"), max.height("100%"), width("auto"), flex.shrink("0"), margin.left("0.3ex"), margin.right("0.3ex"))
        // The fold tab on the court's left edge, and the folded one-line bar
        object stripTab extends CustomStyle(display("flex"), align.items("center"), justify.content("center"), flex.shrink("0"), width("2.2ex"), min.height("1.4em"), margin.right("0.5ex"), border.radius("0.5ex"), background.color("#ffffff1a"), color("#d8d8d8"), font.size("120%"))
        object stripFolded extends CustomStyle(display("flex"), align.items("stretch"), height("100%"), padding("0.15ex 0.5ex"), box.sizing("border-box"), overflow("hidden"))
        object stripFoldedText extends CustomStyle(display("flex"), align.items("center"), justify.content("center"), flex.grow("1"), white.space("nowrap"), overflow("hidden"))
        object stripFoldedSide extends CustomStyle(display("flex"), flex.direction("column"), align.items("center"), height("100%"), padding("0.5ex 0.15ex"), box.sizing("border-box"), overflow("hidden"))
        object stripFoldedSideText extends CustomStyle(display("flex"), align.items("center"), justify.content("flex-start"), align.content("center"), SimpleCSSRule("flex-wrap", "wrap"), font.size("85%"), flex.grow("1"), white.space("nowrap"), overflow("hidden"), SimpleCSSRule("writing-mode", "vertical-rl"), margin.top("0.5ex"))
        object stripFoldedSideItem extends CustomStyle(margin.top("0.6ex"), margin.bottom("0.6ex"))
        object stripFoldedItem extends CustomStyle(margin.left("1.2ex"), margin.right("1.2ex"))
        object stripEmpty extends CustomStyle(font.style("italic"))

        object fame extends CustomStyle(color("#e8b84a"))

        // The Winter line in the player panels opens the Winter chart
        object tappable extends CustomStyle(SimpleCSSRule("text-decoration", "underline dotted"), SimpleCSSRule("text-underline-offset", "0.3ex"))
        // The discard pile overlay, opened from the action pane
        object discardCards extends CustomStyle(display("flex"), SimpleCSSRule("flex-wrap", "wrap"), SimpleCSSRule("justify-content", "center"), SimpleCSSRule("gap", "1ex"), margin.top("1ex"), margin.bottom("1ex"))
        // The cards in the discard pile, active cards and Lore Tree overlays, all one size whatever their number (sized by the screen, not the overlay, which shrinks to fit them),
        // small enough that a pile of a dozen fits on the screen; tapping one shows it full screen
        object discardCard extends CustomStyle(width("min(17vh, 18vw)"), height("auto"))
        object winterChart extends CustomStyle(display("grid"), SimpleCSSRule("grid-template-columns", "auto auto auto"), SimpleCSSRule("column-gap", "1ex"), SimpleCSSRule("row-gap", "0.4ex"), SimpleCSSRule("width", "max-content"), max.width("100%"), margin.left("auto"), margin.right("auto"), margin.top("1ex"), margin.bottom("1ex"))
        object winterCell extends CustomStyle(padding("0.4ex 1.5ex"), text.align("left"))
        object winterHere extends CustomStyle(background.color("#3a3320"), outline.color("#e8b84a"), outline.style("solid"), outline.width("1px"))
        object creature extends CustomStyle(color("#c9a27a"), font.weight("bold"))
        // Dragon Clan's Sacrificial Pyre in its panel: the token with the units on its two circles (600x379 image)
        object pyre extends CustomStyle(position("relative"), display("inline-block"), vertical.align("middle"))
        object pyreSmall extends CustomStyle(height("1.6em"))
        object pyreLarge extends CustomStyle(height("40vh"), max.height("60vw"), margin.top("1ex"), margin.bottom("1ex"))
        object pyreImage extends CustomStyle(display("block"), height("100%"), width("auto"))
        object pyreSlot0 extends CustomStyle(position("absolute"), left("7.5%"), top("6.6%"), width("26.7%"), height("42.2%"))
        object pyreSlot1 extends CustomStyle(position("absolute"), left("8%"), top("52.8%"), width("26.7%"), height("42.2%"))
        object pyreEmpty extends CustomStyle(background.color("#000000c0"), border.radius("50%"))
        // Ox Clan's Ancestral Equipment tokens: in its panel (294x300 images, small enough for all seven in a row), and the overlay listing all seven
        object gearRow extends CustomStyle(white.space("nowrap"))
        object gearSmall extends CustomStyle(height("1.5em"), width("auto"), vertical.align("middle"), margin("0 0.05em"))
        object gearLarge extends CustomStyle(height("min(9vh, 14vw)"), width("auto"), display("block"))
        object gearTable extends CustomStyle(display("grid"), SimpleCSSRule("grid-template-columns", "auto auto auto"), SimpleCSSRule("column-gap", "1ex"), SimpleCSSRule("row-gap", "0.4ex"), SimpleCSSRule("align-items", "center"), SimpleCSSRule("width", "max-content"), max.width("100%"), margin.left("auto"), margin.right("auto"), margin.top("1ex"), margin.bottom("1ex"))
        object tideTable extends CustomStyle(display("grid"), SimpleCSSRule("grid-template-columns", "auto auto"), SimpleCSSRule("column-gap", "1ex"), SimpleCSSRule("row-gap", "0.4ex"), SimpleCSSRule("align-items", "center"), SimpleCSSRule("width", "max-content"), max.width("100%"), margin.left("auto"), margin.right("auto"), margin.top("1ex"), margin.bottom("1ex"))
        object gearCell extends CustomStyle(text.align("left"))
        // A unit hides the figure printed on the circle
        object pyreUnit extends CustomStyle(background.color("#000000"), border.radius("50%"))

        object tile extends CustomStyle(display("inline-block"), width("26ex"), max.width("90%"), vertical.align("middle"), margin("0.3ex"))
        // A tile with a rule of its own, tapped on the map (TileAbilities.view)
        object abilityTile extends CustomStyle(display("block"), width("30ex"), max.width("70vw"), margin.left("auto"), margin.right("auto"), margin.top("1ex"), margin.bottom("1ex"))
        object abilityText extends CustomStyle(max.width("50ex"), margin.left("auto"), margin.right("auto"), text.align("center"))
        // Adset: a seat's three map tiles, side by side during the draft
        object seatTile extends CustomStyle(display("inline-block"), width("14ex"), vertical.align("middle"), margin("0.3ex"))
        object rot0 extends CustomStyle()
        object rot1 extends CustomStyle(transform("rotate(90deg)"))
        object rot2 extends CustomStyle(transform("rotate(180deg)"))
        object rot3 extends CustomStyle(transform("rotate(270deg)"))
        def rotate(r : Int) = $(rot0, rot1, rot2, rot3)(r % 4)

        object group extends CustomStyle(margin.top("0.5ex"), margin.bottom("0.5ex"))
        object inline extends CustomStyle(display("inline-block"))
        object nomargin extends CustomStyle(margin("0"))
        object nopadding extends CustomStyle(padding("0"))
        object halfmargin extends CustomStyle(margin.left("0.2ex"), margin.right("0.2ex"), margin.top("0.2ex"), margin.bottom("0.2ex"))
        object selected extends CustomStyle(filter("brightness(1.1) saturate(1.1)"), outline.color("#ffffff"), outline.style("solid"), outline.width("0.3vmin"))

        object smallname extends CustomStyle(font.weight("bold"))

        object artwork extends CustomStyle(max.height("100%"), max.width("100%"), margin("auto"))
        object middleScrollOut extends CustomStyle(display("flex"), align.items("center"), flex.wrap("wrap"), height("100%"), width("100%"))
        object middleScrollIn extends CustomStyle(overflow.y("auto"), height("auto"), margin("auto"))
        object seeThroughInner extends CustomStyle(background.color("#222222e0"))

        object status extends CustomStyle(
            border.width("4px"),
            border.width("0.4vmin"),
            text.align("center"),
            overflow.x("hidden"),
            overflow.y("auto"),
            text.overflow("ellipsis")
        )

        object fstatus extends CustomStyle(font.size("115%"))

        object statusUpper extends CustomStyle(height("100%"), overflow.x("hidden"), overflow.y("auto"))

        // the clan emblem before the clan name on a player panel
        object nameEmblem extends CustomStyle(height("1.25em"), vertical.align("middle"))
        // the clan emblem without its gold ring, in a ring of the player's color (.hrf-ring-ng-<color> in index.html), as in My Online Games
        object nameRing extends CustomStyle(height("1.3em"), width("1.3em"), vertical.align("middle"), box.sizing("border-box"), border.radius("50%"), SimpleCSSRule("border-width", "0.12em"), SimpleCSSRule("border-style", "solid"), background.color("#161310"), SimpleCSSRule("object-fit", "cover"))
        object titleLine extends CustomStyle(margin.top("-0.1ex"), margin.bottom("-0.4ex"))
    }

    implicit class ElemString(val s : String) extends AnyVal {
    }

    implicit class ElemElem(val elem : Elem) extends AnyVal {
        def larger = elem.styled(xstyles.larger125)
    }

    implicit class ElemInt(val n : Int) extends AnyVal {
        def cards = (n != 1).?(n.hl ~ " cards").|("a card")
    }

    object borders extends BaseStyleMapping("nort-border") {
        import rules._

        Bear --> outline.color("#5a3d1e")
        Boar --> outline.color("#3d5a1c")
        Goat --> outline.color("#6b5f2c")
        Raven --> outline.color("#2a3570")
        Snake --> outline.color("#1d5a4c")
        Stag --> outline.color("#6b4f10")
        Wolf --> outline.color("#6b1a12")
        Dragon --> outline.color("#5e1a12")
        Horse --> outline.color("#5a3d22")
        Kraken --> outline.color("#1a4f60")
        Lynx --> outline.color("#5a4d36")
        Ox --> outline.color("#50281a")
        Rat --> outline.color("#43502c")
        Squirrel --> outline.color("#6b4216")
        Lion --> outline.color("#6b5012")
        Eagle --> outline.color("#1f3a55")
    }
}
