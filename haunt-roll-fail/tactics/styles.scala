package tactics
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

package object elem {

    object styles extends BaseStyleMapping("tactics") {
        import rules._

        // the Random Allies and Random Axis picks' question mark, as Northgard's Random Clan (2026-12-10)
        object pickRandomBox extends CustomStyle(height("7ex"), display("flex"), align.items("center"), justify.content("center"))
        object pickRandom extends CustomStyle(font.size("300%"), line.height("1"))

        US --> color("#9fcf6a")
        Wehrmacht --> color("#c8c8bc")
        British --> color("#f5e27a")
        Soviet --> color("#e85a72")
        OKW --> color("#8fb0ff")
        DAK --> color("#ffa64d")
        // the second seats ("Wehrmacht II"): paler shades of their own colors, each set apart from every other faction (2026-12-15)
        US2 --> color("#7fe0d2")
        Wehrmacht2 --> color("#f4f4ee")
        British2 --> color("#c9a0f0")
        Soviet2 --> color("#ff9ad0")
        OKW2 --> color("#b8e4ff")
        DAK2 --> color("#d4a070")

        Manpower --> color("#d8d26a")
        Munitions --> color("#ff8a50")
        Fuel --> color("#6fd27a")
        VP --> color("#9fb8ff")
        XP --> color("#f0f0f0")

        object hex extends CustomStyle(color("#d8cfa8"))
        object kind extends CustomStyle(color("#e8dcc0"))

        object die extends CustomStyle(height("1.5em"), vertical.align("middle"), margin("0.05em"))
        object token extends CustomStyle(height("2.4ex"), vertical.align("middle"))
        object boardImg extends CustomStyle(max.width("100%"), max.height("100%"), margin("auto"))
        object unitRow extends CustomStyle(width("46em"), max.width("100%"), border.radius("0.6ex"), margin.top("0.5ex"))
        // the board symbols in a unit's info (rowLegend in ui.scala)
        object glyph extends CustomStyle(height("2.4em"), vertical.align("middle"), border.radius("0.3em"), margin.right("0.2ex"))
        object glyphLine extends CustomStyle(margin.top("0.6ex"), display("flex"), align.items("center"), SimpleCSSRule("gap", "1ex"))
        object glyphBox extends CustomStyle(SimpleCSSRule("flex", "0 0 auto"), max.width("40%"))
        object glyphHead extends CustomStyle(margin.top("1.2ex"), text.align("center"))
        // a plane's own token in its info, as planes have no Building Board row or Commander card (squadInfo in ui.scala)
        object planeToken extends CustomStyle(width("9em"), max.width("40%"), margin.top("0.5ex"))
        // a part of a row (the OKW Flak Gun, on the Sturmpioneers' strip), at the rows' scale
        object unitRowPart extends CustomStyle(width("23em"), max.width("100%"), border.radius("0.6ex"), margin.top("0.5ex"))
        object unitCard extends CustomStyle(width("24em"), max.width("100%"), border.radius("0.6ex"), margin.top("0.5ex"))
        // the Tutorial's lessons and tips (tutorial.scala)
        object tutorialText extends CustomStyle(width("60ex"), max.width("100%"), margin.left("auto"), margin.right("auto"), margin.top("1ex"), text.align("left"))
        object tutorialSite extends CustomStyle(SimpleCSSRule("border-left", "0.5ex solid #8fbf6f"), padding.left("1ex"))
        object tutorialTip extends CustomStyle(text.align("left"), SimpleCSSRule("border-left", "0.5ex solid #8fbf6f"))
        object menuText extends CustomStyle(text.align("center"))
        // the "Building 1/2" tag the map draws over a damaged Building, in the Icons list
        object buildingTag extends CustomStyle(color("#f3eee2"), SimpleCSSRule("background-color", "#5a4a3a"), padding("0 0.5ex"), border.radius("0.3em"))
        object opCard extends CustomStyle(height("6em"), vertical.align("middle"), border.radius("0.4em"))

        object name extends CustomStyle()
        object username extends CustomStyle()
        object dead extends CustomStyle()
        object used extends CustomStyle()
        object halfmargin extends CustomStyle(margin("0.25ex"))
        object inline extends CustomStyle(display("inline-block"))
        object nomargin extends CustomStyle(margin("0"))
        object group extends CustomStyle()
        object selected extends CustomStyle()
        object title extends CustomStyle(font.size("115%"), font.weight("bold"))
        object badge extends CustomStyle(font.size("75%"), font.weight("bold"), color("#14181f"), background.color("#e8dcc0"), border.radius("0.5ex"), padding.left("0.7ex"), padding.right("0.7ex"), margin.left("0.8ex"), white.space("nowrap"))
        object stat extends CustomStyle(display("inline-block"), white.space("nowrap"), margin.left("0.5ex"), margin.right("0.5ex"))

        object cube extends CustomStyle(height("1.25em"), vertical.align("middle"), margin.right("0.1em"))
        object icon extends CustomStyle(height("1.3em"), vertical.align("middle"), margin.right("0.35em"))
        object iconOnly extends CustomStyle(height("1.35em"), vertical.align("middle"), margin.left("0.1em"), margin.right("0.1em"))
        object legend extends CustomStyle(text.align("left"), padding("0.6ex"))

        object row extends CustomStyle(font.size("90%"))
        // the player panels as Pincer's and Northgard's: each number under its icon, and the resources in a small grid (2026-12-04)
        object stackedItem extends CustomStyle(display("inline-block"), text.align("center"), vertical.align("top"), margin.left("0.5ex"), margin.right("0.5ex"))
        object panelLine extends CustomStyle(white.space("nowrap"))
        object ledger extends CustomStyle(display("grid"), SimpleCSSRule("grid-template-columns", "repeat(7, auto)"), SimpleCSSRule("width", "max-content"), margin.left("auto"), margin.right("auto"), margin.top("0.3ex"), margin.bottom("0.3ex"), white.space("nowrap"), SimpleCSSRule("border-top", "1px solid rgba(255, 255, 255, 0.3)"), SimpleCSSRule("border-left", "1px solid rgba(255, 255, 255, 0.3)"))
        // with the team's income row (team games), a first column heading each income row: the faction's emblem, the team's marker
        object ledger8 extends CustomStyle(SimpleCSSRule("grid-template-columns", "repeat(8, auto)"))
        object ledgerHead extends CustomStyle(height("2.2ex"), vertical.align("middle"))
        object ledgerCell extends CustomStyle(padding("0.1ex 0.6ex"), display("flex"), SimpleCSSRule("align-items", "center"), SimpleCSSRule("justify-content", "center"), SimpleCSSRule("border-right", "1px solid rgba(255, 255, 255, 0.3)"), SimpleCSSRule("border-bottom", "1px solid rgba(255, 255, 255, 0.3)"))
        object boardIcon extends CustomStyle(height("1.45em"), vertical.align("middle"), border.radius("0.15em"))
        // the team marker before the emblem in team games, and larger over each team in the teams window (2026-12-17)
        object teamMarker extends CustomStyle(height("2.6ex"), vertical.align("middle"))
        object teamMarkerLarge extends CustomStyle(height("6ex"), display("block"), margin.left("auto"), margin.right("auto"))
        object teamBlock extends CustomStyle(display("inline-block"), vertical.align("top"), text.align("left"), margin("1ex 2ex"))
        object crackedHeart extends CustomStyle(height("0.95em"), vertical.align("middle"))
        // the Attack Ranges toggle on the units table, lit gold while the ranges are shown (2026-12-10)
        object rangeIcon extends CustomStyle(height("1.1em"), vertical.align("middle"))
        // the units on the panels: a column per kind, its token, the count, and the hurt ones in red on a row of their own (2026-12-04)
        object unitTable2 extends CustomStyle(display("grid"), SimpleCSSRule("grid-auto-flow", "column"), SimpleCSSRule("grid-template-rows", "repeat(2, auto)"), SimpleCSSRule("width", "max-content"), margin.left("auto"), margin.right("auto"), margin.top("0.3ex"), margin.bottom("0.3ex"), white.space("nowrap"), SimpleCSSRule("border-top", "1px solid rgba(255, 255, 255, 0.3)"), SimpleCSSRule("border-left", "1px solid rgba(255, 255, 255, 0.3)"))
        object unitTable3 extends CustomStyle(display("grid"), SimpleCSSRule("grid-auto-flow", "column"), SimpleCSSRule("grid-template-rows", "repeat(3, auto)"), SimpleCSSRule("width", "max-content"), margin.left("auto"), margin.right("auto"), margin.top("0.3ex"), margin.bottom("0.3ex"), white.space("nowrap"), SimpleCSSRule("border-top", "1px solid rgba(255, 255, 255, 0.3)"), SimpleCSSRule("border-left", "1px solid rgba(255, 255, 255, 0.3)"))
        object hurtCount extends CustomStyle(color("#ff4d4d"), SimpleCSSRule("font-weight", "bold"))
        // the Commander and the Lost Brigade on the panels: underlined, as tapping them opens their cards
        object tappable extends CustomStyle(text.decoration.line("underline"), SimpleCSSRule("text-underline-offset", "0.1em"), SimpleCSSRule("text-decoration-thickness", "1px"))
        object ledgerGain extends CustomStyle(color("#7ccf62"))
        object ledgerNone extends CustomStyle(opacity("0.35"))
        object small extends CustomStyle(font.size("85%"))
        // what a roll came to for a unit, under its dice in the game info box (2026-12-07)
        object rollOutcome extends CustomStyle(font.size("90%"), margin.left("1.5ex"), margin.bottom("0.3ex"))
        // the end screen (Victory in game.scala, after Pincer's): the winners' emblems, the line crowning them, how they won, the table
        object winnerEmblem extends CustomStyle(display("inline-block"), height("9ex"), margin("0.4ex"), vertical.align("middle"), SimpleCSSRule("filter", "drop-shadow(0 0 0.6ex rgba(255, 196, 0, 0.7))"))
        object winnerLine extends CustomStyle(font.size("125%"), margin.top("0.5ex"), margin.bottom("0.5ex"))
        object winnerHow extends CustomStyle(margin.top("0.3ex"), font.size("90%"))
        object endTable extends CustomStyle(display("grid"), SimpleCSSRule("width", "fit-content"), max.width("100%"), SimpleCSSRule("overflow-x", "auto"), margin("1ex auto"), white.space("nowrap"), SimpleCSSRule("border-top", "1px solid rgba(255, 255, 255, 0.3)"), SimpleCSSRule("border-left", "1px solid rgba(255, 255, 255, 0.3)"))
        object endCols1 extends CustomStyle(SimpleCSSRule("grid-template-columns", "repeat(2, auto)"))
        object endCols2 extends CustomStyle(SimpleCSSRule("grid-template-columns", "repeat(3, auto)"))
        object endCols3 extends CustomStyle(SimpleCSSRule("grid-template-columns", "repeat(4, auto)"))
        object endCols4 extends CustomStyle(SimpleCSSRule("grid-template-columns", "repeat(5, auto)"))
        object endCols5 extends CustomStyle(SimpleCSSRule("grid-template-columns", "repeat(6, auto)"))
        object endCols6 extends CustomStyle(SimpleCSSRule("grid-template-columns", "repeat(7, auto)"))
        object endCols7 extends CustomStyle(SimpleCSSRule("grid-template-columns", "repeat(8, auto)"))
        object endCols8 extends CustomStyle(SimpleCSSRule("grid-template-columns", "repeat(9, auto)"))
        object endCell extends CustomStyle(padding("0.3ex 0.6ex"), display("flex"), SimpleCSSRule("align-items", "center"), SimpleCSSRule("justify-content", "center"), SimpleCSSRule("border-right", "1px solid rgba(255, 255, 255, 0.3)"), SimpleCSSRule("border-bottom", "1px solid rgba(255, 255, 255, 0.3)"))
        object endHead extends CustomStyle(white.space("normal"), SimpleCSSRule("text-align", "center"), SimpleCSSRule("flex-direction", "column"))
        object endStar extends CustomStyle(color("#ffc400"))
        object endLabel extends CustomStyle(SimpleCSSRule("justify-content", "flex-start"))
        object endWinner extends CustomStyle(SimpleCSSRule("background-color", "rgba(255, 196, 0, 0.22)"))
        object endTotal extends CustomStyle(font.size("115%"), SimpleCSSRule("border-top", "2px solid rgba(255, 255, 255, 0.5)"))

        object status extends CustomStyle(
            border.width("4px"),
            border.width("0.4vmin"),
            text.align("center"),
            font.size("90%"),
            overflow.x("hidden"),
            overflow.y("auto"),
            text.overflow("ellipsis")
        )

        // a thin scrollbar shows that a panel holds more than it shows, as Pincer's
        object fstatus extends CustomStyle(SimpleCSSRule("scrollbar-width", "thin"), SimpleCSSRule("scrollbar-color", "rgba(255, 255, 255, 0.45) transparent"))
        object gstatus extends CustomStyle(text.align("center"))
        // the game info box (2026-12-18): the game's title, the last roll's heading and dice, and its two buttons
        object boxTitle extends CustomStyle(SimpleCSSRule("font-weight", "bold"), color("#ffffff"))
        object boxCaption extends CustomStyle(font.size("85%"), opacity("0.7"))
        object boxRolls extends CustomStyle(margin.top("0.4ex"), padding.top("0.3ex"), SimpleCSSRule("border-top", "1px solid rgba(255, 255, 255, 0.25)"))
        object boxDie extends CustomStyle(SimpleCSSRule("border-radius", "0.25em"), SimpleCSSRule("box-shadow", "0 0 0 0.12em #e9e2cf, 0 0 0 0.2em #777777"), margin("0.2em"))
        object boxColumn extends CustomStyle(display("flex"), flex.direction("column"), height("100%"))
        object boxButtons extends CustomStyle(display("flex"), SimpleCSSRule("flex", "0 0 auto"), SimpleCSSRule("gap", "0.6ex"), padding("0.4ex"), text.align("center"))
        object boxButton extends CustomStyle(display("flex"), SimpleCSSRule("align-items", "center"), SimpleCSSRule("justify-content", "center"), SimpleCSSRule("line-height", "1.1"), SimpleCSSRule("flex", "1 1 0"), padding("0.4ex 0.3ex"), SimpleCSSRule("border", "1px solid #999999"), background.color("#111111"), font.size("90%"))
        // the game info box scrolls when it doesn't fit (2026-12-02: the map line pushed the dice out of sight), centred when it does
        object statusScroll extends CustomStyle(width("100%"), SimpleCSSRule("flex", "1 1 auto"), min.height("0"), overflow.y("auto"), overflow.x("hidden"), display("flex"), flex.direction("column"))
        object statusIn extends CustomStyle(margin("auto"), width("100%"), padding.top("0.4ex"), padding.bottom("0.4ex"))
        object artwork extends CustomStyle(max.width("100%"), max.height("100%"), margin("auto"))
        object seeThroughInner extends CustomStyle()
    }

    object borders extends BaseStyleMapping("tactics-border") {
        import rules._

        US --> outline.color("#6f9a3e")
        Wehrmacht --> outline.color("#8c8c80")
        British --> outline.color("#f2d40c")
        Soviet --> outline.color("#a0203c")
        OKW --> outline.color("#3f72d6")
        DAK --> outline.color("#ec7a10")
        US2 --> outline.color("#2fb5a3")
        Wehrmacht2 --> outline.color("#e8e8e0")
        British2 --> outline.color("#9b4dca")
        Soviet2 --> outline.color("#ff4fb0")
        OKW2 --> outline.color("#6ec6ff")
        DAK2 --> outline.color("#8b5a2b")
    }
}
