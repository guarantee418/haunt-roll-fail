package pincer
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

    object styles extends BaseStyleMapping("pincer") {
        import rules._

        Red --> color("#e0453c")
        Green --> color("#3fae4f")
        Blue --> color("#6f8dff")
        Yellow --> color("#e8c42e")

        Wheat --> color("#e0a22a")
        Fish --> color("#7fc6c0")
        Mustang --> color("#c08a4a")
        Lumber --> color("#7fa652")
        Stone --> color("#b4aa98")
        Iron --> color("#c79bb0")

        object hex extends CustomStyle(color("#d8cfa8"))
        // the Tutorial's lessons and tips (tutorial.scala)
        object tutorialText extends CustomStyle(width("60ex"), max.width("100%"), margin.left("auto"), margin.right("auto"), margin.top("1ex"), text.align("left"))
        object tutorialSite extends CustomStyle(SimpleCSSRule("border-left", "0.5ex solid #8fbf6f"), padding.left("1ex"))
        object tutorialTip extends CustomStyle(text.align("left"), SimpleCSSRule("border-left", "0.5ex solid #8fbf6f"))
        object menuText extends CustomStyle(text.align("center"))
        object kind extends CustomStyle(color("#e8dcc0"))
        object seal extends CustomStyle(color("#f0c040"), font.weight("bold"))
        object maneuver extends CustomStyle(font.style("italic"))
        // Leaders and Lore (leaders.scala)
        object leader extends CustomStyle(color("#e9c98a"), font.weight("bold"))
        object lore extends CustomStyle(color("#a9c7e8"), font.weight("bold"))
        object lnlCard extends CustomStyle(width("12ex"), margin("0.3ex"), border.radius("0.8ex"))

        object card extends CustomStyle(width("9.5ex"), margin("0.3ex"), border.radius("0.8ex"))
        object sealImg extends CustomStyle(width("6ex"), margin("0.15ex"))
        object sealSmall extends CustomStyle(width("3.6ex"), margin("0.1ex"), vertical.align("middle"))
        object die extends CustomStyle(width("4.2ex"), vertical.align("middle"))
        object piece extends CustomStyle(height("2.6ex"), vertical.align("middle"))
        object injuredPiece extends CustomStyle(height("3ex"), vertical.align("middle"), filter("opacity(45%)"))

        object name extends CustomStyle()
        object username extends CustomStyle()
        object dead extends CustomStyle()
        object used extends CustomStyle()
        object cardX extends CustomStyle()
        object halfmargin extends CustomStyle(margin("0.25ex"))
        object inline extends CustomStyle(display("inline-block"))
        object nomargin extends CustomStyle(margin("0"))
        object group extends CustomStyle()
        object selected extends CustomStyle()
        object cardS extends CustomStyle()
        object title extends CustomStyle(font.size("115%"), font.weight("bold"))
        object badge extends CustomStyle(font.size("75%"), font.weight("bold"), color("#14181f"), background.color("#e8dcc0"), border.radius("0.5ex"), padding.left("0.7ex"), padding.right("0.7ex"), margin.left("0.8ex"), white.space("nowrap"))
        object stat extends CustomStyle(display("inline-block"), white.space("nowrap"), margin.left("0.5ex"), margin.right("0.5ex"))
        object deck extends CustomStyle(display("inline-block"), white.space("nowrap"), width("30%"), text.align("center"))
        object atWar extends CustomStyle(color("#ff9a8c"), font.weight("bold"))

        object icon extends CustomStyle(height("1.3em"), vertical.align("middle"), margin.right("0.35em"))
        object iconOnly extends CustomStyle(height("1.45em"), vertical.align("middle"), margin.left("0.1em"), margin.right("0.1em"))
        object cardIcon extends CustomStyle(height("1.5em"), vertical.align("middle"), margin.right("0.35em"), filter("brightness(1.6)"))
        object cardIconOnly extends CustomStyle(height("1.6em"), vertical.align("middle"), margin.left("0.1em"), margin.right("0.25em"), filter("brightness(1.6)"))
        object legend extends CustomStyle(text.align("left"), padding("0.6ex"))

        // the player panels as Northgard's: each number under its icon, and the resources in a small grid (2026-12-04)
        object stackedItem extends CustomStyle(display("inline-block"), text.align("center"), vertical.align("top"), margin.left("0.5ex"), margin.right("0.5ex"))
        object panelLine extends CustomStyle(white.space("nowrap"))
        object ledger extends CustomStyle(display("grid"), SimpleCSSRule("grid-template-columns", "repeat(7, auto)"), SimpleCSSRule("width", "max-content"), margin.left("auto"), margin.right("auto"), margin.top("0.3ex"), margin.bottom("0.3ex"), white.space("nowrap"), SimpleCSSRule("border-top", "1px solid rgba(255, 255, 255, 0.3)"), SimpleCSSRule("border-left", "1px solid rgba(255, 255, 255, 0.3)"))
        object ledgerCell extends CustomStyle(padding("0.1ex 0.4ex"), display("flex"), SimpleCSSRule("align-items", "center"), SimpleCSSRule("justify-content", "center"), SimpleCSSRule("border-right", "1px solid rgba(255, 255, 255, 0.3)"), SimpleCSSRule("border-bottom", "1px solid rgba(255, 255, 255, 0.3)"))
        object ledgerIcon extends CustomStyle(width("3.2ex"), vertical.align("middle"))
        object ledgerCard extends CustomStyle(height("3.2ex"), vertical.align("middle"), filter("brightness(1.6)"))
        object ledgerSeal extends CustomStyle(width("3.4ex"), vertical.align("middle"))
        object stockpile extends CustomStyle(color("#f0c040"), font.size("80%"))
        object unitBig extends CustomStyle(height("9ex"), display("block"), margin("auto"))
        object unitInfo extends CustomStyle(text.align("left"), max.width("60ex"), margin("auto"))
        object ledgerNone extends CustomStyle(opacity("0.35"))
        object row extends CustomStyle(font.size("90%"))
        object small extends CustomStyle(font.size("85%"))

        object status extends CustomStyle(
            border.width("4px"),
            border.width("0.4vmin"),
            text.align("center"),
            font.size("90%"),
            overflow.x("hidden"),
            overflow.y("auto"),
            text.overflow("ellipsis")
        )

        // a thin scrollbar shows that a panel holds more (captured units, Leaders and Lore) than it shows
        object fstatus extends CustomStyle(SimpleCSSRule("scrollbar-width", "thin"), SimpleCSSRule("scrollbar-color", "rgba(255, 255, 255, 0.45) transparent"))
        object gstatus extends CustomStyle(text.align("center"))
        // the game info box scrolls when it doesn't fit (2026-12-04: with every trading company taken, the stockpiles were cut off), centred when it does
        object statusScroll extends CustomStyle(width("100%"), height("100%"), overflow.y("auto"), overflow.x("hidden"), display("flex"), flex.direction("column"))
        object statusIn extends CustomStyle(margin("auto"), width("100%"), padding.top("0.4ex"), padding.bottom("0.4ex"))
        object sealBig extends CustomStyle(width("14ex"), max.width("40%"), display("block"), margin("auto"))
        object artwork extends CustomStyle(max.width("100%"), max.height("100%"), margin("auto"))
        // a card tapped open fills the pane over the map, as in Root and Northgard (the card images are only 240 px wide)
        object zoomCard extends CustomStyle(height("100%"), width("100%"), objectFit("contain"))
        object seeThroughInner extends CustomStyle()
    }

    object borders extends BaseStyleMapping("pincer-border") {
        import rules._

        Red --> outline.color("#e0453c")
        Green --> outline.color("#3fae4f")
        Blue --> outline.color("#6f8dff")
        Yellow --> outline.color("#e8c42e")
    }
}
