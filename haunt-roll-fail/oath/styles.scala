package oath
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
    // the lineages' colors, as the HRF dark background shows them (black is a light slate)
    val colors = Map[Faction, String](
        Red -> "#e8483f",
        Blue -> "#4f8ff0",
        White -> "#f2f2f2",
        Yellow -> "#f2cf2a",
        Black -> "#9aa3b5",
        Brown -> "#c08a55",
        Pink -> "#f08ac8",
    )

    object styles extends BaseStyleMapping("oath") {
        import rules._

        Red --> color(colors(Red))
        Blue --> color(colors(Blue))
        White --> color(colors(White))
        Yellow --> color(colors(Yellow))
        Black --> color(colors(Black))
        Brown --> color(colors(Brown))
        Pink --> color(colors(Pink))

        // the suits, after the cards' banner colors
        Discord --> color("#d9534f")
        Arcane --> color("#b07de0")
        Order --> color("#6fa0e8")
        Hearth --> color("#f0a050")
        Beast --> color("#7cc05a")
        Nomad --> color("#5fc8c0")

        object cardname extends CustomStyle(color("#e8dcc0"))
        // the board: card pictures and pieces
        object siteBox extends CustomStyle(display("inline-block"), vertical.align("top"), width("26ex"), margin("0.4ex"), text.align("center"))
        object sitepic extends CustomStyle(position("relative"))
        object siteimg extends CustomStyle(display("block"), width("100%"), border.radius("0.6ex"))
        object sitecaption extends CustomStyle(font.size("80%"), line.height("1.15"))
        object pieces extends CustomStyle(position("absolute"), left("0.3ex"), bottom("0.3ex"), right("0.3ex"), text.align("left"))
        object cardrow extends CustomStyle(display("flex"), flex.wrap("wrap"), justify.content("center"))
        object cardslot extends CustomStyle(display("inline-block"), margin("0.2ex"), font.size("75%"), text.align("center"))
        object denizen extends CustomStyle(display("block"), width("7.6ex"), height("11.9ex"), border.radius("0.4ex"))
        object small_card extends CustomStyle(display("block"), width("6ex"), height("9.4ex"), border.radius("0.4ex"))
        object emptyslot extends CustomStyle(border.width("1px"), border.style("dashed"), border.color("#605848"), box.sizing("border-box"))
        object facedown extends CustomStyle(background.color("#3a3228"), color("#a09070"), border.width("1px"), border.style("solid"), border.color("#706040"), box.sizing("border-box"), font.weight("bold"), padding.top("2.4ex"))
        object textcard extends CustomStyle(background.color("#2e2a22"), border.width("1px"), border.style("solid"), border.color("#706040"), box.sizing("border-box"), font.size("70%"), overflow("hidden"), padding("0.3ex"))
        object bigcard extends CustomStyle(display("block"), width("32ex"), max.width("80vw"), margin.bottom("1ex"), border.radius("1ex"))
        object bigsite extends CustomStyle(display("block"), width("56ex"), max.width("80vw"), margin.bottom("1ex"), border.radius("1ex"))
        object warband extends CustomStyle(display("inline-block"), min.width("2.6ex"), padding("0.2ex 0.4ex"), margin("0.1ex"), border.radius("0.3ex"), font.weight("bold"), text.align("center"), color("#000000"), border.width("1px"), border.style("solid"), border.color("#000000"))
        object pawn extends CustomStyle(display("inline-block"), width("2.6ex"), height("2.6ex"), line.height("2.6ex"), margin("0.1ex"), border.radius("50%"), font.weight("bold"), text.align("center"), color("#000000"), border.width("2px"), border.style("solid"), border.color("#ffffff"))
        object bandit extends CustomStyle(background.color("#5a4a3a"), color("#f0e0c0"))
        object relic extends CustomStyle(display("inline-block"), padding("0.2ex 0.4ex"), margin("0.1ex"), border.radius("0.3ex"), background.color("#6a5020"), color("#ffe0a0"), font.weight("bold"))
        object favor extends CustomStyle(display("inline-block"), width("2.4ex"), height("2.4ex"), line.height("2.4ex"), margin("0.1ex"), border.radius("50%"), background.color("#d8b040"), color("#000000"), font.weight("bold"), text.align("center"))
        object secret extends CustomStyle(display("inline-block"), width("2.4ex"), height("2.4ex"), line.height("2.4ex"), margin("0.1ex"), border.radius("50%"), background.color("#5a3a8a"), color("#ffffff"), font.weight("bold"), text.align("center"))
        object panel extends CustomStyle(display("block"), width("100%"))
        object regionRow extends CustomStyle(display("flex"), flex.wrap("wrap"), justify.content("center"))

        object region extends CustomStyle(color("#d8c890"), font.weight("bold"))
        object banner extends CustomStyle(color("#ffd27a"), font.weight("bold"))
        object title extends CustomStyle(color("#ffd27a"), font.weight("bold"))
        object attack extends CustomStyle(color("#ff8a7a"))
        object defense extends CustomStyle(color("#9ac8ff"))
        object site extends CustomStyle(font.weight("bold"))
        object cardtext extends CustomStyle(font.size("85%"), color("#c8c0b0"), text.align("left"))
        object small extends CustomStyle(font.size("85%"))
        object dim extends CustomStyle(color("#909090"))
        object regionHead extends CustomStyle(text.align("left"), font.weight("bold"), margin.top("0.6ex"), color("#d8c890"))

        object name extends CustomStyle(font.weight("bold"), padding("0"), font.size("120%"))
        object username extends CustomStyle(font.size("80%"))
        object selected extends CustomStyle(filter("brightness(1.1) saturate(1.1)"), outline.color("#ffffff"), outline.style("solid"), outline.width("0.3vmin"))

        object status extends CustomStyle(
            border.width("4px"),
            border.width("0.4vmin"),
            text.align("center"),
            font.size("90%"),
            overflow.x("hidden"),
            overflow.y("auto"),
            text.overflow("ellipsis")
        )

        object world extends CustomStyle(
            border.width("4px"),
            border.width("0.4vmin"),
            font.size("85%"),
            overflow.x("hidden"),
            overflow.y("auto"),
            padding("0.5ex")
        )
    }

    object pieces extends BaseStyleMapping("oath-piece") {
        import rules._

        Red --> background.color(colors(Red))
        Blue --> background.color(colors(Blue))
        White --> background.color(colors(White))
        Yellow --> background.color(colors(Yellow))
        Black --> background.color("#30343c")
        Brown --> background.color(colors(Brown))
        Pink --> background.color(colors(Pink))
    }

    object borders extends BaseStyleMapping("oath-border") {
        import rules._

        Red --> border.color(colors(Red))
        Blue --> border.color(colors(Blue))
        White --> border.color(colors(White))
        Yellow --> border.color(colors(Yellow))
        Black --> border.color(colors(Black))
        Brown --> border.color(colors(Brown))
        Pink --> border.color(colors(Pink))
    }
}
