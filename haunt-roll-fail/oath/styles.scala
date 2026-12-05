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
        object region extends CustomStyle(color("#d8c890"), font.weight("bold"))
        object banner extends CustomStyle(color("#ffd27a"), font.weight("bold"))
        object title extends CustomStyle(color("#ffd27a"), font.weight("bold"))
        object attack extends CustomStyle(color("#ff8a7a"))
        object defense extends CustomStyle(color("#9ac8ff"))
        object site extends CustomStyle(font.weight("bold"))
        object cardtext extends CustomStyle(font.size("85%"), color("#c8c0b0"), text.align("left"))
        object small extends CustomStyle(font.size("85%"))
        object dim extends CustomStyle(color("#909090"))
        object siteBox extends CustomStyle(text.align("left"), margin.bottom("0.6ex"))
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
