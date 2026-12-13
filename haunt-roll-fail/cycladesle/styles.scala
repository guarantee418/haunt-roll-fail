package cycladesle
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

    object styles extends BaseStyleMapping("cycladesle") {
        import rules._

        Red --> color("#f0473f")
        Yellow --> color("#f2cb2a")
        Blue --> color("#5a9cff")
        Black --> color("#c8c8d0")
        Green --> color("#46c25a")
        Purple --> color("#a874e8")

        object god extends CustomStyle(color("#f0d58a"), font.weight("bold"))
        object building extends CustomStyle(color("#bfe3f0"))
        object creature extends CustomStyle(color("#d8b0f0"), font.style("italic"))
        object land extends CustomStyle(color("#e8d8a8"))
        object hero extends CustomStyle(color("#f0c090"), font.weight("bold"))
        object sea extends CustomStyle(color("#8fd0e8"))

        // the Tutorial's lessons and tips (tutorial.scala)
        object tutorialText extends CustomStyle(width("60ex"), max.width("100%"), margin.left("auto"), margin.right("auto"), margin.top("1ex"), text.align("left"))
        object tutorialSite extends CustomStyle(SimpleCSSRule("border-left", "0.5ex solid #8fbf6f"), padding.left("1ex"))
        object tutorialTip extends CustomStyle(text.align("left"), SimpleCSSRule("border-left", "0.5ex solid #8fbf6f"))
        object menuText extends CustomStyle(text.align("center"))

        object card extends CustomStyle(width("9.5ex"), margin("0.3ex"), border.radius("0.8ex"))
        object godTile extends CustomStyle(width("100%"), max.width("40ex"), margin("0.2ex"))
        // the gods board (gameStatus in ui.scala)
        object godsBoard extends CustomStyle(margin.top("0.4ex"), margin.bottom("0.4ex"))
        object godRowBox extends CustomStyle(display("flex"), align.items("center"), justify.content("center"), margin.bottom("0.35ex"))
        object godSide extends CustomStyle(width("3.4ex"), min.width("3.4ex"), display("flex"), flex.direction("column"), align.items("center"), justify.content("center"))
        object godOrder extends CustomStyle(font.size("80%"), color("#b8ad90"), margin.bottom("0.2ex"))
        object godTileBox extends CustomStyle(position("relative"), flex("1"), max.width("var(--cyclades-tile, 100%)"), line.height("0"), border.radius("0.4ex"), outline.offset("0.15ex"))
        object godBoardTile extends CustomStyle(width("100%"), border.radius("0.4ex"))
        object godDownTile extends CustomStyle(width("72%"), border.radius("0.4ex"))
        object godActing extends CustomStyle(outline.width("0.4ex"), outline.style("solid"), outline.color("#f0d58a"))
        object godOffered extends CustomStyle(outline.width("0.3ex"), outline.style("dashed"), outline.color("#f3eee2"))
        object godDone extends CustomStyle(opacity("0.45"))
        object godText extends CustomStyle(text.align("left"), max.width("40ex"), margin.left("auto"), margin.right("auto"), margin.bottom("1.2ex"), font.size("90%"))
        object disc extends CustomStyle(display("inline-block"), width("2.6ex"), height("2.6ex"), line.height("2.6ex"), border.radius("50%"), text.align("center"), font.weight("bold"), color("#14181f"), SimpleCSSRule("box-shadow", "0 0 0 0.2ex #14181f, 0 0.2ex 0.5ex rgba(0,0,0,0.6)"))
        object apolloSpot extends CustomStyle(position("absolute"), width("7%"), height("auto"), SimpleCSSRule("aspect-ratio", "1"), SimpleCSSRule("transform", "translate(-50%, -50%)"))

        // Apollo's five numbered spaces on his tile, the first on the cornucopia
        object apollo1 extends CustomStyle(left("65%"), top("33%"))
        object apollo2 extends CustomStyle(left("79.5%"), top("27%"))
        object apollo3 extends CustomStyle(left("90.5%"), top("27%"))
        object apollo4 extends CustomStyle(left("79.5%"), top("77%"))
        object apollo5 extends CustomStyle(left("90.5%"), top("77%"))

        def apolloSpots(k : Int) : Style = $[Style](apollo1, apollo2, apollo3, apollo4, apollo5)(k)

        object godHead extends CustomStyle(height("3.2ex"), vertical.align("middle"), margin("0.1ex"))
        object piece extends CustomStyle(height("2.4ex"), vertical.align("middle"))
        object buildingIcon extends CustomStyle(height("2.2ex"), vertical.align("middle"), border.radius("0.3ex"), margin("0.1ex"))
        object trackCard extends CustomStyle(width("5ex"), margin("0.2ex"), border.radius("0.5ex"), vertical.align("top"))

        object name extends CustomStyle()
        object username extends CustomStyle()
        object dead extends CustomStyle()
        object used extends CustomStyle()
        object cardX extends CustomStyle()
        object halfmargin extends CustomStyle(margin("0.25ex"))
        object inline extends CustomStyle(display("inline-block"))
        object trackSlot extends CustomStyle(display("inline-block"), min.width("5.4ex"), margin.left("0.4ex"), margin.right("0.4ex"), text.align("center"), vertical.align("top"))
        object nomargin extends CustomStyle(margin("0"))
        object group extends CustomStyle()
        object selected extends CustomStyle()
        object cardS extends CustomStyle()
        object title extends CustomStyle(font.size("115%"), font.weight("bold"))
        object badge extends CustomStyle(font.size("75%"), font.weight("bold"), color("#14181f"), background.color("#e8dcc0"), border.radius("0.5ex"), padding.left("0.7ex"), padding.right("0.7ex"), margin.left("0.8ex"), white.space("nowrap"))
        object stat extends CustomStyle(display("inline-block"), white.space("nowrap"), margin.left("0.5ex"), margin.right("0.5ex"))
        object legend extends CustomStyle(text.align("left"), padding("0.6ex"))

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

        object fstatus extends CustomStyle()
        object gstatus extends CustomStyle(text.align("center"))
        object artwork extends CustomStyle(max.width("100%"), max.height("100%"), margin("auto"))
        object seeThroughInner extends CustomStyle()
    }

    // the offering markers on the gods board, in the players' colors
    object discs extends BaseStyleMapping("cycladesle-disc") {
        import rules._

        Red --> background.color("#f0473f")
        Yellow --> background.color("#f2cb2a")
        Blue --> background.color("#5a9cff")
        Black --> background.color("#c8c8d0")
        Green --> background.color("#46c25a")
        Purple --> background.color("#a874e8")
    }

    object borders extends BaseStyleMapping("cycladesle-border") {
        import rules._

        Red --> outline.color("#f0473f")
        Yellow --> outline.color("#f2cb2a")
        Blue --> outline.color("#5a9cff")
        Black --> outline.color("#c8c8d0")
        Green --> outline.color("#46c25a")
        Purple --> outline.color("#a874e8")
    }
}
