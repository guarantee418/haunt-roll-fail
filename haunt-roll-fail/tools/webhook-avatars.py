#!/usr/bin/env python3
# The avatars of the Discord webhooks the bot makes for the turn pings of Pincer and Company of Heroes (2026-11-24; the make-webhook
# change, good-game/DiscordServer.scala): original drawings in the round gold-ringed badge style of the server's own emojis, nothing
# taken from the published games.
#   drum-and-fife.png   Pincer's "Drum and Fife": an 18th-century side drum with crossed sticks, on regimental blue
#   field-wireless.png  Company of Heroes' "Field Wireless": a 1940s field radio set with its handset and whip antenna, on olive
#   the-major.png       Company of Heroes' "The Major" (2026-11-27, asked for in place of Field Wireless, with his art): the US
#                       Major's portrait from his unit token (webp2/tactics/images/token/major-us.webp), its green ring swapped
#                       for the gold badge's
#   heckler-tactics.png the Assault Specialist's (Company of Heroes' Roast Me heckler, good-game/Heckler.scala; 2026-11-27, asked for):
#                       the Urban Assault Company commander card's rifleman (webp2/tactics/images/commander/urban-assault.webp)
#   herald-of-olympus.png  Cyclades' turn pings (2026-11-27): Zeus from his god tile (webp2/cyclades/images/god/zeus.webp)
#   oracle-of-delphi.png   Cyclades' announcements (good-game/Announce.scala): Apollo from his god tile
#   heckler-cyclades.png   the Satyr, Cyclades' Roast Me heckler: the Satyr Creature card's (webp2/cyclades/images/creature/satyr.webp)
#   heckler-pincer.png     the Pamphleteer, Pincer's Roast Me heckler (2026-12-02, asked for; it had none, so its jabs wore the turns
#                          webhook's drum): the Musketeer from the Player Reference card
#                          (webp2/pincer/images/card/reference.webp)
#   dispatch-rider-cavalry.png  Pincer's Dispatch Rider (announcements): the same card's cavalry officer with his sabre raised
#   drummer-boy.png        Pincer's "Drum and Fife" (2026-12-02, asked for in place of drum-and-fife.png, to match those two): a
#                          drummer boy cut from a "Colonial Drummer Boy" poster the owner sent (tools/sources/drummer-boy.webp)
#   arcs-quartermaster.png Arcs' turn pings (2026-12-05, the owner's pick): the Quartermaster leader card's pair
#                          (webp2/arcs/images/leader/leader16.webp)
#   arcs-archivist.png     Arcs' announcements: the Archivist leader card's (leader09.webp)
#   heckler-arcs.png       the Agitator, Arcs' Roast Me heckler: the Agitator leader card's (leader15.webp)
#   propaganda-war.png     Company of Heroes' "Propaganda War" (2026-12-07, the owner's pick: the casualty newsreel posts, a unit
#                          destroyed with a WW2 GIF, good-game/Casualties.scala): the icon of the video game's Wehrmacht Terror
#                          Doctrine ability Propaganda War, from the Company of Heroes wiki (tools/sources/propaganda-war.webp)
#   arcs-herald.png        Arcs' "The Herald" (2026-12-09, the owner's pick: the war reports, good-game/Herald.scala): the starry
#                          vortex of the Herald Fate card (webp2/arcs/images/fate/fate-he.webp; the card has no figure) with a
#                          herald's long trumpet drawn across it, its banner in the Herald edicts' purple
# Run from the repository root: python3 haunt-roll-fail/tools/webhook-avatars.py
import math
import os
from PIL import Image, ImageDraw

S = 1024          # drawn at 4x, saved at 256
OUT = "haunt-roll-fail/webp2/lfg/webhooks"
GOLD = (214, 172, 74)
GOLD_DARK = (140, 104, 34)


def badge(bg, bg_dark):
    im = Image.new("RGBA", (S, S), (0, 0, 0, 0))
    d = ImageDraw.Draw(im)
    d.ellipse((8, 8, S - 8, S - 8), fill=GOLD_DARK)
    d.ellipse((28, 28, S - 28, S - 28), fill=GOLD)
    d.ellipse((64, 64, S - 64, S - 64), fill=bg_dark)
    d.ellipse((84, 84, S - 84, S - 84), fill=bg)
    return im, d


def save(im, name):
    os.makedirs(OUT, exist_ok=True)
    im.resize((256, 256), Image.LANCZOS).save(os.path.join(OUT, name), optimize=True)


def stick(d, x0, y0, x1, y1, w, color, tip):
    d.line((x0, y0, x1, y1), fill=color, width=w)
    r = w * 0.9
    d.ellipse((x1 - r, y1 - r, x1 + r, y1 + r), fill=tip)


def drum():
    im, d = badge((32, 52, 104), (20, 34, 70))
    cx = S // 2
    top, bottom = 470, 800
    left, right = 250, 774
    ry = 70
    # shell
    d.rectangle((left, top, right, bottom), fill=(232, 220, 190))
    d.ellipse((left, bottom - ry, right, bottom + ry), fill=(232, 220, 190))
    # cords: a zigzag between the hoops
    n = 7
    pts = []
    for i in range(n * 2 + 1):
        x = left + (right - left) * i / (n * 2)
        y = top + 40 if i % 2 == 0 else bottom - 30
        pts.append((x, y))
    d.line(pts, fill=(120, 84, 40), width=14)
    # hoops, red
    d.rectangle((left, bottom - 40, right, bottom + 10), fill=(168, 32, 36))
    d.ellipse((left, bottom - ry + 10, right, bottom + ry + 10), outline=(120, 20, 24), width=10)
    d.rectangle((left, top - 10, right, top + 40), fill=(168, 32, 36))
    # head
    d.ellipse((left, top - ry, right, top + ry), fill=(245, 240, 226), outline=(168, 32, 36), width=22)
    # crossed sticks above the head
    wood = (110, 70, 34)
    tip = (80, 48, 22)
    stick(d, 300, 220, 640, 440, 30, wood, tip)
    stick(d, 724, 220, 384, 440, 30, wood, tip)
    save(im, "drum-and-fife.png")


def radio():
    im, d = badge((78, 86, 52), (52, 58, 34))
    olive = (96, 104, 60)
    olive_dark = (58, 64, 36)
    # antenna
    d.line((690, 470, 760, 150), fill=(40, 40, 36), width=16)
    d.ellipse((748, 136, 776, 164), fill=(40, 40, 36))
    # case
    d.rounded_rectangle((230, 430, 794, 800), radius=36, fill=olive_dark)
    d.rounded_rectangle((250, 450, 774, 780), radius=28, fill=olive)
    # front panel
    d.rounded_rectangle((290, 490, 734, 740), radius=18, fill=(34, 36, 30))
    # tuning dial with a needle
    d.ellipse((320, 520, 500, 700), fill=(226, 212, 168), outline=(150, 136, 96), width=8)
    for k in range(9):
        a = math.radians(200 + k * 17.5)
        x0, y0 = 410 + 70 * math.cos(a), 610 + 70 * math.sin(a)
        x1, y1 = 410 + 84 * math.cos(a), 610 + 84 * math.sin(a)
        d.line((x0, y0, x1, y1), fill=(60, 50, 30), width=6)
    a = math.radians(300)
    d.line((410, 610, 410 + 72 * math.cos(a), 610 + 72 * math.sin(a)), fill=(168, 32, 36), width=8)
    d.ellipse((398, 598, 422, 622), fill=(60, 50, 30))
    # knobs and a lamp
    for x, y in ((570, 560), (670, 560)):
        d.ellipse((x - 34, y - 34, x + 34, y + 34), fill=(20, 20, 18), outline=(110, 110, 100), width=6)
        d.line((x, y - 30, x, y - 8), fill=(200, 200, 190), width=6)
    d.ellipse((600, 640, 640, 680), fill=(230, 160, 40))
    d.rectangle((560, 690, 704, 712), fill=(90, 90, 80))
    # handset on a cord, left of the case
    d.arc((150, 520, 330, 760), 90, 270, fill=(30, 30, 26), width=10)
    d.rounded_rectangle((150, 330, 220, 560), radius=30, fill=(30, 30, 26))
    d.ellipse((128, 300, 242, 380), fill=(30, 30, 26))
    d.ellipse((128, 510, 242, 590), fill=(30, 30, 26))
    save(im, "field-wireless.png")


def major():
    im, d = badge((60, 70, 40), (40, 48, 26))
    tok = Image.open("haunt-roll-fail/webp2/tactics/images/token/major-us.webp").convert("RGBA")
    w = tok.size[0]
    r = int(w / 2 * 0.79)          # the portrait inside the token's green ring
    c = w // 2
    face = tok.crop((c - r, c - r, c + r, c + r)).resize((S - 168, S - 168), Image.LANCZOS)
    mask = Image.new("L", face.size, 0)
    ImageDraw.Draw(mask).ellipse((0, 0, face.size[0] - 1, face.size[1] - 1), fill=255)
    im.paste(face, (84, 84), mask)
    save(im, "the-major.png")


def sergeant():
    im, d = badge((60, 70, 40), (40, 48, 26))
    card = Image.open("haunt-roll-fail/webp2/tactics/images/commander/urban-assault.webp").convert("RGBA")
    face = card.crop((104, 80, 274, 250)).resize((S - 168, S - 168), Image.LANCZOS)   # his portrait, a square on his face
    mask = Image.new("L", face.size, 0)
    ImageDraw.Draw(mask).ellipse((0, 0, face.size[0] - 1, face.size[1] - 1), fill=255)
    im.paste(face, (84, 84), mask)
    save(im, "heckler-tactics.png")



def portrait(src, box, bg, name):
    im, d = badge(*bg)
    face = Image.open(src).convert("RGBA").crop(box).resize((S - 168, S - 168), Image.LANCZOS)
    mask = Image.new("L", face.size, 0)
    ImageDraw.Draw(mask).ellipse((0, 0, face.size[0] - 1, face.size[1] - 1), fill=255)
    im.paste(face, (84, 84), mask)
    save(im, name)


def cyclades():
    g = "haunt-roll-fail/webp2/cyclades/images/"
    portrait(g + "god/zeus.webp", (24, 24, 250, 250), ((60, 70, 130), (40, 46, 90)), "herald-of-olympus.png")
    portrait(g + "god/apollo.webp", (16, 0, 212, 196), ((150, 120, 40), (100, 80, 26)), "oracle-of-delphi.png")
    portrait(g + "creature/satyr.webp", (64, 44, 240, 220), ((40, 90, 50), (26, 60, 34)), "heckler-cyclades.png")


def pincer():
    ref = "haunt-roll-fail/webp2/pincer/images/card/reference.webp"
    portrait(ref, (808, 228, 924, 344), ((40, 52, 90), (26, 34, 60)), "heckler-pincer.png")
    # the Dispatch Rider's (Pincer's announcements, good-game/Announce.scala; 2026-12-02, in place of the Mustang medallion of
    # announce-avatars.py): the Player Reference card's cavalry officer, his sabre raised
    portrait(ref, (795, 385, 915, 505), ((40, 52, 90), (26, 34, 60)), "dispatch-rider-cavalry.png")
    # Drum and Fife's (turn pings): the drummer boy, from the poster the owner sent, cropped to him and his drum
    portrait("haunt-roll-fail/tools/sources/drummer-boy.webp", (0, 0, 440, 440), ((32, 52, 104), (20, 34, 70)), "drummer-boy.png")


def arcs():
    l = "haunt-roll-fail/webp2/arcs/images/leader/"
    space = ((34, 30, 30), (20, 18, 18))
    portrait(l + "leader16.webp", (150, 170, 710, 730), space, "arcs-quartermaster.png")
    portrait(l + "leader09.webp", (220, 165, 700, 645), space, "arcs-archivist.png")
    portrait(l + "leader15.webp", (220, 165, 700, 645), space, "heckler-arcs.png")


def herald():
    im, d = badge((34, 30, 30), (20, 18, 18))
    card = Image.open("haunt-roll-fail/webp2/arcs/images/fate/fate-he.webp").convert("RGBA")
    sky = card.crop((150, 140, 700, 690)).resize((S - 168, S - 168), Image.LANCZOS)
    mask = Image.new("L", sky.size, 0)
    ImageDraw.Draw(mask).ellipse((0, 0, sky.size[0] - 1, sky.size[1] - 1), fill=255)
    im.paste(sky, (84, 84), mask)
    t = Image.new("RGBA", (S, S), (0, 0, 0, 0))
    q = ImageDraw.Draw(t)
    # a herald's long trumpet, from the mouthpiece (left) to the bell (right), rising a little
    x0, y0, x1, y1 = 230, 600, 700, 420
    q.line((x0, y0, x1, y1), fill=GOLD_DARK, width=46)
    q.line((x0, y0, x1, y1), fill=GOLD, width=30)
    q.ellipse((x0 - 30, y0 - 30, x0 + 30, y0 + 30), fill=GOLD_DARK)
    q.ellipse((x0 - 18, y0 - 18, x0 + 18, y0 + 18), fill=GOLD)
    # the bell: a cone opening to the right
    q.polygon([(x1 - 10, y1 - 22), (x1 + 120, y1 - 140), (x1 + 175, y1 + 5), (x1 + 10, y1 + 24)], fill=GOLD_DARK)
    q.polygon([(x1, y1 - 12), (x1 + 118, y1 - 118), (x1 + 155, y1 - 6), (x1 + 6, y1 + 14)], fill=GOLD)
    q.ellipse((x1 + 100, y1 - 150, x1 + 200, y1 + 20), fill=GOLD_DARK)
    q.ellipse((x1 + 116, y1 - 128, x1 + 182, y1 + 0), fill=(60, 44, 20))
    # its banner, hanging under the tube, in the Herald edicts' purple, a gold star on it
    bx0, bx1 = 360, 560
    by0 = lambda x: y0 + (y1 - y0) * (x - x0) / (x1 - x0) + 20
    q.polygon([(bx0, by0(bx0)), (bx1, by0(bx1)), (bx1, by0(bx1) + 200), (460, by0(460) + 150), (bx0, by0(bx0) + 200)], fill=(112, 58, 120), outline=GOLD_DARK)
    cx, cy, r = 460, by0(460) + 75, 46
    pts = []
    for i in range(10):
        a = -math.pi / 2 + i * math.pi / 5
        rr = r if i % 2 == 0 else r * 0.42
        pts.append((cx + rr * math.cos(a), cy + rr * math.sin(a)))
    q.polygon(pts, fill=GOLD)
    im.alpha_composite(t)
    save(im, "arcs-herald.png")


def propaganda():
    # the Propaganda War ability's icon (Company of Heroes' Wehrmacht Terror Doctrine), 64 px, from the Company of Heroes wiki
    # (companyofheroes.fandom.com, File:Command Unlock Terror Doctrine Propaganda War.png; tools/sources/propaganda-war.webp), its
    # bevelled frame cut off
    portrait("haunt-roll-fail/tools/sources/propaganda-war.webp", (4, 4, 60, 60), ((90, 20, 20), (60, 12, 12)), "propaganda-war.png")


# with names (python3 webhook-avatars.py propaganda), only those are drawn again; the others' files are kept as they are
import sys
_all = [drum, radio, major, sergeant, cyclades, pincer, arcs, propaganda, herald]
for _f in _all:
    if len(sys.argv) < 2 or _f.__name__ in sys.argv[1:]:
        _f()
