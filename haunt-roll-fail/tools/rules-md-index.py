#!/usr/bin/env python3
# THE PINCER RULE INDEX for the Discord bot's /rule command (good-game/Lookup.scala). Pincer's rulebook is the designer's unpublished
# draft, so the bot cites the site's own summary of the rules as played here, pincer/RULES.md (public in this repository), a section
# at a time, with its text and a link to it (2026-12-06). Run it again after changing pincer/RULES.md:
#   python3 haunt-roll-fail/tools/rules-md-index.py haunt-roll-fail
# It writes webp2/lfg/rules-pincer.tsv (book, page, section, path, text, link), the text with its line breaks as \n.
import os, re, sys

REPO = "https://github.com/guarantee418/haunt-roll-fail/blob/main/haunt-roll-fail/"
GAMES = {"pincer": ("pincer/RULES.md", "Rules as played on the site")}

def anchor(h):
    # GitHub's heading anchors: lower case, punctuation dropped, spaces to dashes
    return re.sub(r"[^\w\- ]", "", h.lower()).replace(" ", "-")

def clean(t):
    # the notes for the site's developers: a parenthesis naming code, or a code name alone
    t = re.sub(r" ?\([^()]*`[^()]*\)", "", t)
    t = re.sub(r"`([^`]*)`", r"\1", t)
    t = re.sub(r"\[([^\]]*)\]\([^)]*\)", r"\1", t)
    # the file's lines are wrapped at 120 columns: a line that doesn't start a list item, table row or paragraph goes on the one before
    t = re.sub(r"(?<=\S)\n(?![ \t]*(\n|[-*|]|\d+\.))[ \t]*", " ", t)
    t = re.sub(r"\n{3,}", "\n\n", t)
    return t.strip()

def main():
    root = sys.argv[1]
    for game, (md, book) in GAMES.items():
        rows, head, sub, buf = [], None, None, []
        def flush():
            if head and "".join(buf).strip():
                title = sub or head
                group = book + (", " + head if sub else "")
                rows.append((group, "", title, "", clean("".join(buf)), REPO + md + "#" + anchor(title)))
        for line in open(os.path.join(root, md), encoding="utf-8"):
            m = re.match(r"^(##+) (.*)", line)
            if m:
                flush()
                buf = []
                if len(m.group(1)) == 2:
                    head, sub = m.group(2).strip(), None
                else:
                    sub = m.group(2).strip()
            elif head:
                buf.append(line)
        flush()
        with open(os.path.join(root, "webp2", "lfg", "rules-%s.tsv" % game), "w", encoding="utf-8") as f:
            f.write("book\tpage\tsection\tpath\ttext\tlink\n")
            for r in rows:
                f.write("\t".join(x.replace("\\", "\\\\").replace("\t", " ").replace("\n", "\\n") for x in r) + "\n")
        print("rules-md-index:", game, len(rows), "sections")

if __name__ == "__main__":
    main()
