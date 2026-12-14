#!/usr/bin/env python3
# The Edenguard ambition as Beyond the Reach's Edenlord adds it, to the Tyrant ambition box: the campaign's
# Edenguard box (ambition-edenguard, declared with a 2 there, in the Tycoon box) with the Tyrant box's "3" badge
# from the printed cluster 3 ambition panel pasted over its "2", on the dark of the map behind the panel.
#
#   python3 arcs/tools/edenguard-reach.py
#
# writes webp2/arcs/images/ambition-edenguard-reach.webp, and ambition-edenguard-box.webp, the same box without the
# dark behind it, drawn as a full-size box of its own above the Tyrant box on the cluster 3 panel

import os
from PIL import Image

root = os.path.join(os.path.dirname(os.path.abspath(__file__)), "..", "..", "webp2", "arcs", "images")

plate = Image.open(os.path.join(root, "ambition-edenguard.webp")).convert("RGBA")
panel = Image.open(os.path.join(root, "map-ambitions-3.webp")).convert("RGBA")

# the Tyrant box's number badge on the panel, and the Edenguard box's on the plate
three = panel.crop((2182, 1051, 2225, 1097))
plate.paste(three.resize((46, 50), Image.LANCZOS), (57, 3))

plate.save(os.path.join(root, "ambition-edenguard-box.webp"), "WEBP", quality=90)

# drawn over the Tyrant box's "Captives return in cleanup", so on the dark of the map's space behind it
back = Image.new("RGBA", plate.size, (0, 0, 0, 0))
back.paste((20, 30, 31, 255), (4, 4, plate.width - 4, plate.height - 4))
back.alpha_composite(plate)
plate = back

plate.save(os.path.join(root, "ambition-edenguard-reach.webp"), "WEBP", quality=90)
