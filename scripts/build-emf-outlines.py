"""Extract outlines for clipped EMF labels from Liberation Fonts 2.1.5.

Pass the extracted upstream TTF release directory. Normal builds use the
committed subset and do not run this script. See the accompanying OFL text.
"""
from json import dumps
from pathlib import Path
import sys

from fontTools.pens.svgPathPen import SVGPathPen
from fontTools.ttLib import TTFont


characters = set(range(32, 127)) | set(range(160, 256)) | set(range(0x370, 0x400))
characters |= {0x2013, 0x2014, 0x2018, 0x2019, 0x201C, 0x201D, 0x2022, 0x2026, 0x2212}
directory = Path(sys.argv[1])
destination = Path(__file__).resolve().parents[1] / 'resources/public/third-party/emf-outlines.json'
faces = {'license': (directory / 'LICENSE').read_text(encoding='utf-8')}

for family in ('Sans', 'Serif'):
    faces[family.lower()] = {}
    for face in ('Regular', 'Bold', 'Italic', 'BoldItalic'):
        with TTFont(directory / f'Liberation{family}-{face}.ttf') as font:
            glyphs, cmap = font.getGlyphSet(), font.getBestCmap()
            post = font['post']
            outlines = {}
            for code in sorted(characters.intersection(cmap)):
                pen = SVGPathPen(glyphs)
                glyphs[cmap[code]].draw(pen)
                outlines[code] = pen.getCommands()
            faces[family.lower()][face] = dict(units=font['head'].unitsPerEm,
                                               underline=[post.underlinePosition, post.underlineThickness],
                                               glyphs=outlines)
destination.write_text(dumps(faces, separators=(',', ':')) + '\n', encoding='utf-8')
