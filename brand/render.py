"""Regenerate outlined wordmarks and publication artwork from the local font."""
from pathlib import Path
from subprocess import run
from fontTools.ttLib import TTFont
from fontTools.pens.svgPathPen import SVGPathPen
from fontTools.varLib.instancer import instantiateVariableFont

root = Path(__file__).parent
font = instantiateVariableFont(TTFont(root.parent / 'web/static/manrope-normal.woff2'), {'wght': 720})
glyphs = font.getGlyphSet()
symbol = (root / 'mark.svg').read_text().split('</title>')[1].split('</svg>')[0]


def lettering(text, size, x, y, color):
    scale = size / font['head'].unitsPerEm
    paths = ''
    for letter in text:
        glyph = glyphs[font.getBestCmap()[ord(letter)]]
        pen = SVGPathPen(glyphs)
        glyph.draw(pen)
        paths += f'<path transform="translate({x:.2f} {y}) scale({scale} {-scale})" d="{pen.getCommands()}"/>'
        x += glyph.width * scale - size * .035
    return f'<g fill="{color}">{paths}</g>'


def svg(width, height, body):
    return f'<svg xmlns="http://www.w3.org/2000/svg" width="{width}" height="{height}" viewBox="0 0 {width} {height}"><title>CLoak</title>{body}</svg>'


def png(name, image, width):
    run(['rsvg-convert', '-w', str(width), '-o', root / name], input=image.encode(), check=True)


dark = symbol + lettering('CLoak', 61, 93, 62, '#eff6fa')
light = symbol.replace('#79d7f2', '#086787').replace('#f2a66d', '#ac491d') + lettering('CLoak', 61, 93, 62, '#09131d')
for name, body in [('cloak', light), ('cloak-dark', dark)]:
    (root / f'{name}.svg').write_text(svg(266, 80, body) + '\n')
png('icon.png', svg(100, 100, '<rect width="100" height="100" rx="22" fill="#09131d"/><g transform="translate(10 10)">' + symbol + '</g>'), 512)
png('github.png', svg(306, 112, '<rect width="306" height="112" rx="18" fill="#09131d"/><g transform="translate(20 16)">' + dark + '</g>'), 367)
waves = ''.join(f'<path d="M0 {390+i*6} C370 {100+i*9} 780 {850-i*12} 1280 {210+i*8}" stroke="#79d7f2" stroke-opacity=".21" fill="none"/>' for i in range(42))
png('social.png', svg(1280, 640, '<rect width="1280" height="640" fill="#09131d"/>' + waves +
                      '<g transform="translate(72 80) scale(2.3)">' + dark + '</g>' +
                      lettering('A persistent IRC bouncer in Common Lisp', 36, 88, 325, '#eff6fa')), 1280)
