# The console's fonts

`console.font` (10x20) and `window.font` (8x16, for Win32 windows) hold a glyph for each character of Unicode's Basic
Multilingual Plane that one of their source fonts has; `../font.lisp` holds the codes 32 to 126 of both for the kernel.
`../tools/mkfont.py` made all three and describes the format. None is to be edited.

| Source | Used for | File | SHA-256 |
|---|---|---|---|
| misc-fixed 10x20, gitlab.freedesktop.org/xorg/font/misc-misc | `console.font`, what it covers but the lambda | `10x20.bdf` | `3480bcb4a20b67fe7fb88e01f179caf781954e642c3a7a77f325de1a435c1208` |
| GNU Unifont 16.0.04, unifoundry.com | everything else in both | `unifont-16.0.04.hex` | `27256eb99d29545aa461e3b318d9fa9eec4b74f2ca8ede53d35e12bf5809fad7` |
| Inconsolata, github.com/google/fonts, `ofl/inconsolata` | `window.font`, what it covers and an 8x16 cell can hold | `Inconsolata[wdth,wght].ttf` | `23ded25b447074d00659392bf9b1123d89df55cb07b0ad9bfef3366d199b5fcb` |

misc-fixed is in the public domain ("Public domain font. Share and enjoy."); its Unicode version is by Markus Kuhn and
others. The other two are used under the SIL Open Font License 1.1, in `OFL.txt`, which also applies to these three files.
Inconsolata is Copyright 2006 The Inconsolata Project Authors. GNU Unifont is Copyright Roman Czyborra,
Paul Hardy and its other contributors; it may also be used under the GNU GPL, version 2 or later, with
the GNU font embedding exception.
