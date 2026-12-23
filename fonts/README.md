# The console's fonts

`console.font` holds a glyph for each character of Unicode's Basic Multilingual Plane that one of
these fonts has; `../font.lisp` holds the codes 32 to 126 for the kernel. `../tools/mkfont.py` made
both and describes the format. Neither is to be edited.

| Source | Used for | File | SHA-256 |
|---|---|---|---|
| Inconsolata, github.com/google/fonts, `ofl/inconsolata` | what it covers and an 8x16 cell can hold | `Inconsolata[wdth,wght].ttf` | `23ded25b447074d00659392bf9b1123d89df55cb07b0ad9bfef3366d199b5fcb` |
| GNU Unifont 16.0.04, unifoundry.com | everything else | `unifont-16.0.04.hex` | `27256eb99d29545aa461e3b318d9fa9eec4b74f2ca8ede53d35e12bf5809fad7` |

Both are used under the SIL Open Font License 1.1, in `OFL.txt`, which also applies to these two files.
Inconsolata is Copyright 2006 The Inconsolata Project Authors. GNU Unifont is Copyright Roman Czyborra,
Paul Hardy and its other contributors; it may also be used under the GNU GPL, version 2 or later, with
the GNU font embedding exception.
