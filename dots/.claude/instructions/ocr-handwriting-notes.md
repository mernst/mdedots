# Transcribing Michael Ernst's handwritten comments

Notes for transcribing red-pen comments on scanned documents.
After transcribing the comments, follow one of these files:

- `ocr-handwriting-to-text.md`: write feedback as a text file.
- `ocr-handwriting-to-tex.md`: edit the `.tex` source of a paper.

## Workflow

1. Skim the PDF a few pages at a time to find where the annotations are.
   To find a faint mark, count the red pixels of each page that looks unmarked:
   `magick p-NN.png -fx "r>0.6&&r-g>0.25&&r-b>0.2?1:0" -format "%[fx:int(mean*w*h)]" info:`
2. Render at 200 dpi (1700x2200 px per page) or higher:
   `pdftoppm -r 200 -png file.pdf p`
3. Crop each page into top and bottom halves and read them:
   `magick p-NN.png -crop 1700x1150+0+0 +repage t-NN.png` (top);
   use `+0+1050` for the bottom half.
   For a hard word or an ambiguous mark, render only that region at 400 dpi:
   `pdftoppm -r 400 -f PAGE -l PAGE -x X -y Y -W W -H H -png -singlefile file.pdf out`
4. Mark each uncertain reading with [?].
   Ask Michael about each [?], giving its approximate location on the page.

## Handwriting quirks (all caps, red ink)

- Michael writes in all caps.  As a general rule, use lower case when copying
  Michael's words into a document.
- "I" has serifs and can look like "Z" or "T". So "IS" can look like "ZS" or "I5",
  and "IT" like "ZT".
- "E" often looks like "Σ" or "L". "A" often lacks its crossbar.
- "N" can look like "IV", "W" like "VV", and "?" like "7".
- "D" can look like "11" or "17", so "DUE TO" can look like "11UE TO".
- "H" can look like "U" or "11", and "TH" like "M".
- "Def?" has a slanted D and a crossed f, so it can look like "Near?", "Next?" or
  "Dex?". A short word plus "?" next to a jargon term is probably "Def?".
- "Dispreferences" (things a user does *not* want) is a real word here. Don't
  "correct" it to "display preferences".
- The scan can cut off the end of a word at the edge of the page.  For example,
  "OVERRIDING" can appear as "OVERRIDIN".

## Recurring comments and marks

- **✓ = "Well done."** It is praise, not just "seen" or "OK".
- **"Def?"** = please define this term.
- **"Show"** = give a concrete code example.
- **"Todo"** beside an existing to-do item is a reminder that Michael wrote for
  personal use, not a request.
- **"No" followed by two slanted strokes** = no line break here.
- **"?" at a hyphenated line break** = is this hyphenation proper English?
- Other common comments: "Evidence?", "How?", "Why?", "Vague", "Generic", "Weak",
  "Say earlier", "Later", "Repetitive", "Rewrite", "Inconsistent", "Be specific",
  "Spell out", "Not in abstract", "Out of scope", "buy-in", "Is it?".
- A strikethrough or X through a word means delete it.  A handwritten comment
  can itself be crossed out; ignore such a comment.
