# Applying Michael Ernst's handwritten comments to .tex files

Notes for editing the `.tex` source of a paper, given a scanned printout.
First transcribe the comments, following `ocr-handwriting-notes.md`.

## Workflow

1. Check that the `.tex` source matches the scanned version of the paper.
2. Sort the marks into direct edits, `\todo{...}` comments, and questions.
3. Ask Michael about each ambiguous mark.  Number the questions, and never
   renumber them.  For each question, give the page, the nearby text, and a
   proposed result.
4. Apply the edits, build the paper in a scratch directory, and look at the
   edited pages.

## Editing marks

- A line through text, or an X on a word:  delete the text.
- A line from handwritten words to a point in the text:  insert the words there.
  If the text there is struck out, the words replace it.
- A line from struck-out text that ends without any words:  only delete the text.
- An underline that leads to a comment:  keep the text; the comment is about it.
  An underline can touch the letters and look like a strikethrough.  If the line
  leads to a question about the text, it is probably an underline.
- Circled text with a line to another place:  move the text there.
- A circle around a space, with small arcs:  remove the space.
- Small ticks around a word in a code comment:  add backquotes.
- A bracket in the margin:  the comment applies to the whole bracketed passage.
- After a deletion or a move, fix the capitalization, punctuation, articles, and
  conjunctions.

## `\todo` comments

- Use `\todo{...}` when a comment needs a fact or a decision from an author.
- Do not reword or rewrite prose on your own initiative.  "Rewrite",
  "Repetitive", "Later", and "Could have been said earlier" each become a
  `\todo`.  Make any direct edits that are marked within the same passage.
- When a new code comment duplicates prose, leave the prose alone and add a
  `\todo`.
- Expand Michael's comment lightly into a sentence.  Do not add a name.
- `\todo` does not work within a `Verbatim` environment.  Put it after the
  environment.
- Write `\leavevmode\todo{...}` when the `\todo` directly follows a run-in
  heading, such as a `\subsubsection` in `acmart`.  Without `\leavevmode`, the
  heading turns red.

## Spacing after macros

- A macro that ends with `\xspace` adds a space before `\<...>`.
  Write `\Path{}\<.>\toFileM`, not `\Path\<.>\toFileM`.
- When Michael marks one stray space, fix the same problem throughout the paper.
