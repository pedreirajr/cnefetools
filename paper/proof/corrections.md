# Corrections to the proof of RJ-2026-071

cnefetools: Access and Analysis of Brazilian CNEFE Address Data in R
(Jorge Ubirajara Pedreira Junior and Bruno Henrique Mioto Stabile)

Page numbers refer to the proof PDF. Items 2 to 6 are also marked in
`RJ-2026-071-proof-annotated.pdf` (struck-through text with the replacement
in the right margin).

## Production error

1. **HTML version, citation box ("Cite as" and BibTeX).** The surname of the
   first author is split wrongly. His surname is the compound "Pedreira
   Junior", but the page shows "Junior & Stabile" and
   `author = {Junior, Jorge Ubirajara Pedreira and ...}`. It should read
   "Pedreira Junior & Stabile", with this author field:

   ```bibtex
   author = {Pedreira Junior, Jorge Ubirajara and Stabile, Bruno Henrique Mioto},
   ```

   The PDF and the in-text citations ("Pedreira Junior et al.") are correct.

## Requested factual corrections (page 12, Section 4.4)

The numbered list that describes the interpolation pipeline was written before
the multi-municipality support and the `scope` argument were added, and a few
phrases no longer match the code of the published package (cnefetools 0.4.0).
This was an oversight on our part in the final round of revisions, when the text
was updated for these changes but a few details weren't fully carried over. Since the list
documents how the functions work, we think it's important that the final
version gets them right, so we ask, if possible, for the minimal changes below. They replace a few words
and add no new content. If they go beyond what the proof stage allows, we
understand and the text can stay as it is.

2. **Step 2 (Census tract geometry), line 1.**
   Current: "the tracts of the requested municipalities, read from the state asset ..."
   Corrected: "the tracts of the municipalities given by `code_muni` and `scope` (Table 5), read from the state asset ..."
   Reason: with `scope = "geom"`, the tracts of neighboring municipalities are also read (as Table 5 already states).

3. **Step 4 (Spatial join and allocation), lines 1–2.**
   Current: "... matches each dwelling point to its enclosing census tract."
   Corrected: "... matches each dwelling point to its enclosing census tract within its own municipality."
   Reason: with several municipalities, a point is kept only with the tracts of its own municipality.

4. **Step 5 (Aggregation), lines 1–2.**
   Current: "grouped by target spatial unit (H3 cell or polygon identifier)."
   Corrected: "grouped by target spatial unit (H3 cell, or polygon identifier after a second `ST_Within` join of the points to the user-supplied polygons)."
   Reason: the join of the points to the user polygons runs in DuckDB, and the list did not mention it.

5. **Step 6 (Materialization and output), last sentence.**
   Current: "For `tracts_to_polygon()`, the user-supplied `sf` polygons are the join target."
   Corrected: "For `tracts_to_polygon()`, the result is joined back to the user-supplied `sf` polygons."
   Reason: follows from item 4. The step in R only attaches the aggregated values to the polygons.

6. **Step 7 (Diagnostics), last sentence.**
   Current: "Stage 2 reports the share of allocated CNEFE points that fall within at least one target spatial unit."
   Corrected: "Stage 2 reports the share of allocated CNEFE points that fall within the H3 grid or within at least one of the polygons."
   Reason: for H3 the report now measures the points inside the grid built from `code_muni`.

## Copyediting

We have read the copyediting changes (commas, "does not" for "doesn't",
"ad hoc", "data are", etc.) and accept all of them. Author names,
affiliations, ORCIDs, figures, tables and references in the PDF are correct.
