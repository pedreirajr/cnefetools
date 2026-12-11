**To:** Emi
**Subject:** Re: Proof of RJ-2026-071 (cnefetools)

Dear Emi,

Thank you for the proof. We checked both the HTML and the PDF versions. The
corrections are listed below, and the attached PDF marks items 2 to 6 on
page 12.

**Production error**

1. In the HTML version, the citation box splits the first author's surname
   wrongly ("Junior & Stabile", and `author = {Junior, Jorge Ubirajara Pedreira and ...}`
   in the BibTeX). His surname is the compound "Pedreira Junior", so it should
   read "Pedreira Junior & Stabile", with

   `author = {Pedreira Junior, Jorge Ubirajara and Stabile, Bruno Henrique Mioto}`

   The PDF is correct.

**Request for small factual corrections (page 12, Section 4.4)**

While checking the proof we noticed that a few phrases in the numbered list
describing the interpolation pipeline no longer match the code of the
published package, because they were written before the support for several
municipalities and the `scope` argument were added. This was an oversight on
our part in the final round of revisions, when the text was updated for these
changes but a few details weren't fully carried over. Since the list documents
how the functions work, we think it's important that the final version gets
them right. We know that the proof stage doesn't allow substantive changes, so
we're only asking whether the minimal changes below could be accepted. They
replace a few words and add no new content. If not, we understand and the
text can stay as it is.

2. Step 2: "the tracts of the requested municipalities" → "the tracts of the
   municipalities given by `code_muni` and `scope` (Table 5)"
3. Step 4: "to its enclosing census tract" → "to its enclosing census tract
   within its own municipality"
4. Step 5: "(H3 cell or polygon identifier)" → "(H3 cell, or polygon
   identifier after a second `ST_Within` join of the points to the
   user-supplied polygons)"
5. Step 6: "the user-supplied `sf` polygons are the join target" → "the result
   is joined back to the user-supplied `sf` polygons"
6. Step 7: "fall within at least one target spatial unit" → "fall within the
   H3 grid or within at least one of the polygons"

We accept all the copyediting changes. Author details, affiliations, figures,
tables and references are otherwise correct.

Best regards,

Jorge Ubirajara Pedreira Junior
(on behalf of both authors)

*Attachment:* `RJ-2026-071-proof-annotated.pdf`
