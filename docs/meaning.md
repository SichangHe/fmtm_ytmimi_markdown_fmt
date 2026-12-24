# Keeping the meaning

- Aim: formatting keeps what the document means and is stable when repeated.
- Rewrite from parser events; where that is unsafe, copy the source without
    its container markers (`src/verify.rs`).
    - Tradeoff: copied pieces keep their old layout. Rewriting them too would
        need a writer per construct.
    - Decided before writing (`needs_copy`): blocks whose events lose text,
        e.g. heading attributes, long footnotes, preformatted HTML, items with
        definitions or odd task markers.
    - Decided after writing: tables, link definitions and link destinations are
        parsed again and compared with the source.
- Ordered lists repeat their first number, as renderers only read it; numbers
    neither equal nor consecutive stay.
- A list right after another takes another marker, else they would merge.
- List items are indented by `fixed_indentation`, except where that would move
    a later line into another block; then by the marker's width.
- Not covered: line wrapping is the paragraph formatter's job.
- Test with `tests/meaning.rs`.
