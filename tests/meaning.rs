//! Formatting keeps what a document means.
// 🧑 "Harden fmtm, fmtt, etc."

use fmtm_ytmimi_markdown_fmt::{Config, MarkdownFormatter};

#[track_caller]
fn check(input: &str, expected: &str) {
    let format = |text: &str| {
        MarkdownFormatter::with_config(Config::sichanghe_opinion())
            .format(text)
            .expect("formatting won't fail")
    };
    assert_eq!(format(input), expected);
    assert_eq!(format(expected), expected);
}

#[track_caller]
fn keep(input: &str) {
    check(input, input);
}

#[test]
fn ordered_list_keeps_its_start() {
    check("4. a\n5. b\n", "4. a\n4. b\n");
    check("0) a\n", "0. a\n");
    check("1. a\n2. b\n", "1. a\n1. b\n");
}

#[test]
fn neighboring_lists_stay_apart() {
    check("- a\n\n* b\n\n+ c\n", "- a\n\n+ b\n\n- c\n");
    check("1. a\n\n1) b\n", "1. a\n\n1) b\n");
}

#[test]
fn alert_marker_stays_on_its_line() {
    keep("> [!NOTE]\n> text\n");
    keep("> [!Tip]\n> - item\n");
}

#[test]
fn repeated_and_nested_definitions_stay() {
    keep("[a]\n\n[a]: /one\n[a]: /two\n");
    keep("- a\n- b\n\n    [ref]: /url\n- d\n");
    keep("> [a]: /url\n");
}

#[test]
fn surplus_cells_and_heading_attributes_stay() {
    keep("| a |\n| --- |\n| b | c |\n");
    keep("# Title {key=value}\n");
}

#[test]
fn task_marker_keeps_its_case() {
    keep("- [X] done\n");
    keep("- [x] done\n\n- [ ] **not** yet\n");
}

#[test]
fn footnote_keeps_its_paragraphs() {
    keep("a[^1]\n\n[^1]: one\n\n    two\n");
}

#[test]
fn code_is_copied() {
    keep("- a\n\n    ```\n    x\n      \n    y\n    ```\n");
    check("`a\n   b`\n", "`a b`\n");
    check("> `a\n> b`\n", "> `a b`\n");
}

#[test]
fn unknown_link_keeps_its_spaces() {
    keep("[ {\"a\": 1} ]\n");
}

#[test]
fn odd_definitions_do_not_panic() {
    keep("[é  é]: /u\n");
}

#[test]
fn blank_line_before_a_block_stays_in_its_quote() {
    keep("> a\n>\n> ```\n> b\n> ```\n");
}

#[test]
fn indented_code_in_a_list_keeps_its_indentation() {
    check("- a\n\n      b\n", "- a\n\n      b\n");
    check("10. a\n\n        b\n", "10. a\n\n        b\n");
}

#[test]
fn no_escape_in_the_middle_of_a_line() {
    check("a\n`b`- c\n", "a `b`- c\n");
}

#[test]
fn list_on_the_marker_line_keeps_its_nesting() {
    keep("- - a\n  - b\n");
}

#[test]
fn text_after_a_rule_in_a_tight_item_keeps_its_line() {
    check("- a\n  ***\n  b\n", "- a\n    ***\n    b\n");
}

#[test]
fn definition_first_in_a_quote_or_item_stays_there() {
    keep("> [a]: /url\n>\n> [a]\n");
    keep("- [a]: /url\n\n  [a]\n");
}

#[test]
fn emphasis_markers_do_not_merge() {
    keep("foo _*_\n");
    check("*_a_*\n", "*_a_*\n");
    check("_a_ __b__\n", "*a* **b**\n");
}

#[test]
fn emphasis_after_a_block_starts_its_line() {
    keep("- <!-- a -->*b*\n  *c*\n");
}

#[test]
fn preformatted_html_stays() {
    keep("<pre>\n  a\n     b\n</pre>\n");
}

#[test]
fn trailing_metadata_block_does_not_grow() {
    keep("+++\nt = 1\n+++\n");
}

#[test]
fn code_after_metadata_keeps_its_blank_lines() {
    keep("---\na: 1\n---\n\n```\n```\n");
}

#[test]
fn surplus_cells_of_punctuation_stay() {
    keep("| a |\n|---|\n| 1 | --> |\n");
}

#[test]
fn odd_and_repeated_definitions_keep_their_brackets() {
    keep("[a]: x\n[a]: <-->\n");
    keep("[a]: <.> \"-\"\n");
}

#[test]
fn meaningful_list_numbers_stay() {
    keep("1984. Orwell\n2001. Clarke\n1969. Le Guin\n");
    check("2. a\n2. b\n", "2. a\n2. b\n");
    check("2. a\n3. b\n", "2. a\n2. b\n");
}

#[test]
fn display_math_keeps_its_first_space() {
    keep("$$ x = 1 $$\n");
}

#[test]
fn list_on_the_marker_line_keeps_the_usual_indentation_when_safe() {
    check(
        "- 1. long text which is long enough to be wrapped because it goes on and on and on\n",
        "- 1. long text which is long enough to be wrapped because it goes on and on\n        \
            and on\n",
    );
}

#[test]
fn closing_preformatted_tag_keeps_its_indentation() {
    keep("> 2. <pre>\n>     a\n>   </pre>\n");
}

#[test]
fn emphasis_in_a_link_label_stays() {
    keep("[_a_]\n\n[_a_]: /url\n");
}

#[test]
fn leading_rule_is_no_metadata() {
    keep("\n---\n\n---\n");
}

#[test]
fn space_between_touching_links_stays() {
    keep("[a, ](/u)[b](/u)\n");
}

#[test]
fn display_math_in_an_item_keeps_the_item() {
    check(
        "- a\n    $$\n    $$\n    - b\n",
        "- a $$\n    $$\n    - b\n",
    );
}

#[test]
fn neighboring_lists_in_a_quote_keep_their_lines() {
    check("> - a\n> * b\n", "> - a\n> + b\n");
}

#[test]
fn task_marker_before_a_block_stays() {
    keep("- [ ] ***\n");
}

#[test]
fn rule_in_an_item_stays_a_rule() {
    check("+ ---\n", "+ ---\n");
}

#[test]
fn copied_block_keeps_its_quote_whole() {
    keep("> [^1]: A note\n>\n>     and more\n>\n> text\n");
    keep("> - [ ] ***\n>\n> text\n");
}

#[test]
fn footnote_ending_in_a_wide_character_does_not_panic() {
    keep("[^1]: 。\n\ntext\n");
}

#[test]
fn quote_starting_with_an_empty_line_does_not_grow() {
    check(">\n> \n>     a\n", ">\n>\n>     a\n");
}

#[test]
fn copied_block_after_an_empty_quote_line_does_not_move() {
    keep(">\n>\n> - [ ] ***\n");
}

#[test]
fn sign_below_text_stays() {
    keep("The offset is\n+ 5 degrees.\n");
    check("$$\na = b\n* c\n$$\n", "$$ a = b\n* c $$\n");
    check("# A\n+ b\n", "# A\n- b\n");
    check("a\n\n+ b\n", "a\n\n- b\n");
    check("a\n* b\n", "a\n- b\n");
}

#[test]
fn grid_table_of_pandoc_stays() {
    keep("- a\n\n  +----+\n  | `a |\n  | b` |\n  +----+\n");
}
