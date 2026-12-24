use pulldown_cmark::MetadataBlockKind;

use super::*;

mod formatting_states;

pub(crate) use formatting_states::FormatState;

impl<E> MarkdownFormatter<E>
where
    E: ExternalFormatter,
{
    /// Format Markdown input
    ///
    /// ```rust
    /// # use fmtm_ytmimi_markdown_fmt::MarkdownFormatter;
    /// let formatter = MarkdownFormatter::default();
    /// let input = "   #  Header! ";
    /// let rewrite = formatter.format(input).unwrap();
    /// assert_eq!(rewrite, String::from("# Header!"));
    /// ```
    pub fn format(self, input: &str) -> Result<String, std::fmt::Error> {
        // callback that will always revcover broken links
        let mut callback = |broken_link| {
            tracing::trace!("found boken link: {broken_link:?}");
            Some(("".into(), "".into()))
        };

        let parser = Parser::new_with_broken_link_callback(
            input,
            verify::parser_options(),
            Some(&mut callback),
        );
        let reference_links = verify::reference_definitions(input);

        let iter = parser
            .into_offset_iter()
            .all_loose_lists()
            .all_sequential_blocks();

        let fmt_state = <FormatState<E, _>>::new(input, self.config, iter, reference_links);
        fmt_state.format()
    }
}
