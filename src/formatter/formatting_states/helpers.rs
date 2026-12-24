use super::*;

impl<'i, E, I> FormatState<'i, E, I>
where
    E: ExternalFormatter,
    I: Iterator<Item = (Event<'i>, std::ops::Range<usize>)>,
{
    pub(crate) fn formatter_width(&self) -> Option<usize> {
        self.config
            .max_width
            .map(|w| w.saturating_sub(self.indentation_len()))
    }

    /// Peek at the next Markdown Event
    pub(crate) fn peek(&mut self) -> Option<&Event<'i>> {
        self.events.peek().map(|(e, _)| e)
    }

    /// Peek at the next Markdown Event and it's original position in the input
    pub(crate) fn peek_with_range(&mut self) -> Option<(&Event<'_>, &Range<usize>)> {
        self.events.peek().map(|(e, r)| (e, r))
    }

    /// Check if the next Event is an `Event::End`
    pub(crate) fn is_next_end_event(&mut self) -> bool {
        matches!(self.peek(), Some(Event::End(_)))
    }

    /// Check if we should write newlines and indentation before the next Start Event
    pub(crate) fn check_needs_indent(&mut self, event: &Event<'i>) {
        self.needs_indent = match self.peek() {
            Some(Event::Start(_) | Event::Rule | Event::Html(_) | Event::End(TagEnd::Item)) => true,
            Some(Event::End(TagEnd::BlockQuote)) => matches!(event, Event::End(_)),
            Some(Event::Text(_)) => {
                matches!(event, Event::End(_) | Event::Rule | Event::Start(Tag::Item))
            }
            _ => matches!(event, Event::Rule),
        };
    }

    /// Check if we're formatting a fenced code block
    pub(crate) fn in_fenced_code_block(&self) -> bool {
        matches!(
            self.nested_context.last(),
            Some(Tag::CodeBlock(CodeBlockKind::Fenced(_)))
        )
    }

    /// Check if we're formatting an indented code block
    pub(crate) fn in_indented_code_block(&self) -> bool {
        matches!(
            self.nested_context.last(),
            Some(Tag::CodeBlock(CodeBlockKind::Indented))
        )
    }

    /// Check if we're in an HTML block.
    pub(crate) fn in_html_block(&self) -> bool {
        Some(FormattingContext::HtmlBlock) == self.external_formatter.as_ref().map(|f| f.context())
    }

    // check if we're formatting a table header
    pub(crate) fn in_table_header(&self) -> bool {
        self.nested_context
            .iter()
            .rfind(|tag| **tag == Tag::TableHead)
            .is_some()
    }

    // check if we're formatting a table row
    pub(crate) fn in_table_row(&self) -> bool {
        self.nested_context
            .iter()
            .rfind(|tag| **tag == Tag::TableRow)
            .is_some()
    }

    /// Check if we're formatting a link
    pub(crate) fn in_link_or_image(&self) -> bool {
        matches!(
            self.nested_context.last(),
            Some(Tag::Link { .. } | Tag::Image { .. })
        )
    }

    /// Check if we're in a "paragraph". A `Paragraph` might not necessarily be on the
    /// nested_context stack.
    pub(crate) fn in_paragraph(&self) -> bool {
        Some(FormattingContext::Paragraph) == self.external_formatter.as_ref().map(|f| f.context())
    }

    /// Check if we're formatting in a nested context
    pub(crate) fn is_nested(&self) -> bool {
        !self.nested_context.is_empty()
    }

    /// Get the length of the indentation
    pub(crate) fn indentation_len(&self) -> usize {
        self.indentation.iter().map(|i| i.len()).sum()
    }

    /// Get an exclusive reference to the current buffer we're writing to. That could be the main
    /// rewrite buffer, the code block buffer, the internal table state, or anything else we're
    /// writing to while reformatting
    pub(crate) fn current_buffer(&mut self) -> Option<&mut dyn std::fmt::Write> {
        if self.force_rewrite_buffer {
            tracing::trace!("force_rewrite_buffer");
            Some(&mut self.rewrite_buffer)
        } else if self.in_fenced_code_block() || self.in_indented_code_block() {
            tracing::trace!("code_block_buffer");
            self.external_formatter
                .as_mut()
                .map(|f| f as &mut dyn std::fmt::Write)
        } else if self.in_html_block() {
            tracing::trace!("html_block");
            self.external_formatter
                .as_mut()
                .map(|h| h as &mut dyn std::fmt::Write)
        } else if self.in_table_header() || self.in_table_row() {
            tracing::trace!("table_state");
            self.table_state
                .as_mut()
                .map(|s| s as &mut dyn std::fmt::Write)
        } else if let Some(external_formatter) = self.external_formatter.as_mut() {
            tracing::trace!(context = ?external_formatter.context());
            Some(external_formatter as &mut dyn std::fmt::Write)
        } else {
            tracing::trace!("rewrite_buffer");
            Some(&mut self.rewrite_buffer)
        }
    }

    /// Check if the current buffer we're writting to is empty
    pub(crate) fn is_current_buffer_empty(&self) -> bool {
        if self.in_fenced_code_block() || self.in_indented_code_block() || self.in_html_block() {
            self.external_formatter
                .as_ref()
                .is_some_and(ExternalFormatter::is_empty)
        } else if self.in_table_header() || self.in_table_row() {
            self.table_state.as_ref().is_some_and(|s| s.is_empty())
        } else if let Some(external_formatter) = self.external_formatter.as_ref() {
            external_formatter.is_empty()
        } else {
            self.rewrite_buffer.is_empty()
        }
    }

    pub(crate) fn count_newlines(&self, range: &Range<usize>) -> usize {
        if self.last_position == range.start || self.last_position >= range.end {
            return 0;
        }

        let snippet = if self.last_position < range.start {
            // between two markdown evernts
            &self.input[self.last_position..range.start]
        } else {
            // likely in some nested context
            self.input[self.last_position..range.end].trim_end_matches('\n')
        };

        snippet.chars().filter(|char| *char == '\n').count()
    }

    pub(crate) fn write_indentation(
        &mut self,
        trim_trailing_whiltespace: bool,
    ) -> std::fmt::Result {
        let last_non_complete_whitespace_indent = self
            .indentation
            .iter()
            .rposition(|indent| !indent.chars().all(char::is_whitespace));

        let position = if trim_trailing_whiltespace {
            let Some(position) = last_non_complete_whitespace_indent else {
                // All indents are just whitespace. We don't want to push blank lines
                return Ok(());
            };
            position
        } else {
            self.indentation.len()
        };

        // Temporarily take indentation to work around the borrow checker
        let indentation = std::mem::take(&mut self.indentation);

        for (i, indent) in indentation.iter().take(position + 1).enumerate() {
            let is_last = i == position;

            if is_last && trim_trailing_whiltespace {
                self.write_str(indent.trim())?;
            } else {
                self.write_str(indent)?;
            }
        }
        // Put the indentation back!
        self.indentation = indentation;
        Ok(())
    }

    /// How many lines the output ends, ignoring empty quote lines.
    fn n_newlines_written(&self) -> usize {
        let written = self.rewrite_buffer.trim_end_matches(['\n', '>', ' ']).len();
        count_newlines(&self.rewrite_buffer[written..])
    }

    pub(crate) fn write_newlines(&mut self, max_newlines: usize) -> std::fmt::Result {
        self.write_newlines_inner(max_newlines, false)
    }

    pub(crate) fn write_newlines_no_trailing_whitespace(
        &mut self,
        max_newlines: usize,
    ) -> std::fmt::Result {
        self.write_newlines_inner(max_newlines, true)
    }

    pub(crate) fn write_newlines_inner(
        &mut self,
        max_newlines: usize,
        always_trim_trailing_whitespace: bool,
    ) -> std::fmt::Result {
        if self.is_current_buffer_empty() {
            return Ok(());
        }
        let newlines = self
            .rewrite_buffer
            .chars()
            .rev()
            .take_while(|c| *c == '\n')
            .count();

        let nested = self.is_nested();
        let newlines_to_write = max_newlines.saturating_sub(newlines);
        let next_is_end_event = self.is_next_end_event();
        tracing::trace!(newlines, nested, newlines_to_write, next_is_end_event);

        for i in 0..newlines_to_write {
            let is_last = i == newlines_to_write - 1;

            writeln!(self)?;

            if nested {
                self.write_indentation(!is_last || always_trim_trailing_whitespace)?;
            }
        }
        if !nested {
            self.write_indentation(next_is_end_event || always_trim_trailing_whitespace)?;
        }
        Ok(())
    }

    pub(crate) fn write_newlines_before_code_block(
        &mut self,
        newlines: usize,
    ) -> Result<bool, std::fmt::Error> {
        self.write_block_newlines(newlines)?;
        self.write_indentation_if_needed()
    }

    /// Write `newlines` before a block which indents itself, keeping the blank
    /// lines inside their containers.
    pub(crate) fn write_block_newlines(&mut self, newlines: usize) -> std::fmt::Result {
        // A metadata block or an empty quote line may already have ended lines.
        let newlines = newlines.saturating_sub(self.n_newlines_written());
        for i in 0..newlines {
            self.write_char('\n')?;
            if i + 1 < newlines {
                self.write_indentation(true)?;
            }
        }
        Ok(())
    }

    pub(crate) fn write_newline_after_code_block(
        &mut self,
        empty_code_block: bool,
    ) -> std::fmt::Result {
        if !empty_code_block && !matches!(self.rewrite_buffer.chars().last(), Some('\n')) {
            tracing::trace!(r"Writing an extra `\n` after code block.");
            writeln!(self)?;
        }
        self.write_indentation(false)
    }

    pub(crate) fn write_indentation_if_needed(&mut self) -> Result<bool, std::fmt::Error> {
        match self.rewrite_buffer.chars().last() {
            Some('\n') | None => {
                self.write_indentation(false)?;
                Ok(true)
            }
            _ => Ok(false),
        }
    }

    /// Write the link reference definitions which start before `until`.
    pub(crate) fn rewrite_reference_link_definitions(&mut self, until: usize) -> std::fmt::Result {
        while self
            .reference_links
            .last()
            .is_some_and(|(_, range)| range.start <= until)
        {
            let (text, range) = self.reference_links.pop().expect("we have a value");
            self.write_definition(&text, range)?;
        }
        Ok(())
    }

    /// Write the definitions which belong to the list item ending now, i.e. those
    /// indented more than its marker, so they stay in it.
    pub(crate) fn rewrite_item_definitions(&mut self, item: &Range<usize>) -> std::fmt::Result {
        // The range of an end event is that of the whole block, so take its end.
        let next = match self.events.peek() {
            Some((Event::End(_), range)) => range.end,
            Some((_, range)) => range.start,
            None => self.input.len(),
        };
        let column = |at: usize| at - self.input[..at].rfind('\n').map_or(0, |i| i + 1);
        let marker_column = column(item.start);
        while self.reference_links.last().is_some_and(|(_, range)| {
            item.start < range.start
                && range.start < next
                && column(range.start) > marker_column + 1
        }) {
            let (text, range) = self.reference_links.pop().expect("we have a value");
            self.write_definition(&text, range)?;
        }
        Ok(())
    }

    /// Write out reference links at the end of the file
    pub(crate) fn rewrite_final_reference_links(mut self) -> Result<String, std::fmt::Error> {
        self.rewrite_reference_link_definitions(self.input.len())?;
        Ok(self.rewrite_buffer)
    }

    fn write_definition(&mut self, text: &str, range: Range<usize>) -> std::fmt::Result {
        // A definition cannot interrupt a paragraph, so keep the blank lines.
        let before = self.input[..range.start].trim_end_matches([' ', '\t', '>', '\n']);
        let newlines = count_newlines(&self.input[before.len()..range.start]);
        self.write_newlines(newlines.max(1))?;
        self.write_source_lines(text)?;
        self.last_position = range.end;
        self.needs_indent = true;
        Ok(())
    }

    /// Write `lines` copied from the source, indented like their surroundings.
    pub(crate) fn write_source_lines(&mut self, lines: &str) -> std::fmt::Result {
        self.join_with_indentation(lines, false, false)
    }

    /// Whether the block starting here is better copied than rewritten.
    pub(crate) fn needs_copy(&mut self, tag: &Tag<'i>, range: &Range<usize>) -> bool {
        match tag {
            // A grid table of Pandoc, whose cells may hold code, or
            // LaTeX, whose `_` and `*` are no emphasis.
            Tag::Paragraph => {
                let source = &self.input[range.clone()];
                source.lines().any(crate::verify::is_grid_rule)
                    || (!source.contains("$$")
                        && source
                            .lines()
                            .any(|line| line.trim_start().starts_with("\\begin{")))
            }
            // Pandoc drops any `#` at the end, e.g. of `# C#`, but not of `# C# #`.
            Tag::Heading { attrs, .. } => {
                let source = self.input[range.clone()].trim_end();
                !attrs.is_empty()
                    || (self.config.is_pandoc && source.starts_with('#') && source.ends_with('#'))
            }
            // Spaces at line starts count in these.
            Tag::HtmlBlock => [
                "<pre",
                "</pre",
                "<script",
                "</script",
                "<style",
                "</style",
                "<textarea",
                "</textarea",
            ]
            .iter()
            .any(|tag| self.input[range.clone()].to_ascii_lowercase().contains(tag)),
            // Only the first paragraph would stay in the definition.
            Tag::FootnoteDefinition(_) => {
                !matches!(self.peek(), Some(Event::Start(Tag::Paragraph)))
                    || crate::verify::lines_wo_container(self.input, range)
                        .split('\n')
                        .any(|line| line.trim().is_empty())
            }
            // Definitions before the first block would leave the quote.
            Tag::BlockQuote(_) => {
                let child = match self.events.peek() {
                    Some((Event::End(_), _)) | None => range.end,
                    Some((_, child)) => child.start,
                };
                self.reference_links
                    .last()
                    .is_some_and(|(_, link)| link.start < child)
            }
            // A definition on the line of its list marker would leave the item.
            Tag::List(_) => {
                self.odd_lists.to_copy.contains(&range.start)
                    || self.reference_links.iter().any(|(_, link)| {
                        range.contains(&link.start) && {
                            let before = &self.input[..link.start];
                            let line = &before[before.rfind('\n').map_or(0, |i| i + 1)..];
                            !line.trim_start_matches([' ', '\t', '>']).is_empty()
                        }
                    })
            }
            _ => false,
        }
    }

    /// Copy the block starting here from the source, skipping its events.
    pub(crate) fn copy_block(&mut self, tag: &Tag<'i>, range: &Range<usize>) -> std::fmt::Result {
        // Starting a quote with empty lines already wrote them.
        if self.n_newlines_written() == 0 || self.rewrite_buffer.ends_with('\n') {
            let newlines = self.count_newlines(range);
            self.write_newlines(newlines)?;
        }
        // The text of HTML has all its indentation, which the range may lack.
        let mut html = String::new();
        let mut depth = 1;
        while depth > 0 {
            match self.events.next() {
                Some((Event::Start(_), _)) => depth += 1,
                Some((Event::End(end), _)) => {
                    depth -= 1;
                    if depth == 0 {
                        self.check_needs_indent(&Event::End(end));
                    }
                }
                Some((Event::Html(line), _)) => html.push_str(&line),
                Some(_) => {}
                None => break,
            }
        }
        let lines = match tag {
            Tag::HtmlBlock => {
                // Outside list items, spaces before the block are its own.
                let is_in_item = self.nested_context.contains(&Tag::Item);
                let indentation = match is_in_item || html.starts_with(' ') {
                    true => "",
                    false => crate::verify::spaces_before(self.input, range.start),
                };
                format!("{indentation}{}", html.trim_end_matches('\n'))
            }
            _ => crate::verify::lines_wo_container(self.input, range),
        };
        self.write_source_lines(&lines)?;
        self.copied_until = range.end;
        // Definitions within the block are already copied.
        self.reference_links
            .retain(|(_, link)| link.start < range.start || link.start >= range.end);
        Ok(())
    }

    /// Source of an inline element, joining its lines without container markers.
    pub(crate) fn inline_source(&self, range: &Range<usize>, line_end: &str) -> Cow<'i, str> {
        let source = self.input[range.clone()].trim_end_matches('\n');
        if !source.contains('\n') {
            return source.into();
        }
        crate::verify::lines_wo_container(self.input, range)
            .split('\n')
            .enumerate()
            .map(|(i, line)| match i {
                0 => line,
                _ => line.trim_start_matches([' ', '\t']),
            })
            .join(line_end)
            .into()
    }

    /// Whether we're in a link without a definition, i.e. in plain brackets.
    pub(crate) fn in_unknown_link(&self) -> bool {
        matches!(
            self.nested_context.last(),
            Some(Tag::Link { link_type, .. } | Tag::Image { link_type, .. })
                if matches!(
                    link_type,
                    LinkType::ReferenceUnknown
                        | LinkType::CollapsedUnknown
                        | LinkType::ShortcutUnknown
                )
        )
    }

    /// Write `newlines` before inline content which follows a block.
    pub(crate) fn write_pending_newlines(&mut self, range: &Range<usize>) -> std::fmt::Result {
        if self.needs_indent {
            let newlines = self.count_newlines(range);
            if newlines > 0 {
                self.write_newlines(newlines)?;
                self.needs_indent = false;
            }
        }
        Ok(())
    }

    /// Write the marker of emphasis (`size` 1) or strong emphasis (2) at `range`,
    /// the `fixed` one unless that would merge with markers nearby.
    fn write_marker(
        &mut self,
        range: &Range<usize>,
        fixed: Option<&'static str>,
        size: usize,
    ) -> std::fmt::Result {
        let source = &self.input[range.clone()];
        let inner = source.get(size..source.len() - size).unwrap_or_default();
        let is_delimiter = |c: char| matches!(c, '*' | '_');
        // The text of these links is their label, so its markers must stay.
        let is_label = self.nested_context.iter().any(|tag| {
            matches!(
                tag,
                Tag::Link {
                    link_type: LinkType::Shortcut | LinkType::Collapsed,
                    ..
                }
            )
        });
        let is_crowded = is_label
            || inner.contains('*')
            // Pandoc reads `*a *b* c*` unlike other parsers.
            || (self.config.is_pandoc && (self.emphasis_depth > 0 || inner.contains('_')))
            || inner.starts_with('_')
            // Rather LaTeX or an attribute, e.g. `\hat{x}_1`, `\sum_{i}` or `{target="_blank"}`.
            || (source.starts_with('_')
                && (inner.starts_with('{')
                    || self.input[..range.start].ends_with(['}', ')'])
                    || self.input[..range.start].ends_with("=\"")))
            || inner.ends_with('_')
            || self.input[..range.start].ends_with(is_delimiter)
            || self.input[range.end..].starts_with(is_delimiter);
        match fixed {
            Some(marker) if !is_crowded || source.starts_with(marker) => self.write_str(marker),
            _ => rewrite_marker_with_limit(self.input, range, self, Some(size)),
        }
    }

    pub(crate) fn join_with_indentation(
        &mut self,
        buffer: &str,
        start_with_indentation: bool,
        trim_last_newline: bool,
    ) -> std::fmt::Result {
        tracing::trace!(start_with_indentation, buffer);
        self.force_rewrite_buffer = true;
        let mut lines = buffer.split_inclusive('\n').peekable();
        while let Some(line) = lines.next() {
            let is_last = lines.peek().is_none();
            let is_empty_line = |l: &str| l.trim_end_matches('\n').is_empty();
            let is_next_empty = lines.peek().is_some_and(|l| is_empty_line(l));

            if start_with_indentation {
                self.write_indentation(is_empty_line(line))?;
            }

            if is_last && trim_last_newline && !is_empty_line(line) {
                self.write_str(line.trim_end_matches('\n'))?;
            } else {
                self.write_str(line)?;
            }

            if !is_last && !start_with_indentation {
                self.write_indentation(is_next_empty)?;
            }
        }
        self.force_rewrite_buffer = false;
        Ok(())
    }

    pub(crate) fn new_external_formatted(
        &mut self,
        buffer_type: BufferType,
        capacity: usize,
    ) -> std::fmt::Result {
        self.flush_external_formatted(true)?;
        self.external_formatter = Some(E::new(buffer_type, self.formatter_width(), capacity));
        Ok(())
    }

    pub(crate) fn flush_external_formatted(&mut self, trim_last_newline: bool) -> std::fmt::Result {
        if let Some(external_formatter) = self.external_formatter.take() {
            tracing::debug!("Flushing external formatter.");
            let context = external_formatter.context();
            let external = !matches!(context, FormattingContext::Paragraph);
            match (external, self.rewrite_buffer.chars().last()) {
                (false, _) | (_, Some('\n' | ' ' | '$') | None) => {}
                // Code and HTML blocks should have a `\n` or some sort of
                // indentation before them.
                _ => self.write_str("\n")?,
            }
            let mut buffer = external_formatter.into_buffer();
            if matches!(context, FormattingContext::Paragraph) && self.is_nested() {
                let indent_len = self
                    .indentation
                    .iter()
                    .map(|indent| indent.chars().filter(|c| *c == ' ').count())
                    .sum::<usize>();
                if indent_len > 0 {
                    let mut normalized = String::with_capacity(buffer.len());
                    let mut lines = buffer.split_inclusive('\n');
                    if let Some(first_line) = lines.next() {
                        normalized.push_str(first_line);
                    }
                    for line in lines {
                        let mut line = line;
                        let mut trimmed = 0;
                        while trimmed < indent_len {
                            let Some(stripped) = line.strip_prefix(' ') else {
                                break;
                            };
                            line = stripped;
                            trimmed += 1;
                        }
                        normalized.push_str(line);
                    }
                    buffer = normalized;
                }
            }
            self.join_with_indentation(&buffer, self.needs_indent && external, trim_last_newline)?;
        }
        Ok(())
    }

    pub(crate) fn write_emphasis_marker(&mut self, range: &Range<usize>) -> std::fmt::Result {
        self.write_marker(range, self.config.fixed_emphasis_marker, 1)
    }

    pub(crate) fn write_strong_marker(&mut self, range: &Range<usize>) -> std::fmt::Result {
        self.write_marker(range, self.config.fixed_strong_marker, 2)
    }

    pub(crate) fn write_metadata_block_separator(
        &mut self,
        kind: &MetadataBlockKind,
        range: Range<usize>,
    ) -> std::fmt::Result {
        let newlines = self.count_newlines(&range);
        self.write_newlines(newlines)?;
        let marker = match kind {
            MetadataBlockKind::YamlStyle => "---",
            MetadataBlockKind::PlusesStyle => "+++",
        };
        writeln!(self, "{marker}")
    }
}

/// Count the number of `\n` in a snippet.
pub(crate) fn count_newlines(snippet: &str) -> usize {
    snippet.chars().filter(|char| *char == '\n').count()
}

/// Find some marker that denotes the start of a markdown construct.
/// for example, `**` for bold or `_` for italics.
pub(crate) fn find_marker<'i, P>(input: &'i str, range: &Range<usize>, predicate: P) -> &'i str
where
    P: FnMut(char) -> bool,
{
    let end = if let Some(position) = input[range.start..].chars().position(predicate) {
        range.start + position
    } else {
        range.end
    };
    &input[range.start..end]
}

/// Find some marker, but limit the size
pub(crate) fn rewrite_marker_with_limit<W: std::fmt::Write>(
    input: &str,
    range: &Range<usize>,
    writer: &mut W,
    size_limit: Option<usize>,
) -> std::fmt::Result {
    let marker_char = input[range.start..].chars().next().unwrap();
    let marker = find_marker(input, range, |c| c != marker_char);
    if let Some(mark_max_width) = size_limit {
        writer.write_str(&marker[..mark_max_width])
    } else {
        writer.write_str(marker)
    }
}

/// Finds a marker in the source text and writes it to the buffer
pub(crate) fn rewrite_marker<W: std::fmt::Write>(
    input: &str,
    range: &Range<usize>,
    writer: &mut W,
) -> std::fmt::Result {
    rewrite_marker_with_limit(input, range, writer, None)
}

/// Rewrite a list of h1, h2, h3, h4, h5, h6 classes
pub(crate) fn rewirte_header_classes(classes: Vec<CowStr>) -> Result<String, std::fmt::Error> {
    let item_len = classes.iter().map(|i| i.len()).sum::<usize>();
    let capacity = item_len + classes.len() * 2;
    let mut result = String::with_capacity(capacity);
    for class in classes {
        write!(result, " .{class}")?;
    }
    Ok(result)
}
