use super::*;

impl<'i, E, I> FormatState<'i, E, I>
where
    I: Iterator<Item = (Event<'i>, std::ops::Range<usize>)>,
    E: ExternalFormatter,
{
    pub(crate) fn format_one_event(
        &mut self,
        event: Event<'i>,
        range: Range<usize>,
    ) -> std::fmt::Result {
        let mut last_position = self.input[..range.end]
            .char_indices()
            .rev()
            .find(|(_, char)| !char.is_whitespace())
            .map(|(index, _)| index)
            .unwrap_or(0);
        tracing::debug!(?event, ?range, last_position);

        // Only text right after a line break can be taken for a block marker.
        if !matches!(event, Event::Text(_) | Event::SoftBreak) {
            self.last_was_softbreak = false;
        }

        match event {
            Event::Start(tag) => {
                self.rewrite_reference_link_definitions(range.start)?;
                if self.needs_copy(&tag, &range) {
                    self.copy_block(&tag, &range)?;
                    last_position = self.position_before_quote_markers(range.end);
                } else {
                    last_position = range.start;
                    self.start_tag(tag.clone(), range)?;
                }
            }
            Event::End(ref tag) => {
                // Definitions in a container stay in it.
                match tag {
                    TagEnd::Item => self.rewrite_item_definitions(&range)?,
                    TagEnd::BlockQuote => self.rewrite_reference_link_definitions(range.end - 1)?,
                    _ => {}
                }
                if *tag == TagEnd::FootnoteDefinition {
                    last_position = self.position_before_quote_markers(range.end);
                }
                self.end_tag(*tag, range)?;
                self.check_needs_indent(&event);
            }
            // TODO: Format display math with its own buffer.
            Event::Text(ref parsed_text) => {
                if self
                    .external_formatter
                    .as_ref()
                    .is_some_and(|f| f.context() != FormattingContext::Paragraph)
                {
                    // External formatting. Write the text as is.
                    self.write_str(parsed_text)?;
                } else {
                    last_position = range.end;
                    let starts_with_escape = self.input[..range.start].ends_with('\\');
                    let newlines = self.count_newlines(&range);
                    let text_from_source = &self.input[range];
                    let mut text = if text_from_source.is_empty() {
                        // This seems to happen when the parsed text is whitespace only.
                        // To preserve leading whitespace outside of HTML blocks,
                        // use the parsed text instead.
                        parsed_text.as_ref()
                    } else {
                        text_from_source
                    };

                    if self.in_link_or_image() && self.trim_link_or_image_start {
                        // Trim leading whitespace from reference links or images
                        text = text.trim_start();
                        // Make sure we only trim leading whitespace once
                        self.trim_link_or_image_start = false
                    }

                    // Spaces inside a link which touches a word separate them.
                    let is_apart_after = matches!(
                        self.events.peek(),
                        Some((Event::End(TagEnd::Link | TagEnd::Image), link))
                            if !self.input[link.end..]
                                .starts_with(|c: char| c.is_alphanumeric() || c == '[')
                    );
                    if is_apart_after && !self.in_unknown_link() {
                        text = text.trim_end();
                    }

                    if self.needs_indent {
                        self.write_newlines(newlines)?;
                    }

                    if starts_with_escape || self.needs_escape(text) {
                        // recover escape characters
                        write!(self, "\\{text}")?;
                    } else {
                        write!(self, "{text}")?;
                    }
                    self.check_needs_indent(&event);
                }
            }
            Event::DisplayMath(ref parsed_text) => {
                self.flush_external_formatted(false)?;
                if self.rewrite_buffer.ends_with('\n') {
                    self.write_indentation(false)?;
                }
                self.write_str("$$")?;
                // The buffer would trim these, which show where math is not rendered.
                let n_spaces = parsed_text.len() - parsed_text.trim_start_matches(' ').len();
                self.write_str(&parsed_text[..n_spaces])?;
                self.new_external_formatted(BufferType::DisplayMath, parsed_text.len())?;
                self.write_str(&parsed_text[n_spaces..])?;
                self.flush_external_formatted(false)?;
                self.write_indentation_if_needed()?;
                self.write_str("$$")?;
                self.check_needs_indent(&event);
            }
            Event::Code(_) => {
                // The parser keeps indentation as spaces, so join lines ourselves.
                let line_end = match self.config.max_width {
                    Some(_) => " ",
                    None => "\n",
                };
                self.write_pending_newlines(&range)?;
                let code = self.inline_source(&range, line_end);
                self.write_str(&code)?;
            }
            Event::Html(_) => {
                write!(self, "{}", &self.input[range])?;
            }
            Event::SoftBreak => {
                last_position = range.end;
                if self.in_link_or_image() {
                    let next_is_end = !self.in_unknown_link()
                        && matches!(self.peek(), Some(Event::End(TagEnd::Link | TagEnd::Image)));
                    if self.trim_link_or_image_start || next_is_end {
                        self.trim_link_or_image_start = false
                    } else {
                        write!(self, " ")?;
                    }
                } else {
                    if self.in_paragraph() {
                        self.write_char('\n')?;
                    } else {
                        write!(self, "{}", &self.input[range])?;
                        self.write_indentation(false)?;
                    }

                    self.last_was_softbreak = true;
                }
            }
            Event::HardBreak => {
                write!(self, "{}", &self.input[range])?;
            }
            Event::InlineHtml(_) | Event::InlineMath(_) => {
                let newlines = self.count_newlines(&range);
                if self.needs_indent {
                    self.write_newlines(newlines)?;
                }
                // Lines keep their indentation, but not their quote markers.
                let is_quoted = self
                    .nested_context
                    .iter()
                    .any(|tag| matches!(tag, Tag::BlockQuote(_)));
                let source = match is_quoted {
                    true => crate::verify::lines_wo_container(self.input, &range).into(),
                    false => Cow::from(self.input[range].trim_end_matches('\n')),
                };
                self.write_str(&source)?;
                self.check_needs_indent(&event);
            }
            Event::Rule => {
                let newlines = self.count_newlines(&range);
                self.write_newlines(newlines)?;
                // `---` on the first line would start a metadata block.
                if self.rewrite_buffer.is_empty()
                    && range.start > 0
                    && self.input[range.clone()].starts_with("---")
                {
                    self.rewrite_buffer.push('\n');
                }
                write!(self, "{}", self.input[range].trim_end_matches('\n'))?;
                self.check_needs_indent(&event)
            }
            Event::FootnoteReference(text) => {
                write!(self, "[^{text}]")?;
            }
            // The parser may give the marker of a copied item to later text.
            Event::TaskListMarker(_) if range.start < self.copied_until => {}
            Event::TaskListMarker(done) => {
                if done {
                    // Keep `[X]`. One write, so the paragraph formatter sees it whole.
                    let marker = format!("{} ", &self.input[range]);
                    self.write_str(&marker)?;
                } else {
                    write!(self, "[ ] ")?;
                }
            }
        }
        self.last_position = last_position;
        Ok(())
    }

    /// The last byte of a block ending at `end`, whose range may reach the
    /// quote markers of the next lines.
    fn position_before_quote_markers(&self, end: usize) -> usize {
        let content = self.input[..end].trim_end_matches([' ', '\t', '>', '\r', '\n']);
        content.char_indices().next_back().map_or(0, |(i, _)| i)
    }

    pub(crate) fn start_tag(&mut self, tag: Tag<'i>, range: Range<usize>) -> std::fmt::Result {
        match tag {
            Tag::Paragraph => {
                if self.needs_indent {
                    let newlines = self.count_newlines(&range);
                    self.write_newlines(newlines)?;
                    self.needs_indent = false;
                }
                self.nested_context.push(tag);
                let capacity = (range.end - range.start) * 2;
                self.new_external_formatted(BufferType::Paragraph, capacity)?;
            }
            Tag::Heading {
                level, id, classes, ..
            } => {
                self.header_id_and_classes = Some((id, classes));
                if self.needs_indent {
                    let newlines = self.count_newlines(&range);
                    self.write_newlines(newlines)?;
                    self.needs_indent = false;
                }
                let full_header = self.input[range].trim();

                if full_header.contains('\n') && full_header.ends_with(['=', '-']) {
                    // support for alternative syntax for H1 and H2
                    // <https://www.markdownguide.org/basic-syntax/#alternate-syntax>
                    let last_line = full_header.split('\n').next_back().unwrap_or_default();
                    let header_marker = last_line.trim_start_matches([' ', '\t', '>']).trim_end();
                    self.setext_header.replace(header_marker);
                    // setext header are handled in `end_tag`
                    return Ok(());
                }

                let header = match level {
                    HeadingLevel::H1 => "# ",
                    HeadingLevel::H2 => "## ",
                    HeadingLevel::H3 => "### ",
                    HeadingLevel::H4 => "#### ",
                    HeadingLevel::H5 => "##### ",
                    HeadingLevel::H6 => "###### ",
                };

                let empty_header = full_header
                    .trim_start_matches(header)
                    .trim_end_matches(|c: char| c.is_whitespace() || matches!(c, '#' | '\\'))
                    .is_empty();

                if empty_header {
                    write!(self, "{}", header.trim())?;
                } else {
                    write!(self, "{header}")?;
                }
            }
            Tag::BlockQuote(kind) => {
                // Just in case we're starting a new block quote in a nested context where
                // We alternate indentation levels we want to remove trailing whitespace
                // from the blockquote that we're about to push on top of
                if let Some(indent) = self.indentation.last_mut() {
                    if indent == "> " {
                        *indent = ">".into()
                    }
                }

                let newlines = self.count_newlines(&range);
                if self.needs_indent {
                    self.write_newlines(newlines)?;
                    self.needs_indent = false;
                }

                self.nested_context.push(tag);

                if kind.is_some() {
                    return self.start_alert(range);
                }

                match self.peek_with_range().map(|(e, r)| (e.clone(), r.clone())) {
                    Some((Event::End(TagEnd::BlockQuote), _)) => {
                        // The next event is `End(BlockQuote)` so the current blockquote is empty!
                        write!(self, ">")?;
                        self.indentation.push(">".into());

                        let newlines = count_newlines(self.input[range].trim_end());
                        self.write_newlines(newlines)?;
                    }
                    Some((Event::Start(Tag::BlockQuote(_)), next_range)) => {
                        // The next event is `Start(BlockQuote) so we're adding another level
                        // of indentation.
                        write!(self, ">")?;
                        self.indentation.push(">".into());

                        // Now add any missing newlines for empty block quotes between
                        // the current start and the next start
                        let newlines = count_newlines(
                            self.input
                                .get(range.start..next_range.start)
                                .unwrap_or_default(),
                        );
                        self.write_newlines(newlines)?;
                    }
                    Some((_, next_range)) => {
                        // Now add any missing newlines for empty block quotes between
                        // the current start and the next start
                        let newlines = count_newlines(
                            self.input
                                .get(range.start..next_range.start)
                                .unwrap_or_default(),
                        );

                        self.indentation.push("> ".into());
                        if newlines > 0 {
                            write!(self, ">")?;
                            self.write_newlines(newlines)?;
                        } else {
                            write!(self, "> ")?;
                        }
                    }
                    None => {
                        // Peeking at the next event should always return `Some()` for start events
                        unreachable!("At the very least we'd expect an `End(BlockQuote)` event.");
                    }
                }
            }
            Tag::CodeBlock(ref kind) => {
                let newlines = self.count_newlines(&range);
                let info = match kind {
                    CodeBlockKind::Fenced(info_string) => {
                        self.write_newlines_before_code_block(newlines)?;
                        rewrite_marker(self.input, &range, self)?;

                        self.needs_indent = true;
                        if info_string.is_empty() {
                            writeln!(self)?;
                            None
                        } else {
                            let exclude_fence =
                                self.input[range.clone()].trim_start_matches(['`', '~']);
                            let starts_with_space = exclude_fence
                                .trim_start_matches(['`', '~'])
                                .starts_with(char::is_whitespace);

                            let info_string = exclude_fence
                                .lines()
                                .next()
                                .unwrap_or_else(|| info_string)
                                .trim()
                                .into();

                            if starts_with_space {
                                writeln!(self, " {info_string}")?;
                            } else {
                                writeln!(self, "{info_string}")?;
                            }
                            Some(info_string)
                        }
                    }
                    CodeBlockKind::Indented => {
                        // TODO(ytmimi) support tab as an indent
                        let indentation = &"    "[self.excess_item_indentation().min(4)..];
                        self.indentation.push(indentation.into());
                        if !matches!(self.peek(), Some(Event::End(TagEnd::CodeBlock))) {
                            // Only write the new line before and
                            // the indentation if
                            // this isn't an empty indented code block
                            if !self.write_newlines_before_code_block(newlines)? {
                                self.write_str(indentation)?;
                            }
                        }
                        self.needs_indent = false;
                        None
                    }
                };
                self.new_external_formatted(BufferType::CodeBlock { info }, range.len() * 2)?;
                self.nested_context.push(tag);
            }
            Tag::List(_) => {
                // Right after another list, even where the newlines were counted.
                let min_newlines = usize::from(self.neighbor_marker.is_some());
                let keeps_marker = self.lists.is_empty()
                    && self.neighbor_marker.is_none()
                    && may_continue_text(self.input, range.start, self.config.is_pandoc);
                self.lists.push(ListState {
                    avoid: self.neighbor_marker.take(),
                    marker: None,
                    marker_width: 0,
                    keeps_numbers: self.odd_lists.irregular.contains(&range.start),
                    keeps_marker,
                });
                if self.needs_indent {
                    let newlines = self.count_newlines(&range).max(min_newlines);
                    self.write_newlines(newlines)?;
                    self.needs_indent = false;
                }

                self.nested_context.push(tag);
            }
            Tag::Item => {
                let newlines = self.count_newlines(&range);
                if self.needs_indent && newlines > 0 {
                    self.write_newlines(newlines)?;
                }

                let empty_list_item = match self.events.peek() {
                    Some((Event::End(TagEnd::Item), _)) => true,
                    Some((_, next_range)) => {
                        let snippet = self
                            .input
                            .get(range.start..next_range.start)
                            .unwrap_or_default();
                        // It's an empty list if there are newlines between the list marker
                        // and the next event. For example,
                        //
                        // ```markdown
                        // -
                        //   foo
                        // ```
                        snippet.chars().any(|char| char == '\n')
                    }
                    None => false,
                };

                // We need to push a newline and indentation before the next event if
                // this is an empty list item
                self.needs_indent = empty_list_item;

                let list_marker = self.item_marker(&self.input[range.clone()]);
                tracing::debug!(?list_marker, source = &self.input[range.clone()]);
                let marker_char = list_marker.marker_char();
                match &list_marker {
                    ListMarker::Ordered { number, .. } if empty_list_item => {
                        let zero_padding = list_marker.zero_padding();
                        write!(self, "{zero_padding}{number}{marker_char}")?;
                    }
                    ListMarker::Ordered { number, .. } => {
                        let zero_padding = list_marker.zero_padding();
                        write!(self, "{zero_padding}{number}{marker_char} ")?;
                    }
                    ListMarker::Unordered(_) if empty_list_item => {
                        write!(self, "{marker_char}")?;
                    }
                    ListMarker::Unordered(_) => {
                        write!(self, "{marker_char} ")?;
                    }
                }

                self.nested_context.push(tag);
                let item = crate::verify::lines_wo_container(self.input, &range);
                let has_code_below_text =
                    self.config.is_pandoc && crate::verify::has_fence_below_text(&item);
                let indentation = match self.peek() {
                    Some(Event::Start(Tag::CodeBlock(_) | Tag::HtmlBlock | Tag::TableHead)) => {
                        // Have to use the "correct" indentation if
                        // a code block, HTML block,
                        // or table follows immediately.
                        list_marker.indentation()
                    }
                    // Pandoc needs the fences of its divs and its grid tables right there.
                    _ if item.lines().map(str::trim_start).any(|line| {
                        line.starts_with(":::") || crate::verify::is_grid_rule(line)
                    }) || has_code_below_text =>
                    {
                        list_marker.indentation()
                    }
                    // The usual indentation could change how lists nest here.
                    Some(Event::Start(Tag::List(_)))
                        if !empty_list_item && crate::verify::needs_content_column(&item) =>
                    {
                        list_marker.indentation()
                    }
                    _ => self
                        .config
                        .fixed_indentation
                        .clone()
                        .unwrap_or_else(|| list_marker.indentation()),
                };
                if let Some(list) = self.lists.last_mut() {
                    list.marker_width = list_marker.indentation().len();
                }
                self.indentation.push(indentation);
            }
            Tag::FootnoteDefinition(label) => {
                let newlines = self.count_newlines(&range);
                self.write_newlines(newlines)?;
                write!(self, "[^{label}]: ")?;
            }
            Tag::Emphasis => {
                self.write_pending_newlines(&range)?;
                self.write_emphasis_marker(&range)?;
                self.emphasis_depth += 1;
            }
            Tag::Strong => {
                self.write_pending_newlines(&range)?;
                self.write_strong_marker(&range)?;
            }
            Tag::Strikethrough => {
                self.write_pending_newlines(&range)?;
                rewrite_marker(self.input, &range, self)?;
            }
            Tag::Link { link_type, .. } => {
                let newlines = self.count_newlines(&range);
                if self.needs_indent && newlines > 0 {
                    self.write_newlines(newlines)?;
                    self.needs_indent = false;
                }

                let email_or_auto = matches!(link_type, LinkType::Email | LinkType::Autolink);
                let opener = if email_or_auto { "<" } else { "[" };
                self.write_str(opener)?;
                self.nested_context.push(tag);

                if !self.in_unknown_link()
                    && !self.input[..range.start]
                        .ends_with(|c: char| c.is_alphanumeric() || c == ')')
                    && matches!(self.peek(), Some(Event::Text(_) | Event::SoftBreak))
                {
                    self.trim_link_or_image_start = true
                }
            }
            Tag::Image { .. } => {
                let newlines = self.count_newlines(&range);
                if self.needs_indent && newlines > 0 {
                    self.write_newlines(newlines)?;
                    self.needs_indent = false;
                }

                write!(self, "![")?;
                self.nested_context.push(tag);

                if !self.in_unknown_link()
                    && !self.input[..range.start]
                        .ends_with(|c: char| c.is_alphanumeric() || c == ')')
                    && matches!(self.peek(), Some(Event::Text(_) | Event::SoftBreak))
                {
                    self.trim_link_or_image_start = true
                }
            }
            Tag::Table(ref alignment) => {
                if self.needs_indent {
                    let newlines = self.count_newlines(&range);
                    self.write_newlines(newlines)?;
                    self.needs_indent = false;
                }
                let start = self.rewrite_buffer.len();
                self.table_state
                    .replace(TableState::new(alignment.clone(), start));
                write!(self, "|")?;
                self.indentation.push("|".into());
                self.nested_context.push(tag);
            }
            Tag::TableHead => {
                self.nested_context.push(tag);
            }
            Tag::TableRow => {
                self.nested_context.push(tag);
                if let Some(state) = self.table_state.as_mut() {
                    state.push_row()
                }
            }
            Tag::TableCell => {
                if !matches!(self.peek(), Some(Event::End(TagEnd::TableCell))) {
                    return Ok(());
                }

                if let Some(state) = self.table_state.as_mut() {
                    state.write(String::new().into());
                }
            }
            Tag::HtmlBlock => {
                let newlines = self.count_newlines(&range);
                tracing::trace!(newlines);
                self.flush_external_formatted(false)?;
                self.write_block_newlines(newlines)?;
                self.new_external_formatted(BufferType::HtmlBlock, range.len() * 2)?;
            }
            Tag::MetadataBlock(kind) => {
                self.write_metadata_block_separator(&kind, range)?;
            }
        }
        Ok(())
    }

    /// Start a GitHub alert, whose marker must stay alone on its line.
    fn start_alert(&mut self, range: Range<usize>) -> std::fmt::Result {
        let source = &self.input[range.clone()];
        let marker = source
            .find("[!")
            .and_then(|start| Some(&source[start..=start + source[start..].find(']')?]))
            .expect("an alert has a marker");
        write!(self, "> {marker}")?;
        self.indentation.push("> ".into());
        let next = self.events.peek().map(|(e, r)| (e.clone(), r.start));
        if let Some((event, next_start)) = next {
            if !matches!(event, Event::End(TagEnd::BlockQuote)) {
                let newlines =
                    count_newlines(self.input.get(range.start..next_start).unwrap_or_default());
                self.write_newlines(newlines.max(1))?;
            }
        }
        Ok(())
    }

    /// By how much continuation lines are indented past the content of the
    /// innermost list item, which would add to the content of indented code.
    fn excess_item_indentation(&self) -> usize {
        match (
            self.nested_context.last(),
            self.indentation.last(),
            self.lists.last(),
        ) {
            (Some(Tag::Item), Some(indentation), Some(list)) => {
                indentation.len().saturating_sub(list.marker_width)
            }
            _ => 0,
        }
    }

    /// The marker to write for the list item with this `source`.
    fn item_marker(&mut self, source: &str) -> ListMarker {
        let mut marker = self
            .config
            .list_marker(source)
            .expect("Should be able to parse a list marker");
        // Renderers number from the first item, so repeat its number.
        let list = self.lists.last_mut().expect("an item is in a list");
        if let (ListMarker::Ordered { number, .. }, Some(Tag::List(Some(start)))) =
            (&mut marker, self.nested_context.last())
        {
            if self.config.fixed_number.is_some() {
                *number = match ListMarker::from_str(source) {
                    Ok(ListMarker::Ordered { number, .. }) if list.keeps_numbers => number,
                    _ => *start as usize,
                };
            }
        }
        if let Ok(own_marker) = ListMarker::from_str(source) {
            match (&mut marker, own_marker) {
                (marker @ ListMarker::Ordered { .. }, own_marker)
                    if self.config.is_pandoc && list.keeps_marker =>
                {
                    *marker = own_marker;
                }
                (
                    ListMarker::Ordered { marker, .. },
                    ListMarker::Ordered {
                        marker: own_marker, ..
                    },
                ) if self.config.is_pandoc => *marker = own_marker,
                (ListMarker::Unordered(marker), ListMarker::Unordered(own_marker))
                    if list.keeps_marker =>
                {
                    *marker = own_marker;
                }
                _ => {}
            }
        }
        if list.avoid == Some(marker.marker_char()) {
            marker.switch_marker();
        }
        // e.g. `- ---` would be a thematic break.
        let content = source
            .trim_start()
            .trim_start_matches(|c: char| !c.is_whitespace());
        let first_line = content.lines().next().unwrap_or_default();
        if is_thematic_break(&format!("{}{first_line}", marker.marker_char())) {
            marker.switch_marker();
        }
        list.marker = Some(marker.marker_char());
        marker
    }

    pub(crate) fn end_tag(&mut self, tag: TagEnd, range: Range<usize>) -> std::fmt::Result {
        match tag {
            TagEnd::Paragraph => {
                let popped_tag = self.nested_context.pop();
                debug_assert_eq!(popped_tag, Some(Tag::Paragraph));
                self.flush_external_formatted(true)?;
            }
            TagEnd::Heading(_) => {
                let (fragment_identifier, classes) = self
                    .header_id_and_classes
                    .take()
                    .expect("Should have pushed a header tag");
                if self.rewrite_buffer.ends_with("# ") {
                    self.rewrite_buffer.pop();
                }
                match (fragment_identifier, classes.is_empty()) {
                    (Some(id), false) => {
                        let classes = rewirte_header_classes(classes)?;
                        write!(self, " {{#{id}{classes}}}")?;
                    }
                    (Some(id), true) => {
                        write!(self, " {{#{id}}}")?;
                    }
                    (None, false) => {
                        let classes = rewirte_header_classes(classes)?;
                        write!(self, " {{{}}}", classes.trim())?;
                    }
                    (None, true) => {}
                }

                if let Some(marker) = self.setext_header.take() {
                    self.write_newlines(1)?;
                    write!(self, "{marker}")?;
                }
            }
            TagEnd::BlockQuote => {
                let newlines = self.count_newlines(&range);
                if self.needs_indent && newlines > 0 {
                    // Recover empty block quote lines
                    if let Some(last) = self.indentation.last_mut() {
                        // Avoid trailing whitespace by replacing the last indentation with '>'
                        *last = ">".into()
                    }
                    self.write_newlines(newlines)?;
                }
                let popped_tag = self.nested_context.pop();
                debug_assert_eq!(popped_tag.unwrap().to_end(), tag);

                let popped_indentation = self
                    .indentation
                    .pop()
                    .expect("we pushed a blockquote marker in start_tag");
                if let Some(indentation) = self.indentation.last_mut() {
                    if indentation == ">" {
                        *indentation = popped_indentation
                    }
                }
            }
            TagEnd::CodeBlock => {
                let empty_code_block = self
                    .external_formatter
                    .as_ref()
                    .is_some_and(|f| f.is_empty());
                self.flush_external_formatted(true)?;

                let popped_tag = self.nested_context.pop();
                let Some(Tag::CodeBlock(kind)) = &popped_tag else {
                    unreachable!("Should have pushed a code block start tag");
                };
                match kind {
                    CodeBlockKind::Fenced(_) => {
                        // write closing code fence
                        self.write_newline_after_code_block(empty_code_block)?;
                        rewrite_marker(self.input, &range, self)?;
                    }
                    CodeBlockKind::Indented => {
                        self.indentation
                            .pop()
                            .expect("we added indentation in start_tag");
                    }
                }
            }
            TagEnd::List(_) => {
                let popped_tag = self.nested_context.pop();
                debug_assert_eq!(popped_tag.unwrap().to_end(), tag);
                let list = self.lists.pop().expect("we pushed a list in start_tag");
                if matches!(self.peek(), Some(Event::Start(Tag::List(_)))) {
                    self.neighbor_marker = list.marker;
                }

                // To prevent the next code block from being interpreted as a list we'll add an
                // HTML comment See https://spec.commonmark.org/0.30/#example-308, which states:
                //
                //     To separate consecutive lists of the same type, or to separate a list from an
                //     indented code block that would otherwise be parsed as a subparagraph of the
                //     final list item, you can insert a blank HTML comment
                if let Some(Event::Start(Tag::CodeBlock(CodeBlockKind::Indented))) = self.peek() {
                    self.write_newlines(1)?;
                    writeln!(self, "<!-- Don't absorb code block into list -->")?;
                    write!(self, "<!-- Consider a fenced code block instead -->")?;
                };
            }
            TagEnd::Item => {
                let newlines = self.count_newlines(&range);
                if self.needs_indent && newlines > 0 {
                    self.write_newlines_no_trailing_whitespace(newlines)?;
                }
                let popped_tag = self.nested_context.pop();
                debug_assert_eq!(popped_tag.unwrap().to_end(), tag);
                let popped_indentation = self.indentation.pop();
                debug_assert!(popped_indentation.is_some());

                // if the next event is a Start(Item), then we need to set needs_indent
                self.needs_indent = matches!(self.peek(), Some(Event::Start(Tag::Item)));
            }
            TagEnd::FootnoteDefinition => {}
            TagEnd::Emphasis => {
                self.emphasis_depth -= 1;
                self.write_emphasis_marker(&range)?;
            }
            TagEnd::Strong => {
                self.write_strong_marker(&range)?;
            }
            TagEnd::Strikethrough => {
                rewrite_marker(self.input, &range, self)?;
            }
            TagEnd::Link | TagEnd::Image => {
                let popped_tag = self
                    .nested_context
                    .pop()
                    .expect("Should have pushed a start tag.");
                debug_assert_eq!(popped_tag.to_end(), tag);
                let (link_type, url, title) = match popped_tag {
                    Tag::Link {
                        link_type,
                        dest_url,
                        title,
                        ..
                    }
                    | Tag::Image {
                        link_type,
                        dest_url,
                        title,
                        ..
                    } => (link_type, dest_url, title),
                    _ => unreachable!("Should reach the end of a corresponding tag."),
                };

                let text = &self.input[range.clone()];

                match link_type {
                    LinkType::Inline => self.write_inline_link_tail(&range, &url, &title)?,
                    LinkType::Reference | LinkType::ReferenceUnknown => {
                        let label = crate::links::find_reference_link_label(text);
                        write!(self, "][{label}]")?;
                    }
                    LinkType::Collapsed | LinkType::CollapsedUnknown => write!(self, "][]")?,
                    LinkType::Shortcut | LinkType::ShortcutUnknown => write!(self, "]")?,
                    LinkType::Autolink | LinkType::Email => write!(self, ">")?,
                }
            }
            TagEnd::Table => {
                let popped_tag = self.nested_context.pop();
                debug_assert_eq!(popped_tag.unwrap().to_end(), tag);
                let popped_indentation = self.indentation.pop().expect("we added `|` in start_tag");
                debug_assert_eq!(popped_indentation, "|");
                if let Some(state) = self.table_state.take() {
                    let start = state.start;
                    let n_columns = state.n_columns();
                    let table = state.format()?;
                    let source = crate::verify::lines_wo_indentation(self.input, &range);
                    let rewritten = table.split('\n').map(|row| format!("|{row}")).join("\n");
                    let is_wide = [&source, &rewritten].iter().any(|table| {
                        table
                            .lines()
                            .any(|row| row.chars().count() > PANDOC_COLUMNS)
                    });
                    // Without an empty line between, the parser takes a caption for a row.
                    let has_caption = source
                        .lines()
                        .next_back()
                        .is_some_and(|row| row.starts_with(": ") || row.starts_with("Table:"));
                    if !(self.config.is_pandoc && (is_wide || has_caption))
                        && !crate::verify::has_surplus_cells(&source, n_columns)
                        && crate::verify::same_content(&source, &rewritten)
                    {
                        self.indentation.push(popped_indentation);
                        self.join_with_indentation(&table, false, true)?;
                        self.indentation.pop();
                    } else {
                        self.rewrite_buffer.truncate(start);
                        self.write_source_lines(&source)?;
                    }
                }
            }
            TagEnd::TableRow | TagEnd::TableHead => {
                let popped_tag = self.nested_context.pop();
                debug_assert_eq!(popped_tag.unwrap().to_end(), tag);
            }
            TagEnd::TableCell => {
                if let Some(state) = self.table_state.as_mut() {
                    // We finished formatting this cell. Setup the state to format the next cell
                    state.increment_col_index()
                }
            }
            TagEnd::HtmlBlock => {
                self.flush_external_formatted(true)?;
                self.check_needs_indent(&Event::End(tag));
            }
            TagEnd::MetadataBlock(kind) => {
                self.write_metadata_block_separator(&kind, range)?;
            }
        }
        Ok(())
    }
}

/// Whether `line` is a thematic break.
fn is_thematic_break(line: &str) -> bool {
    ['-', '*', '_'].iter().any(|&mark| {
        line.chars().all(|c| c == mark || c == ' ' || c == '\t')
            && line.chars().filter(|&c| c == mark).count() >= 3
    })
}

/// Whether text can not go on below `line`, a heading or the end of code.
fn is_end_of_block(line: &str) -> bool {
    let line = line.trim_start();
    let heading = line.trim_start_matches('#');
    (heading.len() < line.len() && heading.starts_with(' '))
        || line.starts_with("```")
        || line.starts_with("~~~")
}

/// Pandoc gives the columns of tables with longer lines the widths they have in the source.
const PANDOC_COLUMNS: usize = 72;

/// Whether the list marker at `start` may be plain text to readers which need
/// an empty line before a list, e.g. the `+` of a sum or the `*` of a product.
fn may_continue_text(input: &str, start: usize, is_pandoc: bool) -> bool {
    let Some((before, _)) = input[..start].rsplit_once('\n') else {
        return false;
    };
    let is_blank = |line: &str| line.trim_matches([' ', '\t', '>']).is_empty();
    let above = before.lines().next_back().unwrap_or_default();
    if before.ends_with('\n') || is_blank(above) || is_end_of_block(above) {
        return false;
    }
    let text = before.lines().rev().take_while(|line| !is_blank(line));
    let n_math_marks: usize = text.map(|line| line.matches("$$").count()).sum();
    is_pandoc || input[start..].starts_with('+') || n_math_marks % 2 == 1
}
