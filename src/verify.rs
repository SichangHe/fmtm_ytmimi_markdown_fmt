//! Check rewrites against the source, to copy the source where they differ.

use super::*;

/// The source of `range` without the block quote markers and list indentation
/// of its containers on continuation lines.
pub(crate) fn lines_wo_container(input: &str, range: &Range<usize>) -> String {
    let line_start = input[..range.start].rfind('\n').map_or(0, |i| i + 1);
    let prefix = &input[line_start..range.start];
    let n_quotes = prefix.matches('>').count();
    let n_indent = strip_quote_markers(prefix, n_quotes).len();
    let mut result = String::with_capacity(range.len());
    for (i, line) in input[range.clone()].trim_end().split('\n').enumerate() {
        if i == 0 {
            result.push_str(line);
            continue;
        }
        let line = strip_quote_markers(line, n_quotes);
        let n_stripped = line
            .bytes()
            .take(n_indent)
            .take_while(|b| matches!(b, b' ' | b'\t'))
            .count();
        result.push('\n');
        result.push_str(&line[n_stripped..]);
    }
    // The last lines may have held only quote markers.
    result.truncate(result.trim_end().len());
    result
}

/// [`lines_wo_container`] without any indentation, for blocks where it does
/// not count.
pub(crate) fn lines_wo_indentation(input: &str, range: &Range<usize>) -> String {
    lines_wo_container(input, range)
        .split('\n')
        .map(|line| line.trim_start_matches([' ', '\t']))
        .join("\n")
}

/// The spaces between the quote markers of a line and the byte at `start`.
pub(crate) fn spaces_before(input: &str, start: usize) -> &str {
    let line_start = input[..start].rfind('\n').map_or(0, |i| i + 1);
    let prefix = &input[line_start..start];
    strip_quote_markers(prefix, prefix.matches('>').count())
}

fn strip_quote_markers(mut line: &str, n_quotes: usize) -> &str {
    for _ in 0..n_quotes {
        let Some(rest) = line.trim_start_matches(' ').strip_prefix('>') else {
            break;
        };
        line = rest.strip_prefix(' ').unwrap_or(rest);
    }
    line
}

/// Whether `a` and `b` hold the same letters and digits and parse alike.
pub(crate) fn same_content(a: &str, b: &str) -> bool {
    let characters = |s: &str| {
        s.chars()
            .filter(|c| c.is_alphanumeric())
            .collect::<String>()
    };
    characters(a) == characters(b) && events(a) == events(b)
}

/// Whether a row of the table has more cells than its header, which would be
/// dropped.
pub(crate) fn has_surplus_cells(table: &str, n_columns: usize) -> bool {
    table.lines().any(|row| {
        let row = row.trim();
        let row = row.strip_prefix('|').unwrap_or(row);
        let mut is_escaped = false;
        let mut n_pipes = 0;
        let mut is_closed = false;
        for c in row.chars() {
            is_closed = c == '|' && !is_escaped;
            n_pipes += usize::from(is_closed);
            // GFM takes any `\\|` as a literal pipe.
            is_escaped = c == '\\';
        }
        n_pipes + usize::from(!is_closed) > n_columns
    })
}

/// Lists which rewriting would break, by where they start.
#[derive(Default)]
pub(crate) struct OddLists {
    /// Ordered lists whose numbers are neither all equal nor consecutive, so
    /// they mean something.
    pub irregular: Vec<usize>,
    /// Lists with a task marker before a block, which would lose the marker.
    pub to_copy: Vec<usize>,
}

pub(crate) fn odd_lists(input: &str) -> OddLists {
    let mut result = OddLists::default();
    // Whether we're at the start of an item with `[ ]`.
    let mut is_after_box = false;
    let mut lists: Vec<(usize, Vec<u64>)> = Vec::new();
    for (event, range) in Parser::new_ext(input, parser_options()).into_offset_iter() {
        if std::mem::take(&mut is_after_box) {
            let is_block = match &event {
                Event::Start(tag) => !matches!(
                    tag,
                    Tag::Paragraph
                        | Tag::Emphasis
                        | Tag::Strong
                        | Tag::Strikethrough
                        | Tag::Link { .. }
                        | Tag::Image { .. }
                ),
                event => *event == Event::Rule,
            };
            if let (true, Some((list, _))) = (is_block, lists.last()) {
                result.to_copy.push(*list);
            }
        }
        match event {
            Event::TaskListMarker(_) => is_after_box = true,
            Event::Start(Tag::List(_)) => lists.push((range.start, Vec::new())),
            Event::Start(Tag::Item) => {
                let content = input[range.clone()]
                    .trim_start()
                    .trim_start_matches(|c: char| !c.is_whitespace())
                    .trim_start();
                is_after_box = ["[ ]", "[x]", "[X]"]
                    .iter()
                    .any(|marker| content.starts_with(marker));
                let digits = input[range]
                    .trim_start()
                    .split(|c: char| !c.is_ascii_digit())
                    .next()
                    .and_then(|digits| digits.parse().ok());
                if let (Some((_, numbers)), Some(number)) = (lists.last_mut(), digits) {
                    numbers.push(number);
                }
            }
            Event::End(TagEnd::List(_)) => {
                if let Some((start, numbers)) = lists.pop() {
                    let steps_by = |step| numbers.windows(2).all(|pair| pair[0] + step == pair[1]);
                    if !steps_by(0) && !steps_by(1) {
                        result.irregular.push(start);
                    }
                }
            }
            _ => {}
        }
    }
    result
}

/// Whether code starts right below text, which Pandoc only sees at the item's column.
pub(crate) fn has_fence_below_text(item: &str) -> bool {
    let lines = item.lines().map(str::trim);
    lines.clone().zip(lines.skip(1)).any(|(above, line)| {
        !above.is_empty() && (line.starts_with("```") || line.starts_with("~~~"))
    })
}

/// Whether `line` is a border of a Pandoc grid table.
pub(crate) fn is_grid_rule(line: &str) -> bool {
    line.starts_with("+--") || line.starts_with("+==")
}

/// Whether the list `item`, which starts with a list on its marker line, must
/// indent its lines by its marker's width: with more, a later line could move
/// into the inner list's first item, if that list is unordered.
pub(crate) fn needs_content_column(item: &str) -> bool {
    let mut depth = 0;
    let mut n_inner_blocks_and_items = 0;
    let mut is_unordered = false;
    for event in Parser::new_ext(item, parser_options()) {
        match event {
            Event::Start(tag) => {
                // Depth 2 holds the outer item's blocks and 3 the inner items.
                if depth == 2 || (depth == 3 && matches!(tag, Tag::Item)) {
                    n_inner_blocks_and_items += 1;
                }
                if depth == 2 && n_inner_blocks_and_items == 1 {
                    is_unordered = tag == Tag::List(None);
                }
                depth += 1;
            }
            Event::End(_) => depth -= 1,
            _ => {}
        }
    }
    // The inner list and its first item make 2.
    is_unordered && n_inner_blocks_and_items > 2
}

/// Events of `markdown`, with neighboring texts merged.
fn events(markdown: &str) -> Vec<Event<'_>> {
    let mut result: Vec<Event> = Vec::new();
    for event in Parser::new_ext(markdown, parser_options()) {
        match (result.last_mut(), event) {
            (Some(Event::Text(text)), Event::Text(next)) => *text = format!("{text}{next}").into(),
            (_, event) => result.push(event),
        }
    }
    result
}

/// All extensions except smart punctuation.
pub(crate) fn parser_options() -> Options {
    Options::all() - Options::ENABLE_SMART_PUNCTUATION
}

/// Whether `tail`, e.g. `](url "title")`, gives a link this `url` and `title`.
pub(crate) fn is_link_tail(tail: &str, url: &str, title: &str) -> bool {
    let link = format!("[a{tail}");
    Parser::new_ext(&link, parser_options()).any(|event| {
        matches!(
            event,
            Event::Start(Tag::Link { dest_url, title: t, .. })
                if dest_url.as_ref() == url && t.as_ref() == title
        )
    })
}

/// Text of each link reference definition, including repeated ones which the
/// parser ignores, the last in the file first.
pub(crate) fn reference_definitions(input: &str) -> Vec<(String, Range<usize>)> {
    let mut definitions: Vec<(String, Range<usize>)> = Vec::new();
    let mut remaining = input.to_owned();
    // Whether the definitions found now repeat an earlier label.
    let mut is_repeated = false;
    loop {
        let parser = Parser::new_ext(&remaining, parser_options());
        let found = parser
            .reference_definitions()
            .iter()
            .map(|(label, definition)| {
                let span = definition.span.clone();
                let title = definition.title.as_deref();
                let text = match is_repeated {
                    true => lines_wo_indentation(input, &span),
                    false => rewrite_definition(input, &span, label, &definition.dest, title),
                };
                (text, span)
            })
            .collect::<Vec<_>>();
        if found.is_empty() {
            break;
        }
        // Blank them out to find the definitions they shadow.
        let mut bytes = std::mem::take(&mut remaining).into_bytes();
        for (_, span) in &found {
            for byte in &mut bytes[span.clone()] {
                if *byte != b'\n' {
                    *byte = b' ';
                }
            }
        }
        remaining = String::from_utf8(bytes).expect("replaced whole spans with spaces");
        definitions.extend(found);
        is_repeated = true;
    }
    definitions.sort_by_key(|(_, span)| std::cmp::Reverse(span.start));
    definitions
}

/// Normalize a definition on one line, or copy it if that would change it.
fn rewrite_definition(
    input: &str,
    span: &Range<usize>,
    label: &str,
    dest: &str,
    title: Option<&str>,
) -> String {
    let source = lines_wo_indentation(input, span);
    let recovered = links::recover_escaped_link_destination_and_title(
        &input[span.clone()],
        label,
        title.is_some(),
    );
    if let Some((url, recovered_title)) = recovered {
        let url = links::format_link_url(&url, true);
        let label = label.trim();
        let text = match recovered_title {
            Some((t, ')')) => format!("[{label}]: {url} ({t})"),
            Some((t, quote)) => format!("[{label}]: {url} {quote}{t}{quote}"),
            None => format!("[{label}]: {url}"),
        };
        let is_same = {
            let parser = Parser::new_ext(&text, parser_options());
            let definitions = parser.reference_definitions();
            definitions.get(label).is_some_and(|d| {
                d.dest.as_ref() == dest && d.title.as_deref() == title && d.span.len() == text.len()
            })
        };
        let characters = |s: &str| {
            s.chars()
                .filter(|c| c.is_alphanumeric())
                .collect::<String>()
        };
        // A destination without letters or digits looks like something else
        // without its `<>`.
        let is_bare = source.contains('<') && !url.contains(char::is_alphanumeric);
        if is_same && !is_bare && characters(&text) == characters(&source) {
            return text;
        }
    }
    source
}
