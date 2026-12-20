// Emacs-style paragraph filling.
//
// fill_paragraph reflows the paragraph around each cursor so that no line is longer than `fill_column` (unless a single
// word doesn't fit), unfill_paragraph does the opposite and puts the whole paragraph on one line.
//
// A paragraph is a run of non-blank lines sharing the same comment prefix. The prefix is the leading whitespace, followed
// by an optional line comment token for the buffer language (e.g. `//`, `///`, `#`, `--`), a `*` for block comment
// continuation lines, or `>` quotes in markdown/plain text, followed by whitespace. Lines that contain only a prefix
// separate paragraphs. As in Emacs, the first line keeps its own prefix and all following lines use the prefix of the
// second line, which preserves hanging indents.
//
// Without a selection, the whole paragraph containing the cursor is used. With a selection, each paragraph within the
// selected lines is processed separately.

fill_paragraph :: (editor: *Editor, buffer: *Buffer, unfill := false) {
    fill_column := max(get_settings(buffer).fill_column, 1);
    tab_size    := get_buffer_tab_size(buffer);
    syntax      := get_fill_syntax(buffer.lang);
    num_lines   := cast(s32) buffer.line_starts.count - 1;
    if num_lines <= 0 return;

    // Find paragraphs (as line ranges) for all cursors
    ranges: [..] Line_Span;
    ranges.allocator = temp;

    for cursor : editor.cursors {
        if has_selection(cursor) {
            selection  := get_selection(cursor);
            start_line := offset_to_real_line(buffer, selection.start);
            end_line   := offset_to_real_line(buffer, selection.end);
            if end_line > start_line && selection.end == get_real_line_start_offset(buffer, end_line) then end_line -= 1;

            // Split the selected lines into runs of non-blank lines with the same prefix
            run_start := -1;
            run_key   := "";
            for line : start_line..end_line {
                parsed := parse_fill_line(get_real_line_as_string(buffer, line), syntax);
                if run_start >= 0 && (!parsed.text || parsed.key != run_key) {
                    array_add(*ranges, .{ first = xx run_start, last = line - 1 });
                    run_start = -1;
                }
                if run_start < 0 && parsed.text {
                    run_start = line;
                    run_key   = parsed.key;
                }
            }
            if run_start >= 0 then array_add(*ranges, .{ first = xx run_start, last = end_line });
        } else {
            line   := offset_to_real_line(buffer, cursor.pos);
            parsed := parse_fill_line(get_real_line_as_string(buffer, line), syntax);
            if !parsed.text continue;

            first, last := line, line;
            while first > 0 {
                prev := parse_fill_line(get_real_line_as_string(buffer, first - 1), syntax);
                if !prev.text || prev.key != parsed.key break;
                first -= 1;
            }
            while last < num_lines - 1 {
                next := parse_fill_line(get_real_line_as_string(buffer, last + 1), syntax);
                if !next.text || next.key != parsed.key break;
                last += 1;
            }
            array_add(*ranges, .{ first = first, last = last });
        }
    }
    if !ranges return;

    // Sort and merge overlapping ranges (e.g. multiple cursors in the same paragraph)
    quick_sort(ranges, (a: Line_Span, b: Line_Span) -> s64 { return a.first - b.first; });
    merged: [..] Line_Span;
    merged.allocator = temp;
    for ranges {
        if merged.count > 0 && it.first <= merged[merged.count - 1].last {
            last := *merged[merged.count - 1];
            last.last = max(last.last, it.last);
        } else {
            array_add(*merged, it);
        }
    }

    // Compute the new text for each paragraph. Everything is computed against the original buffer contents
    paragraphs: [..] Filled_Paragraph;
    paragraphs.allocator = temp;

    for span : merged {
        para: Filled_Paragraph;
        para.start = get_real_line_start_offset(buffer, span.first);
        para.end   = get_real_line_end_offset(buffer, span.last);
        para.words.allocator      = temp;
        para.new_starts.allocator = temp;

        first_prefix, rest_prefix: string;
        for line : span.first..span.last {
            line_str := get_real_line_as_string(buffer, line);
            parsed   := parse_fill_line(line_str, syntax);
            if line == span.first     then first_prefix = parsed.prefix;
            if line == span.first + 1 then rest_prefix  = parsed.prefix;

            // Split the text into words, remembering where they are in the buffer
            text_offset := get_real_line_start_offset(buffer, line) + cast(s32) (parsed.text.data - line_str.data);
            i := 0;
            while i < parsed.text.count {
                while i < parsed.text.count && is_fill_space(parsed.text[i]) i += 1;
                word_start := i;
                while i < parsed.text.count && !is_fill_space(parsed.text[i]) i += 1;
                if i > word_start then array_add(*para.words, .{ start = text_offset + cast(s32) word_start, count = cast(s32) (i - word_start) });
            }
        }
        if span.first == span.last then rest_prefix = first_prefix;
        if !para.words continue;

        // Lay out the words
        new_text: [..] u8;
        new_text.allocator = temp;

        array_add(*new_text, ..cast([] u8) first_prefix);
        col := num_cols_in_string(first_prefix, tab_size);
        for word : para.words {
            word_str  := get_range_as_string(buffer, .{ start = word.start, end = word.start + word.count });
            word_cols := num_cols_in_string(word_str, tab_size);
            if it_index > 0 {
                if !unfill && col + 1 + word_cols > fill_column {
                    array_add(*new_text, #char "\n");
                    array_add(*new_text, ..cast([] u8) rest_prefix);
                    col = num_cols_in_string(rest_prefix, tab_size);
                } else {
                    array_add(*new_text, #char " ");
                    col += 1;
                }
            }
            array_add(*para.new_starts, cast(s32) new_text.count);
            array_add(*new_text, ..cast([] u8) word_str);
            col += word_cols;
        }
        para.new_text = cast(string) new_text;

        array_add(*paragraphs, para);
    }
    if !paragraphs return;

    // Compute the new cursor positions before editing
    for * cursor : editor.cursors {
        cursor.pos = map_offset_after_fill(paragraphs, cursor.pos);
        cursor.sel = map_offset_after_fill(paragraphs, cursor.sel);
        cursor.col_wanted = -1;
    }

    // Replace the paragraphs
    delta: s32 = 0;
    for para : paragraphs {
        replace_range(buffer, .{ start = para.start + delta, end = para.end + delta }, para.new_text);
        delta += cast(s32) para.new_text.count - (para.end - para.start);
    }

    editor.cursor_moved = true;
}


#scope_file

Line_Span :: struct {
    first, last: s32;
}

Fill_Word :: struct {
    start, count: s32;  // offset in the original buffer
}

Filled_Paragraph :: struct {
    start, end: s32;            // the range being replaced, in the original buffer
    words:      [..] Fill_Word;
    new_starts: [..] s32;       // where each word starts in new_text
    new_text:   string;
}

Fill_Syntax :: struct {
    line_comment: string;
    star_continuation: bool;  // allow ` * ` prefixes for lines inside /* */ comments
    quotes: bool;             // allow `>` prefixes
}

Fill_Line :: struct {
    prefix: string;  // leading whitespace + comment token + whitespace
    key:    string;  // the comment token alone, lines with different keys belong to different paragraphs
    text:   string;  // the rest of the line, with trailing whitespace removed
}

get_fill_syntax :: (lang: Buffer.Lang) -> Fill_Syntax {
    result: Fill_Syntax;

    if lang == {
        case .Jai;    #through;
        case .C;      #through;
        case .Cpp;    #through;
        case .CSharp; #through;
        case .D;      #through;
        case .Dart;   #through;
        case .Glsl;   #through;
        case .Hlsl;   #through;
        case .Golang; #through;
        case .Java;   #through;
        case .Js;     #through;
        case .Json;   #through;
        case .Odin;   #through;
        case .Rust;   #through;
        case .Yang;   #through;
        case .Swift;
            result.line_comment = "//";
            result.star_continuation = true;

        case .Zig;
            result.line_comment = "//";

        case .Css;
            result.star_continuation = true;

        case .Lua; #through;
        case .Luau;
            result.line_comment = "--";

        case .Powershell;   #through;
        case .Python;       #through;
        case .RenPy;        #through;
        case .Shell;        #through;
        case .Focus_Config; #through;
        case .Toml;         #through;
        case .Focus_Theme;
            result.line_comment = "#";

        case .Batch;
            result.line_comment = "rem";

        case .Ini;
            result.line_comment = ";";

        case .Markdown;   #through;
        case .Plain_Text;
            result.quotes = true;
    }

    return result;
}

parse_fill_line :: (line: string, using syntax: Fill_Syntax) -> Fill_Line {
    s := trim_right(line, " \t\r\n");

    i := 0;
    while i < s.count && is_fill_space(s[i]) i += 1;
    token_start := i;
    rest := slice(s, i, s.count - i);

    if line_comment && begins_with(rest, line_comment) {
        i += line_comment.count;
        // Accept things like ///, //!, ##, ;; and --- as the same kind of comment
        last_char := line_comment[line_comment.count - 1];
        if !ascii_is_alpha(last_char) {
            while i < s.count && (s[i] == last_char || (line_comment == "//" && s[i] == #char "!")) i += 1;
        }
    } else if star_continuation && begins_with(rest, "*") && !begins_with(rest, "*/") {
        i += 1;
    } else if quotes {
        while i < s.count && s[i] == #char ">" i += 1;
    }
    token_end := i;

    while i < s.count && is_fill_space(s[i]) i += 1;

    result: Fill_Line;
    result.prefix = slice(s, 0, i);
    result.key    = slice(s, token_start, token_end - token_start);
    result.text   = slice(s, i, s.count - i);
    return result;
}

is_fill_space :: inline (c: u8) -> bool {
    return c == #char " " || c == #char "\t";
}

// Keeps cursors on the same character of the same word, a cursor in the whitespace between words goes to the start of the next word
map_offset_after_fill :: (paragraphs: [] Filled_Paragraph, offset: s32) -> s32 {
    delta: s32 = 0;
    for para : paragraphs {
        if offset < para.start return offset + delta;
        if offset <= para.end {
            first_word := para.words[0];
            if offset <= first_word.start return offset + delta;  // the first line's prefix is preserved as is

            for word, i : para.words {
                if offset < word.start            return para.start + para.new_starts[i] + delta;
                if offset <= word.start + word.count return para.start + para.new_starts[i] + (offset - word.start) + delta;
            }
            return para.start + cast(s32) para.new_text.count + delta;
        }
        delta += cast(s32) para.new_text.count - (para.end - para.start);
    }
    return offset + delta;
}
