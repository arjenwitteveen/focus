// Completes the word to the left of each cursor using other words from the open buffers.
// Only the part of the word on the left of the cursor is used as the prefix, the rest is left as is.
// When repeated, cycles through all possible completions of the originally typed prefix.
// Returns false if there's nothing to complete, so that the caller can do something else instead (see `complete_word_or_*` actions).
complete_word :: (editor: *Editor, buffer: *Buffer) -> completed: bool {
    if can_continue_word_completion(editor, buffer) {
        // Go back to the original prefixes, so that we search the original text and all attempts together are just one undo step
        undo(editor, buffer);
        resize(*buffer.cursors, editor.cursors.count);
        for * cursor, i : buffer.cursors { cursor.* = editor.cursors[i]; }
    } else if !start_word_completion(editor, buffer) {
        return false;
    }

    select_next_word_completions(editor, buffer);

    found_any := false;
    for word_completion.prefixes { if it.words { found_any = true; break; } }
    if !found_any {
        reset_word_completion();
        return false;
    }

    offset_delta: s32 = 0;
    for * cursor : editor.cursors {
        cursor.pos += offset_delta;

        prefix_index := word_completion.cursor_prefixes[it_index];
        if prefix_index >= 0 && word_completion.prefixes[prefix_index].words {
            using word_completion.prefixes[prefix_index];
            suffix := slice(words[selected], prefix.count, words[selected].count - prefix.count);
            insert_string_at_offset(buffer, cursor.pos, suffix);
            cursor.pos   += cast(s32) suffix.count;
            offset_delta += cast(s32) suffix.count;
        }

        cursor.sel = cursor.pos;
        cursor.col_wanted = -1;
    }

    word_completion.editor_id = editor.id;
    word_completion.buffer_id = buffer.id;
    word_completion.num_undos = buffer.undos.count + 1;  // our edits will be put in a new group right after this action

    editor.cursor_moved = true;
    return true;
}

reset_word_completion :: () {
    using word_completion;
    for prefixes {
        for word : it.words  free(word);
        array_free(it.words);
        free(it.prefix);
    }
    array_reset_keeping_memory(*prefixes);
    array_reset_keeping_memory(*cursor_prefixes);
    editor_id = -1;
    buffer_id = -1;
}

#scope_file

// We can only continue if nothing has changed since the last completion
can_continue_word_completion :: (editor: *Editor, buffer: *Buffer) -> bool {
    using word_completion;
    if editor_id != editor.id || buffer_id != buffer.id          return false;
    if buffer.edits.count || buffer.undos.count != num_undos     return false;
    for editor.cursors { if has_selection(it)                    return false; }
    return cursors_match(editor.cursors, peek(buffer.undos).cursors_after);
}

start_word_completion :: (editor: *Editor, buffer: *Buffer) -> success: bool {
    reset_word_completion();

    for editor.cursors { if has_selection(it) return false; }

    for cursor : editor.cursors {
        prefix_index := -1;
        defer array_add(*word_completion.cursor_prefixes, prefix_index);

        prefix := get_range_as_string(buffer, .{ start = get_word_start_offset(buffer, cursor.pos), end = cursor.pos });
        if !prefix continue;

        for word_completion.prefixes { if it.prefix == prefix { prefix_index = it_index; break; } }
        if prefix_index < 0 {
            prefix_index = word_completion.prefixes.count;
            array_add(*word_completion.prefixes, .{ prefix = copy_string(prefix) });
        }
    }

    return word_completion.prefixes.count > 0;
}

// Expects the buffer to contain the original prefixes. Words are searched for one at a time, so that we don't have to scan all buffers upfront.
select_next_word_completions :: (editor: *Editor, buffer: *Buffer) {
    // Distance is always measured from the main cursor, so that cursors with the same prefix get the same completion
    main_cursor_pos := editor.cursors[editor.main_cursor].pos;
    origin := Offset_Range.{ start = get_word_start_offset(buffer, main_cursor_pos), end = main_cursor_pos };

    for * word_completion.prefixes {
        if !it.found_all_words && it.selected == it.words.count - 1 {
            word := find_word_completion(buffer, origin, it.prefix, it.words, to_view(editor.cursors));
            if word then array_add(*it.words, copy_string(word)); else it.found_all_words = true;
        }
        it.selected = ifx it.selected + 1 < it.words.count then it.selected + 1 else 0;
    }
}

get_word_start_offset :: (buffer: Buffer, offset: s32) -> s32 {
    start := offset;
    while start > 0 {
        prev := prev_char_offset(buffer.bytes, start);
        if !is_word_char(get_char_at_offset(buffer, prev)) break;
        start = prev;
    }
    return start;
}

find_word_completion :: (active_buffer: Buffer, origin: Offset_Range, prefix: string, words_to_skip: [] string, cursors: [] Cursor) -> string /* view into a buffer */ {
    word := find_closest_word_with_prefix(active_buffer, origin, prefix, words_to_skip, cursors);
    if word return word;

    // NOTE: `open_buffers` contains all files in the workspace, but we're only interested in those which the user has open
    for buffer_id : most_recent_buffers {
        if buffer_id == active_buffer.id continue;
        word = find_closest_word_with_prefix(get_buffer(buffer_id), .{}, prefix, words_to_skip, .[]);
        if word return word;
    }

    // Some open editors might not have been activated yet
    for * buffer : open_buffers {
        if buffer.num_editors_open == 0 || buffer.id == active_buffer.id continue;
        if array_find(most_recent_buffers, buffer.id) || num_editors_for_buffer_in_the_tree(buffer.id) == 0 continue;
        word = find_closest_word_with_prefix(buffer, .{}, prefix, words_to_skip, .[]);
        if word return word;
    }

    return "";
}

// Finds the word closest to `origin` which is longer than the prefix. Prefers the word on the left if distances are equal.
// Words with a cursor inside are skipped, because they are being edited.
find_closest_word_with_prefix :: (buffer: Buffer, origin: Offset_Range, prefix: string, words_to_skip: [] string, cursors: [] Cursor) -> string /* view into the buffer */ {
    if buffer.binary return "";

    get_matching_word :: (buffer: Buffer, offset: s32, prefix: string, words_to_skip: [] string, cursors: [] Cursor) -> string #expand {
        prefix_end := offset + cast(s32) prefix.count;
        if buffer.bytes[offset] != prefix[0] || prefix_end >= buffer.bytes.count return "";
        if get_range_as_string(buffer, .{ offset, prefix_end }) != prefix        return "";
        if get_word_start_offset(buffer, offset) != offset                       return "";

        end := prefix_end;
        while end < buffer.bytes.count && is_word_char(get_char_at_offset(buffer, end))  end = next_char_offset(buffer.bytes, end);
        if end == prefix_end return "";
        for cursors { if it.pos > offset && it.pos < end return ""; }

        word := get_range_as_string(buffer, .{ offset, end });
        return ifx array_find(words_to_skip, word) then "" else word;
    }

    closest: string;
    search_end := buffer.bytes.count;

    offset := origin.start - 1;
    while offset >= 0 {
        word := get_matching_word(buffer, offset, prefix, words_to_skip, cursors);
        if word {
            closest = word;
            distance  := origin.start - (offset + cast(s32) word.count);
            search_end = min(search_end, origin.end + distance);  // only a closer word is of interest now
            break;
        }
        offset -= 1;
    }

    offset = origin.end;
    while offset < search_end {
        word := get_matching_word(buffer, offset, prefix, words_to_skip, cursors);
        if word return word;
        offset += 1;
    }

    return closest;
}

// Remembered between consecutive `complete_word` actions so that we can cycle through completions
word_completion: struct {
    editor_id: Editor_Id = -1;
    buffer_id: Buffer_Id = -1;
    num_undos: s32;

    prefixes:        [..] Prefix;  // unique
    cursor_prefixes: [..] int;     // index into `prefixes` for each cursor, -1 if there's nothing to complete

    Prefix :: struct {
        prefix:   string;
        words:    [..] string;  // in the order of preference
        selected: int = -1;
        found_all_words := false;
    }
}
