// A basic version of Emacs' kill ring: we remember the most recent clipboard items (in memory only),
// so that the user can pick one of them and paste it again.

// Use this instead of os_clipboard_set_text, so that the text ends up in the history
set_clipboard_text :: (text: string) {
    os_clipboard_set_text(text);
    add_to_clipboard_history(text);
}

// Slices are only known for text copied from an editor. We keep them so that multi-cursor and whole line pastes still work
add_to_clipboard_history :: (text: string, slices: [] Clipboard_Slice = .[]) {
    max_items := context.config.settings.clipboard_history_size;

    if max_items > 0 && trim(text) {
        // If we already have this text, it will be moved to the top
        for clipboard_history {
            if it.text == text {
                free_history_item(it);
                array_ordered_remove_by_index(*clipboard_history, it_index);
                break;
            }
        }

        last_history_item_id += 1;
        array_add(*clipboard_history, .{
            id        = last_history_item_id,
            text      = copy_string(text),
            preview   = make_preview(text),
            num_lines = count_lines(text),
            slices    = array_copy(slices),
        });
    }

    trim_clipboard_history();
}

show_paste_from_history_dialog :: () {
    sync_clipboard_with_system();  // the latest item may have been copied in another program
    trim_clipboard_history();      // the size setting may have changed
    show_dialog(*paste_from_history_dialog);
}

paste_from_history_dialog: Paste_From_History_Dialog;

Paste_From_History_Dialog :: struct {
    using #as generic_dialog: Generic_Choice_Dialog(Clipboard_History_Entry);
    generic_dialog.global_widget_id = .paste_from_history_dialog;
    generic_dialog.refresh_entries  = paste_from_history_refresh_entries;
    generic_dialog.open_entry       = paste_selected_item;
}

#scope_file

paste_selected_item :: (_: Editor_Placement) {
    hide_dialog(paste_from_history_dialog);

    using paste_from_history_dialog;
    if selected >= filtered.count return;

    item := find_history_item(filtered[selected].id);
    if !item return;

    // Make it the current clipboard item, then do a regular paste
    if clipboard.text then free(clipboard.text);
    clipboard.text = copy_string(item.text);
    array_reset(*clipboard.slices);
    for item.slices array_add(*clipboard.slices, it);

    os_clipboard_set_text(clipboard.text);
    add_to_clipboard_history(clipboard.text, clipboard.slices);  // invalidates the item

    editor, buffer := get_active_editor_and_buffer();
    if !editor return;
    active_editor_handle_event(editor, buffer, Input.Event.{}, .paste);
}

paste_from_history_refresh_entries :: (filter: Fuzzy_Filter) {
    using paste_from_history_dialog;

    for item : clipboard_history {
        score, _, highlights := fuzzy_match(item.preview, filter, want_highlights = true);
        if score <= 0 && filter.full_string continue;

        entry := array_add(*filtered);
        entry.highlights = highlights;
        entry.sort_key   = ((cast,trunc(u64) score) << 32) | cast(u64) it_index;  // most recent first
        entry.details    = .{ name = copy_string(item.preview), id = item.id, num_lines = item.num_lines };
    }
}

trim_clipboard_history :: () {
    while clipboard_history.count > context.config.settings.clipboard_history_size {
        free_history_item(clipboard_history[0]);
        array_ordered_remove_by_index(*clipboard_history, 0);
    }
}

find_history_item :: (id: s64) -> *Clipboard_History_Item {
    for * clipboard_history { if it.id == id return it; }
    return null;
}

free_history_item :: (item: Clipboard_History_Item) {
    free(item.text);
    free(item.preview);
    if item.slices.data then free(item.slices.data);
}

// Squashes the text into a single line and cuts it if it's too long
make_preview :: (text: string) -> string {
    MAX_PREVIEW_BYTES :: 200;

    trimmed := trim(text);
    preview := alloc_string(min(trimmed.count, MAX_PREVIEW_BYTES));
    count   := 0;
    cut_at  := 0;  // the last known start of a character
    was_space := false;

    for i : 0 .. trimmed.count - 1 {
        char := trimmed[i];
        is_continuation_byte := (char & 0xC0) == 0x80;
        if !is_continuation_byte then cut_at = count;

        if count >= preview.count {
            count = cut_at;  // don't cut in the middle of a character
            break;
        }

        is_space := char <= #char " ";
        if is_space && was_space continue;
        was_space = is_space;

        preview[count] = ifx is_space then cast(u8) #char " " else char;
        count += 1;
    }

    preview.count = count;
    return preview;
}

count_lines :: (text: string) -> s64 {
    num_lines := 1;
    for i : 0 .. text.count - 2 {  // the last newline doesn't start a new line
        if text[i] == #char "\n" then num_lines += 1;
    }
    return num_lines;
}

clipboard_history: [..] Clipboard_History_Item;  // the most recent is last
last_history_item_id: s64;

Clipboard_History_Item :: struct {
    id:        s64;
    text:      string;
    preview:   string;
    num_lines: s64;
    slices:    [] Clipboard_Slice;
}

Clipboard_History_Entry :: struct {
    name:      string;
    id:        s64;
    num_lines: s64;
}

#import "Clipboard";
