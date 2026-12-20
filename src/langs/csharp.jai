tokenize_csharp :: (using buffer: *Buffer_Data, start_offset := -1, count := -1) -> [] Buffer_Region {
    tokenizer := get_csharp_tokenizer(buffer, start_offset, count);

    while true {
        last  := tokenizer.last_token;
        token := get_next_token(*tokenizer);
        if token.type == .eof break;

        // Maybe retroactively highlight a "method("
        if token.type == .punctuation && token.punctuation == .l_paren && last.type == .identifier {
            memset(tokens.data + last.start, xx Token_Type.function, last.len);
        }

        highlight_token(buffer, token);
    }

    return .[];
}

tokenize_csharp_for_indentation :: (buffer: Buffer_Data) -> [] Indentation_Token /* temp */ {
    tokens: [..] Indentation_Token;
    tokens.allocator = temp;

    tokenizer := get_csharp_tokenizer(buffer);

    while true {
        src := get_next_token(*tokenizer);

        // Braces around interpolated expressions are a part of the string as far as indentation is concerned
        if src.is_interpolation_brace continue;

        token: Indentation_Token = ---;
        token.start = src.start;
        token.len   = src.len;

        if src.type == {
            case .punctuation;
                if src.punctuation == {
                    case .l_paren;      token.type = .open;  token.kind = .paren;
                    case .l_bracket;    token.type = .open;  token.kind = .bracket;
                    case .l_brace;      token.type = .open;  token.kind = .brace;
                    case .r_paren;      token.type = .close; token.kind = .paren;
                    case .r_bracket;    token.type = .close; token.kind = .bracket;
                    case .r_brace;      token.type = .close; token.kind = .brace;
                    case;               continue;
                }

            case .multiline_comment;    token.type = .maybe_multiline;
            case .raw_string; #through;
            case .string_literal;
                // Verbatim and raw strings can span multiple lines, and their contents must not be reindented
                str := string.{ data = tokenizer.buf.data + src.start, count = src.len };
                token.type = ifx contains(str, #char "\n") then .maybe_multiline else .unimportant;
            case .eof;                  token.type = .eof;  // to guarantee we always have indentation tokens
            case;                       token.type = .unimportant;
        }

        array_add(*tokens, token);

        if src.type == .eof break;
    }

    return tokens;
}

#scope_file

get_csharp_tokenizer :: (using buffer: Buffer_Data, start_offset := -1, count := -1) -> CSharp_Tokenizer {
    tokenizer := CSharp_Tokenizer.{
        buf = to_string(bytes),
        max_t = bytes.data + bytes.count,
        t = bytes.data,
    };

    if start_offset >= 0 {
        start_offset = clamp(start_offset, 0, bytes.count - 1);
        count        = clamp(count,        0, bytes.count - 1);
        tokenizer.t += start_offset;
        tokenizer.max_t = tokenizer.t + count;
    }

    // Files created by Visual Studio often start with a byte order mark
    if tokenizer.t == bytes.data && at_string(*tokenizer, "\xEF\xBB\xBF") then tokenizer.t += 3;

    return tokenizer;
}

get_next_token :: (using tokenizer: *CSharp_Tokenizer) -> Token {
    token := read_next_token(tokenizer);
    update_state(tokenizer, token);
    return token;
}

read_next_token :: (using tokenizer: *CSharp_Tokenizer) -> Token {
    in_string := interpolations.count > 0 && interpolations[interpolations.count - 1].state != .code;
    if !in_string {
        // Directives end at the end of the line
        eat_white_space(tokenizer, only_until_newline = true);
        if t < max_t && t.* == #char "\n" then line_directive = .none;
        eat_white_space(tokenizer);
    }

    token: Token;
    token.start = cast(s32) (t - buf.data);
    token.type  = .eof;
    if t >= max_t return token;

    start_t = t;

    // Look at the first char as if it's ASCII (if it isn't, this is just a text line)
    char := t.*;

    if interpolations.count > 0 {
        interpolation := *interpolations[interpolations.count - 1];

        if interpolation.state == .code && interpolation.nesting == 0 && char == #char "}" {
            interpolation.state = .closing_braces;
            interpolation.braces_left = interpolation.dollar_count;
        }

        if #complete interpolation.state == {
            case .text;
                continue_interpolated_string(tokenizer, *token);
                if t == start_t return read_next_token(tokenizer);  // no text between two expressions, or the string has ended
                token.len = cast(s32) (t - start_t);
                return token;

            case .opening_braces; #through;
            case .closing_braces;
                opening := interpolation.state == .opening_braces;
                brace := cast(u8) ifx opening then #char "{" else #char "}";
                if char == brace {
                    token.type        = .punctuation;
                    token.punctuation = ifx opening then .l_brace else .r_brace;
                    token.len         = 1;
                    token.is_interpolation_brace = true;
                    t += 1;
                    interpolation.braces_left -= 1;
                    if interpolation.braces_left <= 0 then interpolation.state = ifx opening then .code else .text;
                    return token;
                }
                // Not enough closing braces (only possible in malformed raw strings)
                interpolation.state = .text;
                return read_next_token(tokenizer);

            case .code;
                // Format specifier, e.g. {date:yyyy-MM-dd}. The ternary operator is only allowed in parentheses, so it can't be confused with it.
                if interpolation.nesting == 0 && char == #char ":" && !at_string(tokenizer, "::") {
                    token.type = ifx interpolation.kind == .raw then Token_Type.raw_string else Token_Type.string_literal;
                    while t < max_t && t.* != #char "}" && t.* != #char "\"" && t.* != #char "\n"  t += 1;
                    token.len = cast(s32) (t - start_t);
                    return token;
                }
        }
    }

    if line_directive == .free_text || line_directive == .file_based_app {
        token.type = ifx line_directive == .free_text then Token_Type.default else Token_Type.string_literal;
        eat_until_newline(tokenizer);
    } else if is_identifier_start(tokenizer) {
        parse_identifier(tokenizer, *token, true);
    } else if ascii_is_digit(char) {
        parse_number(tokenizer, *token);
    } else if char == {
        // https://learn.microsoft.com/en-us/dotnet/csharp/language-reference/operators/
        case #char "=";  parse_equal                 (tokenizer, *token);
        case #char "-";  parse_minus                 (tokenizer, *token);
        case #char "+";  parse_plus                  (tokenizer, *token);
        case #char "*";  parse_asterisk              (tokenizer, *token);
        case #char "<";  parse_less_than             (tokenizer, *token);
        case #char ">";  parse_greater_than          (tokenizer, *token);
        case #char "!";  parse_bang                  (tokenizer, *token);
        case #char "#";  parse_compiler_directive    (tokenizer, *token);
        case #char "\""; parse_string_literal        (tokenizer, *token);
        case #char "'";  parse_char_literal          (tokenizer, *token);
        case #char "/";  parse_slash_or_comment      (tokenizer, *token);
        case #char "&";  parse_ampersand             (tokenizer, *token);
        case #char "|";  parse_pipe                  (tokenizer, *token);
        case #char "%";  parse_percent               (tokenizer, *token);
        case #char "@";  parse_at                    (tokenizer, *token);
        case #char "^";  parse_caret                 (tokenizer, *token);
        case #char "$";  parse_dollar                (tokenizer, *token);
        case #char ":";  parse_colon                 (tokenizer, *token);
        case #char ".";  parse_period                (tokenizer, *token);
        case #char "?";  token.type = .operation;   token.operation = .question;    t += 1;
        case #char "~";  token.type = .operation;   token.operation = .tilde;       t += 1;

        case #char ";";  token.type = .punctuation; token.punctuation = .semicolon; t += 1;
        case #char "\\"; token.type = .punctuation; token.punctuation = .backslash; t += 1;
        case #char ",";  token.type = .punctuation; token.punctuation = .comma;     t += 1;
        case #char "{";  token.type = .punctuation; token.punctuation = .l_brace;   t += 1;
        case #char "}";  token.type = .punctuation; token.punctuation = .r_brace;   t += 1;
        case #char "(";  token.type = .punctuation; token.punctuation = .l_paren;   t += 1;
        case #char ")";  token.type = .punctuation; token.punctuation = .r_paren;   t += 1;
        case #char "[";  token.type = .punctuation; token.punctuation = .l_bracket; t += 1;
        case #char "]";  token.type = .punctuation; token.punctuation = .r_bracket; t += 1;

        case;
            token.type = .invalid;
            t += 1;
            while t < max_t && is_utf8_continuation_byte(t.*)  t += 1;
    }

    if t >= max_t then t = max_t;
    token.len = cast(s32) (t - start_t);

    return token;
}

// Remembers everything we need to know about the preceding code to interpret the next token
update_state :: (using tokenizer: *CSharp_Tokenizer, token: Token) {
    if token.type == .eof || token.type == .comment || token.type == .multiline_comment  return;
    if line_directive != .none  return;

    defer { second_last_token = last_token; last_token = token; }

    if token.is_interpolation_brace  return;

    if interpolations.count > 0 && token.type == .punctuation {
        interpolation := *interpolations[interpolations.count - 1];
        if token.punctuation == {
            case .l_paren;   #through;
            case .l_bracket; #through;
            case .l_brace;
                interpolation.nesting += 1;

            case .r_paren;   #through;
            case .r_bracket; #through;
            case .r_brace;
                interpolation.nesting = max(interpolation.nesting - 1, 0);

            case .semicolon;
                // Can't be a part of an expression, so it must be an unfinished string which is still being typed
                if interpolation.nesting == 0 then pop(*interpolations);
        }
    }

    // Keep track of accessors, because "value" and "field" are only special inside of them
    if token.type == {
        case .keyword;
            if is_accessor_keyword(token) {
                start_accessor(tokenizer, is_getter = token.keyword == .kw_get);
            }

        case .operation;
            // Expression-bodied property, e.g. "string Name => field ??= GetName();"
            if token.operation == .equal_arrow && accessor == .none && last_token.type == .identifier {
                prev := second_last_token;
                follows_type := prev.type == .type || prev.type == .identifier || is_operation(prev, .greater_than) || is_operation(prev, .question) || is_punctuation(prev, .r_bracket);
                if follows_type then start_accessor(tokenizer, is_getter = true);
            }

        case .punctuation;
            if token.punctuation == {
                case .l_brace;
                    if accessor != .none && brace_depth == accessor_depth && is_accessor_keyword(last_token) then accessor_has_block = true;
                    brace_depth += 1;

                case .r_brace;
                    brace_depth -= 1;
                    if brace_depth < accessor_depth || (accessor_has_block && brace_depth == accessor_depth) then accessor = .none;

                case .semicolon;
                    if !accessor_has_block && brace_depth <= accessor_depth then accessor = .none;
            }
    }
}

start_accessor :: (using tokenizer: *CSharp_Tokenizer, is_getter: bool) {
    accessor           = ifx is_getter then .getter else .setter;
    accessor_depth     = brace_depth;
    accessor_has_block = false;
}

is_accessor_keyword :: (token: Token) -> bool {
    if token.type != .keyword  return false;
    if token.keyword == {
        case .kw_get;    #through;
        case .kw_set;    #through;
        case .kw_init;   #through;
        case .kw_add;    #through;
        case .kw_remove; return true;
    }
    return false;
}

is_punctuation :: inline (token: Token, punctuation: Punctuation) -> bool {
    return token.type == .punctuation && token.punctuation == punctuation;
}

is_operation :: inline (token: Token, operation: Operation) -> bool {
    return token.type == .operation && token.operation == operation;
}

is_utf8_continuation_byte :: inline (c: u8) -> bool {
    return (c & 0xC0) == 0x80;
}

// Not a comprehensive check, we only make sure that common non-letters are excluded
is_non_ascii_letter :: (utf32: u32) -> bool {
    if is_utf32_letter(utf32)                return true;
    if utf32 < 0x180                         return false;
    if utf32 >= 0x2000  && utf32 <= 0x2BFF   return false;  // punctuation, arrows, math and other symbols
    if utf32 >= 0x3000  && utf32 <= 0x3004   return false;  // CJK punctuation
    if utf32 >= 0x3008  && utf32 <= 0x3020   return false;  // CJK brackets
    if utf32 >= 0xD800  && utf32 <= 0xF8FF   return false;  // surrogates, private use
    if utf32 >= 0xFE00  && utf32 <= 0xFE6F   return false;  // variation selectors, punctuation forms
    if utf32 >= 0xFEFF  && utf32 <= 0xFF20   return false;  // byte order mark, full width punctuation
    if utf32 >= 0xFFF0  && utf32 <= 0xFFFF   return false;  // specials
    if utf32 >= 0x1F000 && utf32 <= 0x1FAFF  return false;  // emoji
    return true;
}

is_identifier_start :: (using tokenizer: *Tokenizer) -> bool {
    if t >= max_t                                return false;
    if ascii_is_alpha(t.*) || t.* == #char "_"   return true;
    if t.* < 0x80                                return false;
    return is_non_ascii_letter(character_utf8_to_utf32(t, max_t - t));
}

read_csharp_identifier_string :: (using tokenizer: *Tokenizer) -> string {
    identifier: string;
    identifier.data = t;

    while t < max_t {
        if ascii_is_alnum(t.*) { t += 1; continue; }
        if t.* < 0x80 break;

        utf32, length := character_utf8_to_utf32(t, max_t - t);
        if !is_non_ascii_letter(utf32) break;
        t += length;
    }
    if t >= max_t then t = max_t;
    identifier.count = t - identifier.data;

    return identifier;
}

parse_identifier :: (using tokenizer: *CSharp_Tokenizer, token: *Token, check_for_keyword: bool) {
    token.type = .identifier;

    identifier := read_csharp_identifier_string(tokenizer);

    if line_directive == .options {
        if array_find(DIRECTIVE_OPTIONS, identifier) then token.type = .directive_modifier;
        return;
    }

    if check_for_keyword && identifier.count <= MAX_KEYWORD_LENGTH {
        ok, kw_token := table_find(*KEYWORD_MAP, identifier);

        if ok && is_keyword_in_this_context(tokenizer, identifier, kw_token) {
            token.type = kw_token.type;
            token.keyword = kw_token.keyword;
            return;
        }
    }

    if is_followed_by_generic_call(tokenizer) then token.type = .function;
}

// Skips white space and comments. Returns 0 at the end of the buffer, and an empty word if what follows is not a word.
peek_next_char_and_word :: (tokenizer: *Tokenizer) -> char: u8, word: string, next_char: u8 {
    ahead := tokenizer.*;

    while true {
        eat_white_space(*ahead);
        if at_string(*ahead, "//") {
            eat_until_newline(*ahead);
        } else if at_string(*ahead, "/*") {
            ahead.t += 2;
            while ahead.t < ahead.max_t && !at_string(*ahead, "*/")  ahead.t += 1;
            ahead.t = min(ahead.t + 2, ahead.max_t);
        } else {
            break;
        }
    }
    if ahead.t >= ahead.max_t  return 0, "", 0;

    char := ahead.t.*;
    next_char: u8;
    if ahead.t + 1 < ahead.max_t then next_char = (ahead.t + 1).*;

    word: string;
    if char == #char "@" && (ascii_is_alpha(next_char) || next_char == #char "_") {
        word = "@";  // an escaped identifier, can't be confused with a keyword
    } else if is_identifier_start(*ahead) {
        word = read_csharp_identifier_string(*ahead);
    }
    return char, word, next_char;
}

// https://learn.microsoft.com/en-us/dotnet/csharp/language-reference/keywords/#contextual-keywords
// Contextual keywords are valid identifiers elsewhere, so we have to look at the surrounding code.
// We don't have a parser, so these are just heuristics.
is_keyword_in_this_context :: (using tokenizer: *CSharp_Tokenizer, identifier: string, kw_token: Keyword_Token) -> bool {
    prev := last_token;
    is_member_access := is_punctuation(prev, .period) || is_operation(prev, .arrow);

    if !kw_token.contextual {
        // Names of .NET types can also be names of methods, e.g. "list.Single()"
        if kw_token.type == .type && is_member_access && identifier[0] <= #char "Z" {
            following_char := peek_next_char_and_word(tokenizer);
            return following_char != #char "(";
        }
        return true;
    }

    if is_member_access  return false;

    char, word, next_char := peek_next_char_and_word(tokenizer);

    // If these follow then we're looking at a name, e.g. "file in files" or "record is null"
    name_expected := word == "in" || word == "is" || word == "as" || word == "switch";

    if kw_token.keyword == {
        case .kw_get;    #through;
        case .kw_set;    #through;
        case .kw_init;   #through;
        case .kw_add;    #through;
        case .kw_remove;
            is_arrow := char == #char "=" && next_char == #char ">";
            if char != #char "{" && char != #char ";" && !is_arrow  return false;
            return prev.type == .modifier || is_punctuation(prev, .r_bracket) || is_at_declaration_start(prev);

        case .kw_value;
            return accessor == .setter;

        case .kw_field;
            return accessor != .none;

        case .kw_async;
            return char == #char "(" || (word.count > 0 && !name_expected);

        case .kw_file;     #through;
        case .kw_required; #through;
        case .kw_closed;   #through;
        case .kw_partial;  #through;
        case .kw_safe;     #through;
        case .kw_scoped;   #through;
        case .kw_record;   #through;
        case .kw_union;
            if char == #char "("  return prev.type == .modifier;  // could be a tuple type
            return word.count > 0 && !name_expected && word != "and" && word != "or" && word != "with" && word != "when";

        case .kw_extension;
            return (char == #char "(" || char == #char "<") && is_at_declaration_start(prev);

        case .kw_allows;
            return word == "ref";

        case .kw_alias;
            return prev.type == .modifier && prev.keyword == .kw_extern;

        case .kw_global;
            return word == "using" || (char == #char ":" && next_char == #char ":");

        case .kw_nameof;
            return char == #char "(";

        case .kw_yield;
            return word == "return" || word == "break";

        case .kw_with;
            // "a with { }" or "[with(capacity: 1)]"
            return char == #char "{" || (char == #char "(" && is_punctuation(prev, .l_bracket));

        case .kw_managed;   #through;
        case .kw_unmanaged; #through;
        case .kw_notnull;
            return is_operation(prev, .colon) || is_operation(prev, .asterisk) || is_punctuation(prev, .comma);

        case .kw_ascending; #through;
        case .kw_descending;
            if prev.type != .identifier && !is_punctuation(prev, .r_paren) && !is_punctuation(prev, .r_bracket)  return false;
            return char == #char "," || (word.count > 0 && !name_expected);

        case .kw_args;    #through;
        case .kw_dynamic; #through;
        case .kw_var;
            return true;
    }

    // Query and pattern keywords, "await" etc. They must be followed by an expression, and can't be preceded by a type.
    if name_expected || prev.type == .type  return false;
    if prev.type == .keyword && prev.keyword == .kw_var  return false;
    if char == {
        case #char "="; #through;
        case #char ";"; #through;
        case #char ")"; #through;
        case #char ","; #through;
        case #char "."; #through;
        case #char "]"; #through;
        case #char "}"; #through;
        case #char "?"; #through;
        case #char ":"; #through;
        case #char "+"; #through;
        case #char "/"; #through;
        case #char "|"; #through;
        case #char "%"; #through;
        case #char "^"; return false;
    }
    return true;
}

is_at_declaration_start :: (prev: Token) -> bool {
    return is_punctuation(prev, .l_brace) || is_punctuation(prev, .r_brace) || is_punctuation(prev, .semicolon);
}

// Checks for "Method<Type, Other<Type>>(", assuming that we're right after the identifier
is_followed_by_generic_call :: (using tokenizer: *Tokenizer) -> bool {
    if t >= max_t || t.* != #char "<"  return false;

    MAX_LOOKAHEAD :: 512;
    end := min(t + MAX_LOOKAHEAD, max_t);

    angles, parens := 0;
    c := t;
    while c < end {
        if c.* == {
            case #char "<"; angles += 1;
            case #char ">"; angles -= 1;
            case #char "("; parens += 1;  // tuples
            case #char ")"; parens -= 1; if parens < 0 return false;

            // These can be a part of a type
            case #char ","; #through;
            case #char "."; #through;
            case #char "?"; #through;
            case #char ":"; #through;
            case #char "["; #through;
            case #char "]"; #through;
            case #char "*"; #through;
            case #char "@";

            case; if !ascii_is_alnum(c.*) && !ascii_is_space(c.*) && c.* < 0x80  return false;
        }
        c += 1;
        if angles == 0 break;
    }
    if angles != 0 || parens != 0  return false;

    while c < end && ascii_is_space(c.*)  c += 1;
    return c < end && c.* == #char "(";
}

// https://learn.microsoft.com/en-us/dotnet/csharp/language-reference/builtin-types/integral-numeric-types
// https://learn.microsoft.com/en-us/dotnet/csharp/language-reference/builtin-types/floating-point-numeric-types
parse_number :: (using tokenizer: *Tokenizer, token: *Token) {
    token.type = .number;

    is_decimal_digit :: (c: u8) -> bool { return ascii_is_digit(c); }
    is_hex_digit     :: (c: u8) -> bool { return is_hex(c); }
    is_binary_digit  :: (c: u8) -> bool { return c == #char "1" || c == #char "0"; }

    // Consecutive underscores are allowed in numbers but they can't end in one.
    eat_digits :: (using tokenizer: *Tokenizer, $is_allowed: (u8) -> bool) {
        while t < max_t {
            next := t;
            while next < max_t && next.* == #char "_"  next += 1;
            if next >= max_t || !is_allowed(next.*) return;
            t = next + 1;
        }
    }

    // Any combination of u and l, in any case and order
    eat_integer_suffix :: (using tokenizer: *Tokenizer) {
        is_u :: (c: u8) -> bool { return c == #char "u" || c == #char "U"; }
        is_l :: (c: u8) -> bool { return c == #char "l" || c == #char "L"; }

        if t >= max_t return;
        first := t.*;
        if !is_u(first) && !is_l(first) return;

        t += 1;
        if t < max_t && ((is_u(first) && is_l(t.*)) || (is_l(first) && is_u(t.*)))  t += 1;
    }

    if at_string(tokenizer, "0x") || at_string(tokenizer, "0X") {
        t += 2;
        eat_digits(tokenizer, is_hex_digit);
        eat_integer_suffix(tokenizer);
        return;
    }

    if at_string(tokenizer, "0b") || at_string(tokenizer, "0B") {
        t += 2;
        eat_digits(tokenizer, is_binary_digit);
        eat_integer_suffix(tokenizer);
        return;
    }

    eat_digits(tokenizer, is_decimal_digit);

    // The point must be followed by a digit, otherwise it's a range ("0..5") or member access ("1.ToString()")
    if t + 1 < max_t && t.* == #char "." && ascii_is_digit((t + 1).*) {
        t += 1;
        eat_digits(tokenizer, is_decimal_digit);
    }

    // Exponent
    if t < max_t && (t.* == #char "e" || t.* == #char "E") {
        next := t + 1;
        if next < max_t && (next.* == #char "+" || next.* == #char "-")  next += 1;
        if next < max_t && ascii_is_digit(next.*) {
            t = next;
            eat_digits(tokenizer, is_decimal_digit);
        }
    }

    if t >= max_t return;

    if t.* == {
        case #char "f"; #through;
        case #char "F"; #through;
        case #char "d"; #through;
        case #char "D"; #through;
        case #char "m"; #through;
        case #char "M"; t += 1;
        case;           eat_integer_suffix(tokenizer);
    }
}

parse_colon :: (using tokenizer: *Tokenizer, token: *Token) {
    token.type = .operation;
    token.operation = .colon;

    t += 1;
    if t >= max_t return;

    if t.* == #char ":" {
        token.operation = .double_colon;
        t += 1;
    }
}

parse_period :: (using tokenizer: *Tokenizer, token: *Token) {
    next: u8;
    if t + 1 < max_t then next = (t + 1).*;

    if next == #char "." {
        // Range or spread
        token.type = .operation;
        token.operation = .double_period;
        t += 2;
    } else if ascii_is_digit(next) {
        parse_number(tokenizer, token);
    } else {
        token.type = .punctuation;
        token.punctuation = .period;
        t += 1;
    }
}

parse_equal :: (using tokenizer: *Tokenizer, token: *Token) {
    token.type = .operation;
    token.operation = .equal;

    t += 1;
    if t >= max_t return;

    if t.* == #char "=" {
        token.operation = .equal_equal;
        t += 1;
    } else if t.* == #char ">" {
        token.operation = .equal_arrow;
        t += 1;
    }
}

parse_minus :: (using tokenizer: *Tokenizer, token: *Token) {
    token.type = .operation;
    token.operation = .minus;

    t += 1;
    if t >= max_t return;

    if t.* == {
        case #char "=";
            token.operation = .minus_equal;
            t += 1;
        case #char ">";
            // https://learn.microsoft.com/en-us/dotnet/csharp/language-reference/unsafe-code?#pointer-types
            token.operation = .arrow;
            t += 1;
        case #char "-";
            token.operation = .minus_minus;
            t += 1;
    }
}

parse_plus :: (using tokenizer: *Tokenizer, token: *Token) {
    token.type = .operation;
    token.operation = .plus;

    t += 1;
    if t >= max_t return;

    if t.* == {
        case #char "=";
            token.operation = .plus_equal;
            t += 1;
        case #char "+";
            token.operation = .plus_plus;
            t += 1;
    }
}

parse_asterisk :: (using tokenizer: *Tokenizer, token: *Token) {
    token.type = .operation;
    token.operation = .asterisk;

    t += 1;
    if t >= max_t return;

    if t.* == #char "=" {
        token.operation = .asterisk_equal;
        t += 1;
    }
}

parse_less_than :: (using tokenizer: *Tokenizer, token: *Token) {
    token.type = .operation;
    token.operation = .less_than;

    t += 1;
    if t >= max_t return;

    if t.* == {
        case #char "=";
            token.operation = .less_than_equal;
            t += 1;
        case #char "<";
            token.operation = .double_less_than;
            t += 1;
    }
}

parse_greater_than :: (using tokenizer: *Tokenizer, token: *Token) {
    token.type = .operation;
    token.operation = .greater_than;

    t += 1;
    if t >= max_t return;

    if t.* == {
        case #char "=";
            token.operation = .greater_than_equal;
            t += 1;
    }
}

parse_bang :: (using tokenizer: *Tokenizer, token: *Token) {
    token.type = .operation;
    token.operation = .bang;

    t += 1;
    if t >= max_t return;

    if t.* == {
        case #char "=";
            token.operation = .bang_equal;
            t += 1;
    }
}

// https://learn.microsoft.com/en-us/dotnet/csharp/language-reference/preprocessor-directives
parse_compiler_directive :: (using tokenizer: *CSharp_Tokenizer, token: *Token) {
    token.type = .identifier;

    t += 1;

    if start_t == buf.data && at_string(tokenizer, "!") {
        // Shebang
        token.type = .comment;
        eat_until_newline(tokenizer);
        return;
    }

    if at_string(tokenizer, ":") {
        // File-based app directive, e.g. "#:package Name@1.0.0"
        t += 1;
        read_csharp_identifier_string(tokenizer);
        token.type = .directive;
        line_directive = .file_based_app;
        return;
    }

    eat_white_space(tokenizer, only_until_newline = true);  // There may be spaces between the # and the name
    if t >= max_t || !ascii_is_alpha(t.*) return;

    directive := read_identifier_string(tokenizer);

    // Check if it's one of the existing directives
    if directive.count > MAX_DIRECTIVE_LENGTH return;
    ok, token_directive := table_find(*DIRECTIVES_MAP, directive);
    if !ok return;

    token.type = .directive;
    token.directive = token_directive;

    if token_directive == {
        case .di_region;    #through;
        case .di_endregion; #through;
        case .di_error;     #through;
        case .di_warning;   line_directive = .free_text;

        case .di_nullable;  #through;
        case .di_pragma;    #through;
        case .di_line;      line_directive = .options;

        case;               line_directive = .other;
    }
}

count_repeated_chars :: (using tokenizer: *Tokenizer, char: u8) -> s64 {
    c := t;
    while c < max_t && c.* == char  c += 1;
    return c - t;
}

parse_string_literal :: (using tokenizer: *Tokenizer, token: *Token) {
    token.type = .string_literal;

    quote_count := count_repeated_chars(tokenizer, #char "\"");
    if quote_count >= 3 {
        parse_raw_string_literal(tokenizer, token, quote_count);
        return;
    }

    t += 1;
    while t < max_t && t.* != #char "\n" {
        if t.* == #char "\"" {
            t += 1;
            maybe_eat_utf8_suffix(tokenizer);
            return;
        }
        if t.* == #char "\\" && t + 1 < max_t && (t + 1).* != #char "\n"  t += 1;  // escape
        t += 1;
    }
}

// https://learn.microsoft.com/en-us/dotnet/csharp/language-reference/tokens/raw-string
parse_raw_string_literal :: (using tokenizer: *Tokenizer, token: *Token, quote_count: s64) {
    token.type = .raw_string;

    t += quote_count;
    multiline := is_rest_of_line_empty(tokenizer);

    while t < max_t && (multiline || t.* != #char "\n") {
        if t.* != #char "\"" { t += 1; continue; }

        count := count_repeated_chars(tokenizer, #char "\"");
        t += count;
        if count >= quote_count {
            maybe_eat_utf8_suffix(tokenizer);
            return;
        }
    }
}

is_rest_of_line_empty :: (using tokenizer: *Tokenizer) -> bool {
    c := t;
    while c < max_t && c.* != #char "\n" {
        if !ascii_is_space(c.*) return false;
        c += 1;
    }
    return true;
}

// "text"u8
maybe_eat_utf8_suffix :: (using tokenizer: *Tokenizer) {
    if !at_string(tokenizer, "u8") && !at_string(tokenizer, "U8") return;
    if t + 2 < max_t && ascii_is_alnum((t + 2).*) return;
    t += 2;
}

// https://learn.microsoft.com/en-us/dotnet/csharp/programming-guide/strings/
is_valid_character_escape_character :: (c: u8) -> bool {
    return (
        c == #char "'" ||
        c == #char "\"" ||
        c == #char "\\" ||
        c == #char "0" ||
        c == #char "a" ||
        c == #char "b" ||
        c == #char "e" ||
        c == #char "f" ||
        c == #char "n" ||
        c == #char "r" ||
        c == #char "t" ||
        c == #char "v" ||
        c == #char "u" ||
        // c == #char "U" || // Only supported by strings not characters
        c == #char "x"
    );
}

// https://learn.microsoft.com/en-us/dotnet/csharp/language-reference/builtin-types/char
parse_char_literal :: (using tokenizer: *Tokenizer, token: *Token) {
    token.type = .invalid;

    escape_seen := false;

    t += 1;
    if t >= max_t || t.* == #char "\n" return;

    if t.* == #char "\\" {
        escape_seen = true;
        t += 1;
        if t >= max_t || t.* == #char "\n" return;
    } else if t.* == #char "'" {
        // Unescaped single quote without a character
        t += 1; // Invalid '
        return;
    }

    if escape_seen {
        if !is_valid_character_escape_character(t.*) {
            return;
        } else if t.* == #char "u" {
            // u must be followed by 4 hex characters
            t += 1; count := 0;
            while t < max_t && count < 4 {
                if !is_hex(t.*) { t += 1; return; }
                count += 1;
                t += 1;
            }
            if t >= max_t || t.* == #char "\n" return;
        } else if t.* ==#char "x" {
            t += 1;
            // x must be followed by at least one hex character
            if t >= max_t || !is_hex(t.*) return;
            while t < max_t && is_hex(t.*) t += 1;
        } else {
            // A single valid character after the escape like '\n'
            t += 1;
        }
    } else {
        t += 1; // Unescaped single character
        while t < max_t && is_utf8_continuation_byte(t.*)  t += 1;
    }

    if t >= max_t || t.* == #char "\n" || t.* != #char "'" return;

    token.type = .char_literal;
    t += 1; // Ending '
}

parse_slash_or_comment :: (using tokenizer: *Tokenizer, token: *Token) {
    token.type = .operation;
    token.operation = .slash;

    t += 1;
    if t >= max_t return;

    if t.* == {
        case #char "=";
            token.operation = .slash_equal;
            t += 1;
        case #char "/";
            token.type = .comment;
            t += 1;
            while t < max_t && t.* != #char "\n" t += 1;
        case #char "*";
            token.type = .multiline_comment;
            t += 1;
            while t < max_t {
                if t.* == #char "*" && (t + 1) < max_t && (t + 1).* == #char "/" {
                  t += 2;
                  break;
                }
                t += 1;
            }
    }
}

parse_ampersand :: (using tokenizer: *Tokenizer, token: *Token) {
    token.type = .operation;
    token.operation = .ampersand;

    t += 1;
    if t >= max_t return;

    if t.* == {
        case #char "=";
            token.operation = .ampersand_equal;
            t += 1;
        case #char "&";
            token.operation = .double_ampersand;
            t += 1;
    }
}

parse_pipe :: (using tokenizer: *Tokenizer, token: *Token) {
    token.type = .operation;
    token.operation = .pipe;

    t += 1;
    if t >= max_t return;

    if t.* == {
        case #char "=";
            token.operation = .pipe_equal;
            t += 1;
        case #char "|";
            token.operation = .double_pipe;
            t += 1;
    }
}

parse_percent :: (using tokenizer: *Tokenizer, token: *Token) {
    token.type = .operation;
    token.operation = .percent;

    t += 1;
    if t >= max_t return;

    if t.* == {
        case #char "=";
            token.operation = .percent_equal;
            t += 1;
    }
}

parse_verbatim_string_literal :: (using tokenizer: *Tokenizer, token: *Token) {
    token.type = .string_literal;

    t += 1;
    while t < max_t {
        if t.* == #char "\"" {
            t += 1;
            // Escape for " in verbatim is ""
            if t >= max_t || t.* != #char "\"" {
                maybe_eat_utf8_suffix(tokenizer);
                return;
            }
        }
        t += 1;
    }
}

// https://learn.microsoft.com/en-us/dotnet/csharp/language-reference/tokens/interpolated
// Interpolated strings are parsed in sections: text, opening braces, code, closing braces, text etc.
// Since strings can be nested, the current state for each of them is stored on a stack,
// and read_next_token() uses the top one to decide what to do next.
// This parses a text section: until the start of an expression or the end of the string.
continue_interpolated_string :: (using tokenizer: *CSharp_Tokenizer, token: *Token) {
    interpolation := *interpolations[interpolations.count - 1];
    kind := interpolation.kind;

    token.type = ifx kind == .raw then Token_Type.raw_string else Token_Type.string_literal;

    while t < max_t {
        if t.* == {
            case #char "\n";
                if !interpolation.multiline {
                    pop(*interpolations);  // unfinished string
                    return;
                }
                t += 1;

            case #char "\"";
                count := count_repeated_chars(tokenizer, #char "\"");
                ended := false;
                if #complete kind == {
                    case .regular;   ended = true; count = 1;
                    case .verbatim;  ended = count % 2 == 1;  // escape for " in verbatim is ""
                    case .raw;       ended = count >= interpolation.quote_count;
                }
                t += count;
                if ended {
                    pop(*interpolations);
                    return;
                }

            case #char "{";
                count := count_repeated_chars(tokenizer, #char "{");
                // In raw strings the number of braces must match the number of dollar signs, otherwise {{ is an escaped brace
                starts_code := ifx kind == .raw then count >= interpolation.dollar_count else count % 2 == 1;
                if starts_code {
                    t += count - interpolation.dollar_count;
                    interpolation.state       = .opening_braces;
                    interpolation.braces_left = interpolation.dollar_count;
                    interpolation.nesting     = 0;
                    return;
                }
                t += count;

            case #char "\\";
                t += 1;
                if kind == .regular && t < max_t && t.* != #char "\n"  t += 1;

            case;
                t += 1;
        }
    }
}

// https://learn.microsoft.com/en-us/dotnet/csharp/language-reference/tokens/verbatim
// https://learn.microsoft.com/en-us/dotnet/csharp/language-reference/language-specification/attributes
parse_at :: (using tokenizer: *CSharp_Tokenizer, token: *Token) {
    token.type = .invalid;

    if at_string(tokenizer, "@$\"") {
        parse_dollar(tokenizer, token);
        return;
    }

    t += 1;
    if t >= max_t return;

    if t.* == #char "\"" {
        parse_verbatim_string_literal(tokenizer, token);
    } else if is_identifier_start(tokenizer) {
        // Identifier or disambiguate attribute
        parse_identifier(tokenizer, token, check_for_keyword = false);
    }
}

// Interpolated string: regular $"", verbatim $@"" or @$"", raw $""" """ or $$""" """
parse_dollar :: (using tokenizer: *CSharp_Tokenizer, token: *Token) {
    token.type = .invalid;

    interpolation: Interpolation;
    interpolation.dollar_count = 1;

    if at_string(tokenizer, "@$\"") || at_string(tokenizer, "$@\"") {
        interpolation.kind      = .verbatim;
        interpolation.multiline = true;
        t += 3;
    } else {
        dollar_count := count_repeated_chars(tokenizer, #char "$");
        t += dollar_count;

        quote_count := count_repeated_chars(tokenizer, #char "\"");
        if quote_count == 0 return;

        if quote_count >= 3 {
            t += quote_count;
            interpolation.kind         = .raw;
            interpolation.dollar_count = dollar_count;
            interpolation.quote_count  = quote_count;
            interpolation.multiline    = is_rest_of_line_empty(tokenizer);
        } else {
            t += 1;
        }
    }

    array_add(*interpolations, interpolation);
    continue_interpolated_string(tokenizer, token);
}

parse_caret :: (using tokenizer: *Tokenizer, token: *Token) {
    token.type = .operation;
    token.operation = .caret;

    t += 1;
    if t >= max_t return;

    if t.* == {
        case #char "=";
            token.operation = .caret_equal;
            t += 1;
    }
}

CSharp_Tokenizer :: struct {
    using #as base: Tokenizer;

    // Ignoring comments and directives
    last_token:        Token;
    second_last_token: Token;

    // Determines how to treat the rest of the line after a directive
    line_directive: enum u8 { none; free_text; file_based_app; options; other; };

    // Property or event accessor we're currently in
    accessor: enum u8 { none; getter; setter; };
    accessor_has_block: bool;  // { } as opposed to =>
    accessor_depth:     s64;
    brace_depth:        s64;

    // Nested interpolated strings
    interpolations: [..] Interpolation;
    interpolations.allocator = temp;
}

Interpolation :: struct {
    kind:  enum u8 { regular; verbatim; raw; };
    state: enum u8 { text; opening_braces; code; closing_braces; };
    multiline: bool;

    dollar_count: s64;  // same as the number of braces around expressions
    quote_count:  s64;  // only for raw strings
    braces_left:  s64;  // when in one of the braces states
    nesting:      s64;  // how many brackets of any kind are open within the current expression
}

Token :: struct {
    using #as base: Base_Token;
    is_interpolation_brace := false;

    union {
        keyword:        Keyword;
        punctuation:    Punctuation;
        operation:      Operation;
        directive:      Directive;
    }
}

PUNCTUATION :: string.[
    "semicolon", "backslash", "l_paren", "r_paren", "l_brace", "r_brace", "l_bracket", "r_bracket", "period", "comma",
];

OPERATIONS :: string.[
    "arrow", "bang", "pipe", "double_pipe", "pipe_equal", "equal", "equal_equal", "bang_equal", "percent", "percent_equal",
    "less_than", "double_less_than", "less_than_equal", "greater_than", "greater_than_equal", "minus", "minus_equal",
    "minus_minus", "asterisk", "asterisk_equal", "colon", "slash", "plus", "plus_equal", "plus_plus", "slash_equal",
    "ampersand", "double_ampersand", "ampersand_equal", "tilde", "question", "unknown", "caret", "caret_equal",
    "equal_arrow", "double_colon", "double_period",
];

KEYWORDS :: string.[
    "as", "base", "break", "case", "catch", "checked", "class", "continue", "delegate", "do", "else", "enum",
    "explicit", "finally", "fixed", "for", "foreach", "goto", "if", "implicit", "in", "interface", "is", "lock", "namespace",
    "new", "operator", "out", "params", "ref", "return", "sizeof", "stackalloc", "struct", "switch", "this", "throw", "try",
    "typeof", "unchecked", "using", "while",
];

// These are only keywords in certain contexts, see is_keyword_in_this_context
CONTEXTUAL_KEYWORDS :: string.[
    "add", "alias", "allows", "and", "args", "ascending", "await", "by", "descending", "dynamic", "equals", "extension",
    "field", "from", "get", "global", "group", "init", "into", "join", "let", "managed", "nameof", "not", "notnull", "on",
    "or", "orderby", "record", "remove", "scoped", "select", "set", "union", "unmanaged", "value", "var", "when", "where",
    "with", "yield",
];

TYPE_KEYWORDS :: string.[
    "bool", "byte", "char", "decimal", "double", "float", "int", "long", "object", "sbyte", "short", "string", "uint",
    "ulong", "ushort", "void", "Boolean", "Byte", "Char", "Decimal", "Double", "Single", "Int32", "Int64", "Object", "SByte",
    "Int16", "String", "UInt32", "UInt64", "UInt16", "Void", "nint", "nuint",
    "Half", "Int128", "UInt128", "IntPtr", "UIntPtr",
];

VALUE_KEYWORDS :: string.[
    "default", "false", "null", "true",
];

MODIFIER_KEYWORDS :: string.[
    "abstract", "const", "event", "extern", "internal", "override", "private", "protected", "public", "readonly",
    "sealed", "static", "unsafe", "virtual", "volatile",
];

CONTEXTUAL_MODIFIER_KEYWORDS :: string.[
    "async", "closed", "file", "partial", "required", "safe",
];

DIRECTIVES :: string.[
    "nullable", "if", "elif", "else", "endif", "define", "undef", "region", "endregion", "error", "warning", "line", "pragma",
];

// For #nullable, #pragma and #line
DIRECTIVE_OPTIONS :: string.[
    "enable", "disable", "restore", "warnings", "annotations", "warning", "checksum", "default", "hidden",
];

#insert -> string {
    b: String_Builder;
    init_string_builder(*b);

    define_enum :: (b: *String_Builder, enum_name: string, prefix: string, value_lists: [][] string) {
        print_to_builder(b, "% :: enum u16 {\n", enum_name);
        for values : value_lists {
            for v : values print_to_builder(b, "    %0%;\n", prefix, v);
        }
        print_to_builder(b, "}\n");
    }

    define_enum(*b, "Punctuation",  "",    .[PUNCTUATION]);
    define_enum(*b, "Operation",    "",    .[OPERATIONS]);
    define_enum(*b, "Keyword",      "kw_", .[KEYWORDS, CONTEXTUAL_KEYWORDS, TYPE_KEYWORDS, VALUE_KEYWORDS, MODIFIER_KEYWORDS, CONTEXTUAL_MODIFIER_KEYWORDS]);
    define_enum(*b, "Directive",    "di_", .[DIRECTIVES]);

    return builder_to_string(*b);
}

Keyword_Token :: struct {
    type: Token_Type;
    keyword: Keyword;
    contextual: bool;
}

KEYWORD_MAP :: #run -> Table(string, Keyword_Token) {
    table: Table(string, Keyword_Token);
    size := 10 * (KEYWORDS.count + CONTEXTUAL_KEYWORDS.count + TYPE_KEYWORDS.count + VALUE_KEYWORDS.count);
    table_resize(*table, size);

    #insert -> string {
        b: String_Builder;
        for KEYWORDS           append(*b, sprint("table_add(*table, \"%1\", Keyword_Token.{ type = .keyword,  keyword = .kw_%1 });\n", it));
        for TYPE_KEYWORDS      append(*b, sprint("table_add(*table, \"%1\", Keyword_Token.{ type = .type,     keyword = .kw_%1 });\n", it));
        for VALUE_KEYWORDS     append(*b, sprint("table_add(*table, \"%1\", Keyword_Token.{ type = .value,    keyword = .kw_%1 });\n", it));
        for MODIFIER_KEYWORDS  append(*b, sprint("table_add(*table, \"%1\", Keyword_Token.{ type = .modifier, keyword = .kw_%1 });\n", it));
        for CONTEXTUAL_KEYWORDS           append(*b, sprint("table_add(*table, \"%1\", Keyword_Token.{ type = .keyword,  keyword = .kw_%1, contextual = true });\n", it));
        for CONTEXTUAL_MODIFIER_KEYWORDS  append(*b, sprint("table_add(*table, \"%1\", Keyword_Token.{ type = .modifier, keyword = .kw_%1, contextual = true });\n", it));
        return builder_to_string(*b);
    }

    return table;
}

DIRECTIVES_MAP :: #run -> Table(string, Directive) {
    table: Table(string, Directive);
    size := 2 * DIRECTIVES.count;
    table_resize(*table, size);

    #insert -> string {
        b: String_Builder;
        init_string_builder(*b);
        for DIRECTIVES {
            print_to_builder(*b, "table_add(*table, \"%1\", .di_%1);\n", it);
        }
        return builder_to_string(*b);
    }

    return table;
}

MAX_KEYWORD_LENGTH :: #run -> s32 {
    result: s64;
    for KEYWORDS          { if it.count > result then result = it.count; }
    for TYPE_KEYWORDS     { if it.count > result then result = it.count; }
    for VALUE_KEYWORDS    { if it.count > result then result = it.count; }
    for MODIFIER_KEYWORDS { if it.count > result then result = it.count; }
    for CONTEXTUAL_KEYWORDS          { if it.count > result then result = it.count; }
    for CONTEXTUAL_MODIFIER_KEYWORDS { if it.count > result then result = it.count; }
    return xx result;
}

MAX_DIRECTIVE_LENGTH :: #run -> s32 {
    result: s64;
    for DIRECTIVES { if it.count > result then result = it.count; }
    return xx result;
}
