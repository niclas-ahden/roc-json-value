module [
    JsonValue,
    null,
    bool,
    number,
    string,
    array,
    object,
    to_inner,
    get_field,
    get_index,
    get_str,
    get_bool,
    get_number,
    get_array,
    get_object,
    is_null,
    type_name,
    count_scalar_values,
    parse,
]

## A JSON value represented as a tree. Opaque. Construct via `parse` or
## the `null` / `bool` / `number` / `string` / `array` / `object` helpers,
## inspect via the `get_*` accessors, and pattern-match via `to_inner`.
##
## Use this when you need to inspect JSON without knowing its shape at
## compile time. For JSON with a known structure, use `roc-json` with
## typed records instead. It's safer, faster, and more ergonomic when
## the schema is fixed.
##
## Numbers are stored as `F64`. Object fields preserve source order and
## are *not* deduplicated. `get_field` returns the first match.
##
## Parser behaviour and limits are documented on `parse`.
JsonValue := [
    Null,
    Bool Bool,
    Number F64,
    String Str,
    Array (List JsonValue),
    Object (List { key : Str, value : JsonValue }),
]
    implements [Eq { is_eq: json_value_eq }]

json_value_eq : JsonValue, JsonValue -> Bool
json_value_eq = |@JsonValue(a), @JsonValue(b)|
    when (a, b) is
        (Null, Null) -> Bool.true
        (Bool(x), Bool(y)) -> x == y
        (Number(x), Number(y)) ->
            # NaN never appears in valid JSON, so comparing via string is safe and total.
            Num.to_str(x) == Num.to_str(y)
        (String(x), String(y)) -> x == y
        (Array(xs), Array(ys)) -> xs == ys
        (Object(xs), Object(ys)) -> xs == ys
        _ -> Bool.false

# ── Constructors ──

## The JSON `null` value.
null : JsonValue
null = @JsonValue(Null)

## A JSON boolean.
bool : Bool -> JsonValue
bool = |b| @JsonValue(Bool(b))

## A JSON number. Stored as F64. Use `Num.floor` to check for integers.
number : F64 -> JsonValue
number = |n| @JsonValue(Number(n))

## A JSON string.
string : Str -> JsonValue
string = |s| @JsonValue(String(s))

## A JSON array.
array : List JsonValue -> JsonValue
array = |items| @JsonValue(Array(items))

## A JSON object. Fields are ordered by appearance in the source.
object : List { key : Str, value : JsonValue } -> JsonValue
object = |fields| @JsonValue(Object(fields))

# ── Accessors ──

## Unwrap the inner tag union for pattern matching.
to_inner : JsonValue -> [Null, Bool Bool, Number F64, String Str, Array (List JsonValue), Object (List { key : Str, value : JsonValue })]
to_inner = |@JsonValue(inner)| inner

## Get a field from a JSON object by key. Returns the first match.
get_field : JsonValue, Str -> Result JsonValue [FieldNotFound Str]
get_field = |@JsonValue(inner), name|
    when inner is
        Object(fields) ->
            List.find_first(fields, |f| f.key == name)
            |> Result.map_ok(.value)
            |> Result.map_err(|_| FieldNotFound(name))

        _ -> Err(FieldNotFound(name))

## Get an element from a JSON array by index.
get_index : JsonValue, U64 -> Result JsonValue [IndexOutOfBounds]
get_index = |@JsonValue(inner), idx|
    when inner is
        Array(items) -> List.get(items, idx) |> Result.map_err(|_| IndexOutOfBounds)
        _ -> Err(IndexOutOfBounds)

## Extract a string value.
get_str : JsonValue -> Result Str [NotAString]
get_str = |@JsonValue(inner)|
    when inner is
        String(s) -> Ok(s)
        _ -> Err(NotAString)

## Extract a boolean value.
get_bool : JsonValue -> Result Bool [NotABool]
get_bool = |@JsonValue(inner)|
    when inner is
        Bool(b) -> Ok(b)
        _ -> Err(NotABool)

## Extract a number value.
get_number : JsonValue -> Result F64 [NotANumber]
get_number = |@JsonValue(inner)|
    when inner is
        Number(n) -> Ok(n)
        _ -> Err(NotANumber)

## Extract an array's elements.
get_array : JsonValue -> Result (List JsonValue) [NotAnArray]
get_array = |@JsonValue(inner)|
    when inner is
        Array(items) -> Ok(items)
        _ -> Err(NotAnArray)

## Extract an object's fields.
get_object : JsonValue -> Result (List { key : Str, value : JsonValue }) [NotAnObject]
get_object = |@JsonValue(inner)|
    when inner is
        Object(fields) -> Ok(fields)
        _ -> Err(NotAnObject)

## Check if the value is null.
is_null : JsonValue -> Bool
is_null = |@JsonValue(inner)|
    when inner is
        Null -> Bool.true
        _ -> Bool.false

## Get the JSON type name: "null", "boolean", "number", "string", "array", "object".
type_name : JsonValue -> Str
type_name = |@JsonValue(inner)|
    when inner is
        Null -> "null"
        Bool(_) -> "boolean"
        Number(_) -> "number"
        String(_) -> "string"
        Array(_) -> "array"
        Object(_) -> "object"

## Count Unicode scalar values (characters) in a string.
## JSON Schema `minLength`/`maxLength` count characters, not bytes.
count_scalar_values : Str -> U64
count_scalar_values = |s|
    Str.to_utf8(s)
    |> List.count_if(|byte| Num.bitwise_and(byte, 0xC0) != 0x80)

# ── Parser ──

## Parse JSON bytes into a dynamic value tree.
##
## Strict [RFC 8259](https://datatracker.ietf.org/doc/html/rfc8259) parser:
##
## - Rejects invalid numbers (`+1`, `01`, `1.`, leading `.`, trailing `.`).
## - Rejects unescaped control characters in strings.
## - Handles `\uXXXX` escapes and surrogate pairs.
## - Caps nesting depth at 2000; deeper documents fail with `JsonParseError`
##   rather than overflowing the stack.
## - Trailing non-whitespace bytes after the value fail with
##   `JsonParseError("Unexpected data after JSON value …")`.
##
## ```roc
## when JsonValue.parse(Str.to_utf8("{\"x\": 1}")) is
##     Ok(doc) -> JsonValue.get_field(doc, "x") # Ok(number(1))
##     Err(JsonParseError(msg)) -> ...
## ```
max_nesting_depth : U64
max_nesting_depth = 2000

parse : List U8 -> Result JsonValue [JsonParseError Str]
parse = |bytes|
    { value, pos } = parse_value(bytes, skip_whitespace(bytes, 0), 0)?
    final_pos = skip_whitespace(bytes, pos)
    if final_pos == List.len(bytes) then
        Ok(value)
    else
        Err(JsonParseError("Unexpected data after JSON value at position ${Num.to_str(final_pos)}"))

# ── Internal parser functions ──

parse_value : List U8, U64, U64 -> Result { value : JsonValue, pos : U64 } [JsonParseError Str]
parse_value = |bytes, pos, depth|
    if depth > max_nesting_depth then
        Err(JsonParseError("Maximum nesting depth ${Num.to_str(max_nesting_depth)} exceeded at position ${Num.to_str(pos)}"))
    else
        when List.get(bytes, pos) is
            Ok(byte) ->
                if byte == '"' then
                    { value: s, pos: new_pos } = parse_string(bytes, pos)?
                    Ok({ value: @JsonValue(String(s)), pos: new_pos })
                else if byte == '{' then
                    parse_object(bytes, pos, depth)
                else if byte == '[' then
                    parse_array(bytes, pos, depth)
                else if byte == 't' then
                    parse_literal(bytes, pos, Str.to_utf8("true"), @JsonValue(Bool(Bool.true)))
                else if byte == 'f' then
                    parse_literal(bytes, pos, Str.to_utf8("false"), @JsonValue(Bool(Bool.false)))
                else if byte == 'n' then
                    parse_literal(bytes, pos, Str.to_utf8("null"), @JsonValue(Null))
                else if byte == '-' || (byte >= '0' && byte <= '9') then
                    parse_number(bytes, pos)
                else
                    Err(JsonParseError("Unexpected character '${byte_to_str(byte)}' at position ${Num.to_str(pos)}"))

            Err(_) ->
                Err(JsonParseError("Unexpected end of input at position ${Num.to_str(pos)}"))

parse_literal : List U8, U64, List U8, JsonValue -> Result { value : JsonValue, pos : U64 } [JsonParseError Str]
parse_literal = |bytes, pos, expected, value|
    len = List.len(expected)
    slice = List.sublist(bytes, { start: pos, len })
    if slice == expected then
        Ok({ value, pos: pos + len })
    else
        Err(JsonParseError("Invalid literal at position ${Num.to_str(pos)}"))

## Parse a JSON number following the grammar: -?(0|[1-9][0-9]*)(.[0-9]+)?([eE][+-]?[0-9]+)?
parse_number : List U8, U64 -> Result { value : JsonValue, pos : U64 } [JsonParseError Str]
parse_number = |bytes, pos|
    end_pos = scan_json_number(bytes, pos)?
    if end_pos == pos then
        Err(JsonParseError("Invalid number at position ${Num.to_str(pos)}"))
    else
        num_bytes = List.sublist(bytes, { start: pos, len: end_pos - pos })
        num_str = Str.from_utf8(num_bytes) |> Result.with_default("")
        when Str.to_f64(num_str) is
            Ok(n) -> Ok({ value: @JsonValue(Number(n)), pos: end_pos })
            Err(_) -> Err(JsonParseError("Invalid number '${num_str}' at position ${Num.to_str(pos)}"))

scan_json_number : List U8, U64 -> Result U64 [JsonParseError Str]
scan_json_number = |bytes, start|
    pos0 = if byte_at(bytes, start) == Ok('-') then start + 1 else start

    when byte_at(bytes, pos0) is
        Ok(d) if d >= '0' && d <= '9' ->
            pos1 =
                if d == '0' then
                    pos0 + 1
                else
                    scan_digits(bytes, pos0 + 1)

            pos2 =
                if byte_at(bytes, pos1) == Ok('.') then
                    frac_start = pos1 + 1
                    frac_end = scan_digits(bytes, frac_start)
                    if frac_end == frac_start then
                        return Err(JsonParseError("Expected digit after decimal point at position ${Num.to_str(frac_start)}"))
                    else
                        frac_end
                else
                    pos1

            pos3 =
                when byte_at(bytes, pos2) is
                    Ok('e') | Ok('E') ->
                        exp_start =
                            when byte_at(bytes, pos2 + 1) is
                                Ok('+') | Ok('-') -> pos2 + 2
                                _ -> pos2 + 1
                        exp_end = scan_digits(bytes, exp_start)
                        if exp_end == exp_start then
                            return Err(JsonParseError("Expected digit in exponent at position ${Num.to_str(exp_start)}"))
                        else
                            exp_end

                    _ -> pos2

            Ok(pos3)

        _ -> Err(JsonParseError("Expected digit at position ${Num.to_str(pos0)}"))

scan_digits : List U8, U64 -> U64
scan_digits = |bytes, pos|
    when byte_at(bytes, pos) is
        Ok(b) if b >= '0' && b <= '9' -> scan_digits(bytes, pos + 1)
        _ -> pos

byte_at : List U8, U64 -> Result U8 [OutOfBounds]
byte_at = |bytes, pos|
    List.get(bytes, pos) |> Result.map_err(|_| OutOfBounds)

parse_string : List U8, U64 -> Result { value : Str, pos : U64 } [JsonParseError Str]
parse_string = |bytes, pos|
    if List.get(bytes, pos) != Ok('"') then
        Err(JsonParseError("Expected '\"' at position ${Num.to_str(pos)}"))
    else
        collect_string_bytes(bytes, pos + 1, [])

collect_string_bytes : List U8, U64, List U8 -> Result { value : Str, pos : U64 } [JsonParseError Str]
collect_string_bytes = |bytes, pos, acc|
    when List.get(bytes, pos) is
        Ok(byte) ->
            if byte == '"' then
                value = Str.from_utf8(acc) |> Result.map_err(|_| JsonParseError("Invalid UTF-8 in string"))?
                Ok({ value, pos: pos + 1 })
            else if byte == '\\' then
                when List.get(bytes, pos + 1) is
                    Ok(escaped) ->
                        if escaped == '"' then
                            collect_string_bytes(bytes, pos + 2, List.append(acc, '"'))
                        else if escaped == '\\' then
                            collect_string_bytes(bytes, pos + 2, List.append(acc, '\\'))
                        else if escaped == '/' then
                            collect_string_bytes(bytes, pos + 2, List.append(acc, '/'))
                        else if escaped == 'n' then
                            collect_string_bytes(bytes, pos + 2, List.append(acc, '\n'))
                        else if escaped == 'r' then
                            collect_string_bytes(bytes, pos + 2, List.append(acc, '\r'))
                        else if escaped == 't' then
                            collect_string_bytes(bytes, pos + 2, List.append(acc, '\t'))
                        else if escaped == 'b' then
                            collect_string_bytes(bytes, pos + 2, List.append(acc, 0x08))
                        else if escaped == 'f' then
                            collect_string_bytes(bytes, pos + 2, List.append(acc, 0x0C))
                        else if escaped == 'u' then
                            { codepoint_bytes, new_pos } = parse_unicode_escape(bytes, pos + 2)?
                            collect_string_bytes(bytes, new_pos, List.concat(acc, codepoint_bytes))
                        else
                            Err(JsonParseError("Invalid escape sequence '\\${byte_to_str(escaped)}' at position ${Num.to_str(pos)}"))

                    Err(_) -> Err(JsonParseError("Unexpected end of string escape at position ${Num.to_str(pos)}"))
            else if byte < 0x20 then
                # RFC 8259: control characters (U+0000 through U+001F) must be escaped
                Err(JsonParseError("Unescaped control character 0x${byte_to_hex(byte)} in string at position ${Num.to_str(pos)}"))
            else
                collect_string_bytes(bytes, pos + 1, List.append(acc, byte))

        Err(_) -> Err(JsonParseError("Unterminated string starting at position ${Num.to_str(pos)}"))

parse_unicode_escape : List U8, U64 -> Result { codepoint_bytes : List U8, new_pos : U64 } [JsonParseError Str]
parse_unicode_escape = |bytes, pos|
    if pos + 4 > List.len(bytes) then
        Err(JsonParseError("Incomplete unicode escape at position ${Num.to_str(pos)}"))
    else
        hex_bytes = List.sublist(bytes, { start: pos, len: 4 })
        hex_str = Str.from_utf8(hex_bytes) |> Result.with_default("")
        code_unit = parse_hex_u16(hex_str)?

        if code_unit >= 0xD800 && code_unit <= 0xDBFF then
            if byte_at(bytes, pos + 4) == Ok('\\') && byte_at(bytes, pos + 5) == Ok('u') then
                low_hex = List.sublist(bytes, { start: pos + 6, len: 4 })
                low_str = Str.from_utf8(low_hex) |> Result.with_default("")
                low_unit = parse_hex_u16(low_str)?
                if low_unit >= 0xDC00 && low_unit <= 0xDFFF then
                    high = Num.to_u32(code_unit - 0xD800)
                    low = Num.to_u32(low_unit - 0xDC00)
                    codepoint = Num.shift_left_by(high, 10) |> Num.bitwise_or(low) |> Num.add(0x10000)
                    utf8_bytes = codepoint_to_utf8(codepoint)
                    Ok({ codepoint_bytes: utf8_bytes, new_pos: pos + 10 })
                else
                    Err(JsonParseError("Expected low surrogate (DC00-DFFF) but got ${Num.to_str(low_unit)} at position ${Num.to_str(pos + 6)}"))
            else
                Err(JsonParseError("High surrogate without low surrogate at position ${Num.to_str(pos)}"))
        else if code_unit >= 0xDC00 && code_unit <= 0xDFFF then
            Err(JsonParseError("Unexpected low surrogate at position ${Num.to_str(pos)}"))
        else
            utf8_bytes = codepoint_to_utf8(Num.to_u32(code_unit))
            Ok({ codepoint_bytes: utf8_bytes, new_pos: pos + 4 })

parse_hex_u16 : Str -> Result U16 [JsonParseError Str]
parse_hex_u16 = |hex_str|
    Str.to_utf8(hex_str)
    |> List.walk_try(0u16, |acc, byte|
        digit =
            if byte >= '0' && byte <= '9' then
                Ok(Num.to_u16(byte - '0'))
            else if byte >= 'a' && byte <= 'f' then
                Ok(Num.to_u16(byte - 'a' + 10))
            else if byte >= 'A' && byte <= 'F' then
                Ok(Num.to_u16(byte - 'A' + 10))
            else
                Err(JsonParseError("Invalid hex character in unicode escape"))
        d = digit?
        Ok(acc * 16 + d)
    )

codepoint_to_utf8 : U32 -> List U8
codepoint_to_utf8 = |cp|
    if cp < 0x80 then
        [Num.to_u8(cp)]
    else if cp < 0x800 then
        [
            Num.to_u8(0xC0 |> Num.bitwise_or(Num.shift_right_zf_by(cp, 6))),
            Num.to_u8(0x80 |> Num.bitwise_or(Num.bitwise_and(cp, 0x3F))),
        ]
    else if cp < 0x10000 then
        [
            Num.to_u8(0xE0 |> Num.bitwise_or(Num.shift_right_zf_by(cp, 12))),
            Num.to_u8(0x80 |> Num.bitwise_or(Num.bitwise_and(Num.shift_right_zf_by(cp, 6), 0x3F))),
            Num.to_u8(0x80 |> Num.bitwise_or(Num.bitwise_and(cp, 0x3F))),
        ]
    else
        [
            Num.to_u8(0xF0 |> Num.bitwise_or(Num.shift_right_zf_by(cp, 18))),
            Num.to_u8(0x80 |> Num.bitwise_or(Num.bitwise_and(Num.shift_right_zf_by(cp, 12), 0x3F))),
            Num.to_u8(0x80 |> Num.bitwise_or(Num.bitwise_and(Num.shift_right_zf_by(cp, 6), 0x3F))),
            Num.to_u8(0x80 |> Num.bitwise_or(Num.bitwise_and(cp, 0x3F))),
        ]

parse_object : List U8, U64, U64 -> Result { value : JsonValue, pos : U64 } [JsonParseError Str]
parse_object = |bytes, pos, depth|
    after_brace = skip_whitespace(bytes, pos + 1)
    when List.get(bytes, after_brace) is
        Ok('}') -> Ok({ value: @JsonValue(Object([])), pos: after_brace + 1 })
        _ -> collect_object_fields(bytes, after_brace, [], depth)

collect_object_fields : List U8, U64, List { key : Str, value : JsonValue }, U64 -> Result { value : JsonValue, pos : U64 } [JsonParseError Str]
collect_object_fields = |bytes, pos, acc, depth|
    { value: key, pos: after_key } = parse_string(bytes, pos)?
    colon_pos = skip_whitespace(bytes, after_key)
    if List.get(bytes, colon_pos) != Ok(':') then
        Err(JsonParseError("Expected ':' at position ${Num.to_str(colon_pos)}"))
    else
        value_pos = skip_whitespace(bytes, colon_pos + 1)
        { value, pos: after_value } = parse_value(bytes, value_pos, depth + 1)?
        new_acc = List.append(acc, { key, value })
        next_pos = skip_whitespace(bytes, after_value)
        when List.get(bytes, next_pos) is
            Ok(',') -> collect_object_fields(bytes, skip_whitespace(bytes, next_pos + 1), new_acc, depth)
            Ok('}') -> Ok({ value: @JsonValue(Object(new_acc)), pos: next_pos + 1 })
            Ok(byte) -> Err(JsonParseError("Expected ',' or '}' but got '${byte_to_str(byte)}' at position ${Num.to_str(next_pos)}"))
            Err(_) -> Err(JsonParseError("Unexpected end of object at position ${Num.to_str(next_pos)}"))

parse_array : List U8, U64, U64 -> Result { value : JsonValue, pos : U64 } [JsonParseError Str]
parse_array = |bytes, pos, depth|
    after_bracket = skip_whitespace(bytes, pos + 1)
    when List.get(bytes, after_bracket) is
        Ok(']') -> Ok({ value: @JsonValue(Array([])), pos: after_bracket + 1 })
        _ -> collect_array_items(bytes, after_bracket, [], depth)

collect_array_items : List U8, U64, List JsonValue, U64 -> Result { value : JsonValue, pos : U64 } [JsonParseError Str]
collect_array_items = |bytes, pos, acc, depth|
    { value, pos: after_value } = parse_value(bytes, pos, depth + 1)?
    new_acc = List.append(acc, value)
    next_pos = skip_whitespace(bytes, after_value)
    when List.get(bytes, next_pos) is
        Ok(',') -> collect_array_items(bytes, skip_whitespace(bytes, next_pos + 1), new_acc, depth)
        Ok(']') -> Ok({ value: @JsonValue(Array(new_acc)), pos: next_pos + 1 })
        Ok(byte) -> Err(JsonParseError("Expected ',' or ']' but got '${byte_to_str(byte)}' at position ${Num.to_str(next_pos)}"))
        Err(_) -> Err(JsonParseError("Unexpected end of array at position ${Num.to_str(next_pos)}"))

# ── Helpers ──

skip_whitespace : List U8, U64 -> U64
skip_whitespace = |bytes, pos|
    when List.get(bytes, pos) is
        Ok(byte) ->
            if byte == ' ' || byte == '\n' || byte == '\r' || byte == '\t' then
                skip_whitespace(bytes, pos + 1)
            else
                pos

        Err(_) -> pos

byte_to_str : U8 -> Str
byte_to_str = |byte|
    Str.from_utf8([byte]) |> Result.with_default("?")

byte_to_hex : U8 -> Str
byte_to_hex = |byte|
    high = Num.shift_right_zf_by(byte, 4)
    low = Num.bitwise_and(byte, 0x0F)
    "${nibble_to_char(high)}${nibble_to_char(low)}"

nibble_to_char : U8 -> Str
nibble_to_char = |n|
    when n is
        0 -> "0"
        1 -> "1"
        2 -> "2"
        3 -> "3"
        4 -> "4"
        5 -> "5"
        6 -> "6"
        7 -> "7"
        8 -> "8"
        9 -> "9"
        10 -> "a"
        11 -> "b"
        12 -> "c"
        13 -> "d"
        14 -> "e"
        15 -> "f"
        _ -> "?"

# ── Tests ──

# Basic values
expect parse(Str.to_utf8("null")) == Ok(null)
expect parse(Str.to_utf8("true")) == Ok(bool(Bool.true))
expect parse(Str.to_utf8("false")) == Ok(bool(Bool.false))
expect parse(Str.to_utf8("42")) == Ok(number(42.0))
expect parse(Str.to_utf8("-3.14")) == Ok(number(-3.14))
expect parse(Str.to_utf8("0")) == Ok(number(0.0))
expect parse(Str.to_utf8("\"hello\"")) == Ok(string("hello"))
expect parse(Str.to_utf8("\"\"")) == Ok(string(""))

# String escapes
expect parse(Str.to_utf8("\"a\\nb\"")) == Ok(string("a\nb"))
expect parse(Str.to_utf8("\"a\\tb\"")) == Ok(string("a\tb"))
expect parse(Str.to_utf8("\"a\\\\b\"")) == Ok(string("a\\b"))
expect parse(Str.to_utf8("\"a\\/b\"")) == Ok(string("a/b"))
expect parse(Str.to_utf8("\"a\\\"b\"")) == Ok(string("a\"b"))

# Arrays
expect parse(Str.to_utf8("[]")) == Ok(array([]))
expect parse(Str.to_utf8("[1, 2, 3]")) == Ok(array([number(1.0), number(2.0), number(3.0)]))
expect parse(Str.to_utf8("[true, null, \"x\"]")) == Ok(array([bool(Bool.true), null, string("x")]))

# Objects
expect parse(Str.to_utf8("{}")) == Ok(object([]))
expect parse(Str.to_utf8("{\"a\": 1}")) == Ok(object([{ key: "a", value: number(1.0) }]))
expect
    result = parse(Str.to_utf8("{\"x\": [1, 2]}"))
    result == Ok(object([{ key: "x", value: array([number(1.0), number(2.0)]) }]))

# Nested
expect
    result = parse(Str.to_utf8("{\"a\": {\"b\": true}}"))
    result == Ok(object([{ key: "a", value: object([{ key: "b", value: bool(Bool.true) }]) }]))

# Whitespace
expect parse(Str.to_utf8("  42  ")) == Ok(number(42.0))
expect parse(Str.to_utf8(" { \"a\" : 1 } ")) == Ok(object([{ key: "a", value: number(1.0) }]))

# Error cases
expect parse(Str.to_utf8("")) |> Result.is_err
expect parse(Str.to_utf8("{")) |> Result.is_err
expect parse(Str.to_utf8("[")) |> Result.is_err
expect parse(Str.to_utf8("\"unterminated")) |> Result.is_err
expect parse(Str.to_utf8("42 extra")) |> Result.is_err
expect parse(Str.to_utf8("nul")) |> Result.is_err

# Accessors
expect get_field(object([{ key: "x", value: number(1.0) }]), "x") == Ok(number(1.0))
expect get_field(object([]), "x") |> Result.is_err
expect get_index(array([null, bool(Bool.true)]), 1) == Ok(bool(Bool.true))
expect get_index(array([]), 0) |> Result.is_err
expect get_str(string("hi")) == Ok("hi")
expect get_str(number(1.0)) |> Result.is_err
expect is_null(null) == Bool.true
expect is_null(string("")) == Bool.false
expect type_name(null) == "null"
expect type_name(array([])) == "array"

# Number parser: must reject invalid JSON numbers
expect parse(Str.to_utf8("+1")) |> Result.is_err
expect parse(Str.to_utf8("01")) |> Result.is_err
expect parse(Str.to_utf8("1.")) |> Result.is_err
expect parse(Str.to_utf8(".5")) |> Result.is_err
expect parse(Str.to_utf8("1e")) |> Result.is_err
expect parse(Str.to_utf8("--1")) |> Result.is_err
expect parse(Str.to_utf8("1.2.3")) |> Result.is_err

# Valid number edge cases
expect parse(Str.to_utf8("0.5")) == Ok(number(0.5))
expect parse(Str.to_utf8("-0")) == Ok(number(0.0))
expect parse(Str.to_utf8("1e10")) == Ok(number(1e10))
expect parse(Str.to_utf8("1E10")) == Ok(number(1e10))
expect parse(Str.to_utf8("1e+2")) == Ok(number(100.0))
expect parse(Str.to_utf8("1e-2")) == Ok(number(0.01))

# Unicode escapes
expect parse(Str.to_utf8("\"\\u0041\"")) == Ok(string("A"))
expect parse(Str.to_utf8("\"\\u00f6\"")) == Ok(string("ö"))

# Backspace and form feed escapes
expect parse(Str.to_utf8("\"a\\bc\"")) == Ok(string("a\u(08)c"))
expect parse(Str.to_utf8("\"a\\fc\"")) == Ok(string("a\u(0C)c"))

# Duplicate object keys: parser accepts, get_field returns first
expect
    result = parse(Str.to_utf8("{\"a\": 1, \"a\": 2}"))
    when result is
        Ok(obj) -> get_field(obj, "a") == Ok(number(1.0))
        Err(_) -> Bool.false

# Scalar value counting
expect count_scalar_values("hello") == 5
expect count_scalar_values("") == 0
expect count_scalar_values("ö") == 1
expect count_scalar_values("日本語") == 3

# ── Accessor edge cases ──

# get_field on non-object
expect get_field(string("hello"), "x") |> Result.is_err
expect get_field(array([]), "x") |> Result.is_err
expect get_field(null, "x") |> Result.is_err

# get_index on non-array
expect get_index(object([]), 0) |> Result.is_err
expect get_index(string("hi"), 0) |> Result.is_err
expect get_index(null, 0) |> Result.is_err

# get_bool on wrong types
expect get_bool(string("true")) |> Result.is_err
expect get_bool(number(1.0)) |> Result.is_err
expect get_bool(null) |> Result.is_err

# get_number on wrong types
expect get_number(string("42")) |> Result.is_err
expect get_number(bool(Bool.true)) |> Result.is_err

# get_array on wrong types
expect get_array(string("[]")) |> Result.is_err
expect get_array(object([])) |> Result.is_err

# get_object on wrong types
expect get_object(string("{}")) |> Result.is_err
expect get_object(array([])) |> Result.is_err

# to_inner round-trip
expect
    when to_inner(null) is
        Null -> Bool.true
        _ -> Bool.false
expect
    when to_inner(number(3.14)) is
        Number(n) -> Num.to_str(n) == Num.to_str(3.14)
        _ -> Bool.false

# type_name for all 6 types
expect type_name(null) == "null"
expect type_name(bool(Bool.true)) == "boolean"
expect type_name(bool(Bool.false)) == "boolean"
expect type_name(number(0.0)) == "number"
expect type_name(string("")) == "string"
expect type_name(array([])) == "array"
expect type_name(object([])) == "object"

# ── Equality edge cases ──

# Different types are not equal
expect null != bool(Bool.false)
expect number(0.0) != string("0")
expect array([]) != object([])
expect bool(Bool.true) != number(1.0)

# Object field order matters
expect
    a = object([{ key: "x", value: number(1.0) }, { key: "y", value: number(2.0) }])
    b = object([{ key: "y", value: number(2.0) }, { key: "x", value: number(1.0) }])
    a != b

# Nested equality
expect
    a = array([object([{ key: "id", value: number(1.0) }])])
    b = array([object([{ key: "id", value: number(1.0) }])])
    a == b

# ── Parser edge cases ──

# Trailing comma: must reject
expect parse(Str.to_utf8("[1,]")) |> Result.is_err
expect parse(Str.to_utf8("{\"a\":1,}")) |> Result.is_err

# Nested empty structures
expect parse(Str.to_utf8("[[], {}, [{}]]")) == Ok(array([array([]), object([]), array([object([])])]))

# String with only escape characters
expect parse(Str.to_utf8("\"\\\\\\\\\"")) == Ok(string("\\\\"))

# Large integer (within F64 safe integer range)
expect parse(Str.to_utf8("9007199254740992")) == Ok(number(9007199254740992.0))

# Negative zero
expect parse(Str.to_utf8("-0.0")) == Ok(number(0.0))

# Surrogate pair errors
expect parse(Str.to_utf8("\"\\uD800\"")) |> Result.is_err # lone high surrogate
expect parse(Str.to_utf8("\"\\uDC00\"")) |> Result.is_err # lone low surrogate
expect parse(Str.to_utf8("\"\\uD800\\u0041\"")) |> Result.is_err # high surrogate followed by non-low-surrogate

# Only whitespace
expect parse(Str.to_utf8("   ")) |> Result.is_err

# Object with multiple fields
expect
    result = parse(Str.to_utf8("{\"a\": 1, \"b\": \"two\", \"c\": true, \"d\": null}"))
    result == Ok(object([
        { key: "a", value: number(1.0) },
        { key: "b", value: string("two") },
        { key: "c", value: bool(Bool.true) },
        { key: "d", value: null },
    ]))

# Deeply nested
expect
    result = parse(Str.to_utf8("{\"a\":{\"b\":{\"c\":{\"d\":1}}}}"))
    when result is
        Ok(doc) ->
            a = get_field(doc, "a") |> Result.with_default(null)
            b = get_field(a, "b") |> Result.with_default(null)
            c = get_field(b, "c") |> Result.with_default(null)
            d = get_field(c, "d") |> Result.with_default(null)
            d == number(1.0)
        Err(_) -> Bool.false
