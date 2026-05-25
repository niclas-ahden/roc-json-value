# JsonValue

Parse and inspect JSON when you don't know its shape at compile time.

[roc-json](https://github.com/lukewilliamboswell/roc-json) is the standard way to work with JSON in Roc. It decodes JSON into typed records, which is safe, fast, and ergonomic. Use it when you know the structure.

This package is for when you don't. If you're reading an OpenAPI spec, walking a config file, or validating a payload against a schema discovered at runtime, you need a way to parse JSON into a tree and inspect it field by field without declaring types upfront. That's what `JsonValue` does.

## Examples

See runnable examples [`examples/`](./examples):

- [`parse_and_read.roc`](./examples/parse_and_read.roc): parse a JSON document and pull typed fields out.
- [`walk_array.roc`](./examples/walk_array.roc): iterate an array of objects whose length is unknown until runtime.
- [`pattern_match.roc`](./examples/pattern_match.roc): use `to_inner` for exhaustive handling of every JSON type.

Run any of them with `roc dev examples/<name>.roc` from the repo root.

## API

The public surface is small. Full reference: <https://niclas-ahden.github.io/roc-json-value/>.

- **Parsing**: `parse` (see its doc comment for RFC-conformance details and limits).
- **Inspecting**: `get_field`, `get_index`, `get_str`, `get_bool`, `get_number`, `get_array`, `get_object`, `is_null`, `type_name`.
- **Pattern matching**: `to_inner` unwraps the opaque type to its underlying tag union.
- **Constructing**: `null`, `bool`, `number`, `string`, `array`, `object`. Useful for building test fixtures.

## Testing

Tested against the [JSONTestSuite](https://github.com/nst/JSONTestSuite). 283 mandatory cases all pass. Run locally with `./tests.sh`.
