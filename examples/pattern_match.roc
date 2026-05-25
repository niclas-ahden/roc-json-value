## When you need exhaustive handling of every JSON type, unwrap with
## `to_inner` and pattern-match the resulting tag union.
##
## Run from the repo root with:
##     roc dev examples/pattern_match.roc
app [main!] {
    pf: platform "https://github.com/growthagent/basic-cli/releases/download/0.27.0/G-A6F5ny0IYDx4hmF3t_YPHUSR28c9ZXMBnh0FEJjwk.tar.br",
    json_value: "../package/main.roc",
}

import pf.Stdout
import json_value.JsonValue exposing [JsonValue]

describe : JsonValue -> Str
describe = |v|
    when JsonValue.to_inner(v) is
        Null -> "null"
        Bool(b) -> if b then "true" else "false"
        Number(n) -> "number ${Num.to_str(n)}"
        String(s) -> "string \"${s}\""
        Array(items) -> "array of ${Num.to_str(List.len(items))}"
        Object(fields) -> "object with ${Num.to_str(List.len(fields))} field(s)"

main! = |_args|
    doc = JsonValue.parse(Str.to_utf8("[42, \"hi\", null, {\"k\": true}]"))?
    items = JsonValue.get_array(doc)?

    List.for_each_try!(
        items,
        |item|
            Stdout.line!(describe(item)),
    )
