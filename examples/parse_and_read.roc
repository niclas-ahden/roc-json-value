## Parse a small JSON document and pull two typed values out of it.
##
## Run from the repo root with:
##     roc dev examples/parse_and_read.roc
app [main!] {
    pf: platform "https://github.com/growthagent/basic-cli/releases/download/0.27.0/G-A6F5ny0IYDx4hmF3t_YPHUSR28c9ZXMBnh0FEJjwk.tar.br",
    json_value: "../package/main.roc",
}

import pf.Stdout
import json_value.JsonValue

main! = |_args|
    doc = JsonValue.parse(Str.to_utf8("{\"name\": \"Alice\", \"age\": 30}"))?

    name = JsonValue.get_field(doc, "name") |> Result.try(JsonValue.get_str)?
    age = JsonValue.get_field(doc, "age") |> Result.try(JsonValue.get_number)?

    Stdout.line!("${name} is ${Num.to_str(age)} years old")
