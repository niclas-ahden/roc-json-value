## Walk an array of objects whose length is unknown until runtime.
##
## Run from the repo root with:
##     roc dev examples/walk_array.roc
app [main!] {
    pf: platform "https://github.com/growthagent/basic-cli/releases/download/0.27.0/G-A6F5ny0IYDx4hmF3t_YPHUSR28c9ZXMBnh0FEJjwk.tar.br",
    json_value: "../package/main.roc",
}

import pf.Stdout
import json_value.JsonValue

main! = |_args|
    json =
        """
        {"users": [
            {"name": "Alice", "age": 30},
            {"name": "Bob",   "age": 25}
        ]}
        """

    doc = JsonValue.parse(Str.to_utf8(json))?
    users = JsonValue.get_field(doc, "users") |> Result.try(JsonValue.get_array)?

    List.for_each_try!(
        users,
        |user|
            name = JsonValue.get_field(user, "name") |> Result.try(JsonValue.get_str)?
            Stdout.line!("- ${name}"),
    )
