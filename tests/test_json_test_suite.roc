app [main!] {
    pf: platform "https://github.com/growthagent/basic-cli/releases/download/0.27.0/G-A6F5ny0IYDx4hmF3t_YPHUSR28c9ZXMBnh0FEJjwk.tar.br",
    json_value: "../package/main.roc",
}

import pf.Arg
import pf.Dir
import pf.File
import pf.Path
import pf.Stdout

import json_value.JsonValue

## Runs the JSONTestSuite (https://github.com/nst/JSONTestSuite) against our parser.
##
## File-name prefix convention from the upstream suite:
##   y_*  must be accepted as valid JSON
##   n_*  must be rejected
##   i_*  implementation-defined (skipped here)
##
## A regression in any `y_*` or `n_*` case fails the test with a non-zero
## exit code. We collect every mismatch into a list and Err out at the end,
## so CI can rely on the exit code as the source of truth.

main! : List Arg.Arg => Result {} _
main! = |_args|
    entries = Dir.list!("tests/json_test_suite")
        |> Result.map_err(|e| DirListFailed(Inspect.to_str(e)))?

    json_files =
        entries
        |> List.map(Path.display)
        |> List.keep_if(|name| Str.ends_with(name, ".json"))

    mandatory = List.keep_if(json_files, |p|
        n = p |> Str.split_on("/") |> List.last |> Result.with_default(p)
        Str.starts_with(n, "y_") or Str.starts_with(n, "n_"))

    _ = Stdout.line!("Found ${Num.to_str(List.len(json_files))} files (${Num.to_str(List.len(mandatory))} mandatory, the rest are i_* and skipped).")?

    failures = List.walk!(json_files, [], |acc, file_path|
        file_name = file_path |> Str.split_on("/") |> List.last |> Result.with_default(file_path)

        when File.read_bytes!(file_path) is
            Err(e) ->
                List.append(acc, { file_name, reason: "read failed: ${Inspect.to_str(e)}" })

            Ok(bytes) ->
                parse_result = JsonValue.parse(bytes)

                if Str.starts_with(file_name, "y_") then
                    when parse_result is
                        Ok(_) -> acc
                        Err(JsonParseError(msg)) ->
                            List.append(acc, { file_name, reason: "should accept: ${msg}" })
                else if Str.starts_with(file_name, "n_") then
                    when parse_result is
                        Ok(_) ->
                            List.append(acc, { file_name, reason: "should reject" })
                        Err(_) -> acc
                else
                    acc # i_* and anything else: skipped
    )

    if List.is_empty(failures) then
        _ = Stdout.line!("JSONTestSuite: all ${Num.to_str(List.len(mandatory))} mandatory cases passed.")?
        Ok({})
    else
        _ = Stdout.line!("JSONTestSuite: ${Num.to_str(List.len(failures))} failure(s):")?
        _ = List.for_each!(failures, |f|
            _ = Stdout.line!("  ${f.file_name}: ${f.reason}")
            {})
        Err(JsonTestSuiteFailed(List.len(failures)))
