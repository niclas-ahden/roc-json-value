#!/usr/bin/env bash
set -eo pipefail

cd "$(dirname "$0")"

FILTER="${1:-}"
FAILED=0
PASSED=0

echo -n "Running: JsonValue ... "
if output=$(roc test package/JsonValue.roc --linker=legacy 2>&1); then
    echo "PASS"
    PASSED=$((PASSED + 1))
else
    echo "FAIL"
    echo "$output"
    FAILED=$((FAILED + 1))
fi

# JSONTestSuite (318 files from github.com/nst/JSONTestSuite)
echo -n "Running: JSONTestSuite (318 files) ... "
if output=$(roc dev tests/test_json_test_suite.roc --linker=legacy 2>&1); then
    echo "PASS"
    PASSED=$((PASSED + 1))
else
    echo "FAIL"
    echo "$output"
    FAILED=$((FAILED + 1))
fi

echo
echo "Results: $PASSED passed, $FAILED failed"

if [[ $FAILED -gt 0 ]]; then
    exit 1
fi
