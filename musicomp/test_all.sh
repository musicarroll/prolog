#!/bin/sh
set -eu

project_dir=$(CDPATH= cd -- "$(dirname -- "$0")" && pwd)
cd "$project_dir"

for suite in tests/musicomp_tests.pl tests/diminution_tests.pl tests/grabner_florid_tests.pl; do
    printf '\nRunning %s\n' "$suite"
    swipl -q -s "$suite" -g run_tests,halt -t 'halt(1)'
done
