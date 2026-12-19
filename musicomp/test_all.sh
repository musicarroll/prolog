#!/bin/sh
set -eu

project_dir=$(CDPATH= cd -- "$(dirname -- "$0")" && pwd)
cd "$project_dir"

for suite in tests/musicomp_tests.pl tests/diminution_tests.pl tests/grabner_florid_tests.pl tests/triple_meter_tests.pl tests/complementary_rhythm_tests.pl tests/minor_scales_tests.pl tests/expert_analyzer_tests.pl tests/expert_search_tests.pl tests/expert_profile_audit_tests.pl tests/expert_profile_semantics_tests.pl tests/expert_provenance_tests.pl tests/expert_partial_score_tests.pl tests/expert_exception_tests.pl tests/expert_second_species_tests.pl tests/expert_third_species_tests.pl tests/expert_fourth_species_tests.pl; do
    printf '\nRunning %s\n' "$suite"
    swipl -q -s "$suite" -g run_tests,halt -t 'halt(1)'
done
