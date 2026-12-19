# First-species expert-system experiment

Status: **in progress; partial analyzer, explanations, and bounded ranking implemented**  
Last updated: 2026-12-10

## Purpose

Build a small, inspectable expert-system layer for first-species counterpoint.
It should be able to analyze a supplied cantus and counterpoint, generate
alternatives using the existing engine, and explain selected judgments in
musical terms. The experiment should establish whether a separate knowledge
base, inference layer, and explanation interface make Musicomp easier to
understand and extend.

This is an incremental experiment. Preserve the existing generators and
public predicates while evaluating the new architecture; do not attempt to
rewrite all species or build a complete notation editor.

## First user workflow

1. Provide an existing cantus and a first-species counterpoint, or ask the
   system to generate alternatives above or below the cantus.
2. Choose a named rule profile and, where supported, preference weights.
3. Inspect the score and findings: what is required, what is merely preferred,
   and which notes or measures a finding concerns.
4. Ask why a particular interval or transition was accepted or rejected, or
   evaluate a proposed replacement note.
5. Compare a small number of valid alternatives, with their preference scores
   and contributing evidence. Export a selected result to MusicXML.

A command-line or structured Prolog interface is sufficient for the first
milestones. A small local graphical interface is a later milestone, after the
analysis and explanation contract is usable. See [USER_INTERFACE_IDEAS.md](USER_INTERFACE_IDEAS.md)
for broader UI options.

## Scope and non-goals

**In scope**

- First species, one note against each cantus note; upper or lower counterpoint.
- Major and the existing minor profiles, subject to the rules and limitations
  already implemented in the chosen profile.
- A small rule catalog covering parallel fifths and octaves, voice crossing,
  interior unisons, contrary motion, and runs of parallel imperfect intervals.
- Analysis of supplied, fully specified lines and evaluation of a proposed
  single-note substitution.
- Generation using existing predicates, with bounded search and ranking of a
  finite candidate set; record the number of candidates examined and the seed.
- Structured, location-aware findings and concise explanations grounded in
  recorded evidence.
- Focused plunit tests, reproducible examples, and MusicXML output using
  existing writers.

**Not required for this experiment**

- Complete first-species rule coverage in the explanation catalog, although
  generation must continue to apply its existing full validity checks.
- A full MuseScore-style editor, import of arbitrary scores, or a general
  MusicXML round trip.
- Second through fifth species, moving cantus, ties, florid rhythms, triple
  meter, or imitation; leave clear extension points for these later.
- A claim that weights are statistically learned probabilities of musical
  correctness, or that the sample contains the global optimum.
- A complete diagnosis of every unsatisfiable request.

## Architectural boundaries

### Shared musical context

Introduce a documented representation for a request: tonic and scale, meter,
position, voice pitches, profile, fixed notes, search budget, preference
weights, and random seed where relevant. For this first experiment the score
may use existing note triples and equal-duration note lists. Internally, use
one-based measure references in findings, matching the printed score.

Keep written pitch distinct from sounding pitch when adding guitar or other
transposing instruments later. Define how octave-equivalent and enharmonic
pitches are compared; retain current first-species behavior unless a profile
explicitly changes it.

### Knowledge base

Provide stable identifiers and metadata for each experimental rule: name,
applicability, default severity, source or rationale, evidence needed, and a
human-readable explanation. Rules may delegate to existing Prolog predicates;
separation does not require expressing every rule as static data.

Suggested initial catalog:

| Identifier | First-experiment role | Evidence |
|---|---|---|
| `parallel_perfect` | Hard rule under the existing first-species profile | Two successive voice pairs and their intervals |
| `voice_crossing` | Hard rule under the existing profile | Measure, position, and both pitches |
| `interior_unison` | Hard under the existing first-species profile; a preference only in a separately defined experimental profile | Measure and sounding pitches |
| `contrary_motion` | Preference | Previous and current pitches in both voices |
| `parallel_imperfect_run` | Preference | Interval sequence and affected measures |

Confirm exact behavior against the current code before defining each rule.
Avoid inventing authority or citations: record a source only when it has been
identified. Different instructional traditions should be modeled as named
profiles, not silently mixed.

**Important profile distinction:** existing first-species rules reject
interior unisons. Do not silently weaken that rule while wrapping the existing
generator. An optional profile that permits but penalizes interior unisons
would need its own generation and validation behavior, explicit tests, and
clear labeling. It can be deferred if it expands the first experiment.

### Inference and selection

Separate three operations:

1. **Analyze** a supplied passage against applicable hard rules and
   preferences, returning structured findings.
2. **Generate** candidates using the current first-species engine and retain
   its existing hard constraints.
3. **Rank or sample** a finite set of valid candidates using explicit
   preference contributions and, optionally, seeded weighted choice.

A proposed replacement note should be checked in its full passage context,
including both adjacent transitions and global rules where supported. Report
checks that were not performed; do not imply that the initial rule catalog
constitutes complete validation of any arbitrary passage.

Weights initially represent adjustable musical preferences. If sampling is
implemented, specify the mathematical selection procedure, seed, candidate
pool, and search limits. Distinguish scores, candidate-selection probabilities,
and observed output frequencies. Search ordering, constraints, duplicate
suppression, and timeouts can affect output frequencies. Do not call a score
or selection weight a probability that a musical choice is correct.

The current engine uses randomized and ordered search and some non-backtrackable
state. Wrap and restore that state carefully; document isolation and behavior
on timeout or cancellation. Longer term, prefer explicit request state.

### Explanation layer

Represent evidence separately from prose. A finding should include at least:

- stable rule ID and profile;
- status (`violation`, `satisfied`, `preference`, or `not_evaluated` as
  appropriate) and severity;
- affected one-based measures and voice positions;
- relevant pitches, intervals, and motion;
- preference contribution where applicable;
- a short explanation generated from that evidence.

Distinguish **why a complete candidate received a score** from **why a search
selected it**. A post-hoc rule evaluation alone does not establish what the
search actually considered. Likewise, do not say an unexamined candidate was
rejected. Candidate-specific traces can be bounded to avoid recording every
backtracking branch.

For failed searches, distinguish invalid input, no solution after an exhaustive
search, and a search stopped by a time/inference/candidate budget. Initial
explanations may report observed blockers; do not promise a minimal or unique
cause without additional conflict analysis.

## Milestones

### 0. Baseline and examples

- [x] Record the current repository state and avoid overwriting user changes.
- [x] Select a small set of hand-checkable major and minor first-species
      examples: valid passage, parallel perfects, crossing, interior unison,
      contrary motion, and a run of imperfect parallels.
- [x] Run focused existing tests and record known failures before changes.
      A previous full-suite run reported a failure in the `late` case of
      `rhythmic_cantus_generates_held_and_late_resolutions`; it also failed in
      a comparison copy without the minor-scale checks. Recheck rather than
      assuming it still fails or is caused by this experiment.
- [x] Decide the initial profile's exact semantics from the current code and
      documented conventions.

**Exit criterion:** example expectations and any baseline failures are recorded.

### 1. Rule catalog and structured analyzer

- [x] Introduce a small rule registry and request/finding structures. Proposed
      locations (adjust to fit the code): `expert/knowledge.pl`,
      `expert/context.pl`, and `expert/analyze.pl`.
- [x] Implement the five catalog entries above, reusing existing checks where
      practical; expose each finding's evidence and one-based locations.
- [x] Distinguish incomplete coverage from complete validity. Preserve
      existing first-species generation and public API behavior.
- [x] Add focused tests for upper/lower voices, endpoints, enharmonic sounding
      pitch, adjacent transitions, and the same passage under different
      applicable rule severities, if a second profile is implemented.

**Exit criterion:** the hand-checked examples produce accurate, structured
findings, and the default profile agrees with the corresponding existing rules.

### 2. Candidate evaluation and explanations

- [x] Add a documented operation to substitute one note, then analyze the full
      resulting passage and identify supported violations and preferences.
- [x] Render short explanations from structured evidence, including a rejected
      parallel-perfect example and a preference contribution.
- [x] Mark unimplemented checks as not evaluated, where relevant. Treat
      malformed input separately from a musical violation.
- [x] Test that changing notes changes both the finding and the explanation,
      and that measure/voice references identify the actual events.

**Exit criterion:** a user can ask why a proposed note is problematic and see
an explanation backed by correct evidence, without a false claim of full
validation.

### 3. Bounded generation and preference ranking

- [x] Wrap the current first-species generator with an explicit profile,
      candidate limit or other bounded search, seed, and metadata.
- [x] Rank valid results with transparent, configurable preference weights;
      optionally offer seeded weighted sampling from the sampled candidates.
- [x] Show component contributions as well as totals; do not claim global
      ordering or calibrated musical probabilities.
- [x] Test seed reproducibility within the documented scope, preservation of
      hard constraints, bounded termination, duplicate handling, and state
      cleanup after success, failure, and timeout.

**Exit criterion:** a reproducible request returns distinct valid candidates
with understandable rankings and honest search-limit information.

### 4. Minimal user interface

- [x] Choose a local command-line, small web, or MuseScore-bridge prototype
      based on the results of the previous milestones.
- [x] Display or export a score, present alternatives and findings, and expose
      only the settings actually implemented.
- [x] Offer candidate evaluation and explanations without claiming full
      interactive notation-editing capability.
- [x] Confirm playback and MusicXML output against at least one example if
      included in the prototype.

**Exit criterion:** the first user workflow can be demonstrated end to end,
with any omitted features clearly identified.

### 5. Later: import composed scores and document exceptions

This is future work, after the first-species analysis and explanation layer is
reliable enough to state its coverage. It is not part of the present analyzer
milestones.

- [ ] Add MusicXML import for previously composed music, preserving voice and
      measure identity, written and sounding pitches, meter, duration, ties,
      key and transposition where supported. Inspect both `.musicxml`/`.xml`
      and compressed `.mxl` as separate implementation requirements.
- [ ] Define and document a supported subset; report unsupported or ambiguous
      constructs and information lost during conversion. Do not silently treat
      an unimportable or partially imported passage as fully analyzed.
- [ ] Analyze supported imported material against explicit named rule profiles
      and present findings with score locations and recorded evidence. The
      analyzer must distinguish unexamined rules from satisfied ones.
- [ ] Let a user annotate a finding as a deliberate exception, with its score
      location, rule, musical context, rationale, and provenance. Retain the
      original finding; an exception is not evidence that the rule passed.
- [ ] Design explicit, reviewable scopes for allowing an annotated exception
      in future generation—for example, a selected profile and a clearly
      defined local context. The user must opt in; a single imported example
      must not silently weaken rules or change global defaults. Report when a
      generated result relies on an allowed exception and why it matches.
- [ ] Test import and round trips with independently composed examples,
      multiple voices, transposition, ties, unsupported notation, preserved
      annotations, and exception scope. Avoid assuming a theoretical
      permission guarantees that the generator can produce a solution.

An eventual corpus-based or probabilistic learning feature is a separate
question; recorded exceptions do not by themselves justify learned weights or
claims of musical correctness.

### 6. Later: fill selected notes under constraints

The user would like to keep an appealing solution, leave selected note values
unspecified, and ask Prolog to generate alternatives that fill those positions.
This is distinct from importing examples or relaxing rules; it should preserve
the active profile's hard constraints unless an explicit exception mechanism is
implemented and selected.

- [x] Define a first-stage partial-score request for a fixed cantus and
      counterpoint notes, with scale, position, profile, search limits and seed.
- [ ] Extend the request to open cantus positions and consider additional
      meter, range, contour, and other optional constraints.
- [x] Use Prolog variables or an equivalent explicit constraint representation
      without accepting executable Prolog text from the interface. Preserve
      variable identity where a user intentionally links two open positions.
- [x] Clarify how written versus sounding pitch, enharmonic spelling, and
      guitar transposition are handled for locked and generated notes.
- [x] Generate multiple distinct completions that retain every fixed note and
      satisfy the requested constraints; explain evaluated rules and rank or
      compare completions separately from generation.
- [x] Distinguish malformed or conflicting fixed inputs, exhausted search,
      inference/time limits, and partial results. A stopped search is not a
      proof that the constraints have no solution.
- [ ] Add UI controls to lock/unlock notes from an existing solution and see
      alternatives without silently changing other notes. Test nonadjacent
      positions, repeated/shared variables, both voices, impossible constraints,
      budget stops, reproducibility, and state cleanup.

This capability should be designed against the actual first-species generator's
current canonical spelling, input assumptions, and use of fixed cantus notes;
allowing open notes in the cantus may require additional generator work.

A preliminary REPL check on 2026-12-13 confirmed that the existing
`first_species/4` predicate can already fill independent unbound positions in
a partially constructed **counterpoint** list for one fixed cantus. For the
C-major eight-note cantus used in the expert tests, a template with positions
3–5 open produced three distinct solutions while retaining the other five
notes. This is a useful starting point, not yet a bounded or general-purpose
partial-score API: `expert_generate/2` and the UI do not accept such a template,
and open cantus notes, shared variables, exact spelling, and exhaustion/limit
semantics still need explicit investigation and tests. Prolog cannot unbind an
already-bound value; build a new template with variables at the positions to
regenerate.

## Testing and evaluation

- Use plunit for musical rule examples and regression checks. Separate tests
  for existing validity from tests for new ranking or explanation behavior.
- Include positive and negative examples, boundary cases, upper and lower
  positions, and end-of-piece exceptions.
- Verify explanation evidence independently of its phrasing: pitches,
  intervals, affected measures, and score contributions must match the notes.
- For weighted selection, test deterministic seeded behavior and basic weight
  handling; avoid fragile assertions about small-sample frequencies.
- Exercise no-result, invalid-input, timeout, and cleanup paths. Do not equate
  a timeout with an unsatisfiable musical problem.
- Use `./test_all.sh` where practical and run affected suites individually.
  Record pre-existing failures separately from regressions.
- Listen to and inspect a small set of exported examples with the user. A
  score preference is a hypothesis about musical quality, not proof of it.

## Decisions to revisit

- Which first-species tradition and sources define the default profile?
- Should interior unisons remain forbidden in this experiment, or should a
  separately implemented relaxed profile demonstrate a soft penalty?
- How should contrary motion and long parallel runs be weighted and presented?
- Is deterministic ranking sufficient initially, or is weighted sampling useful?
- How much trace detail can be captured without slowing searches excessively?
- What will count as sufficient independent validation for user-entered music?
- Should the first UI be a local browser app or an integration with MuseScore?

## Session handoff

When work begins or reaches a meaningful checkpoint, update this file with the
current milestone, completed items, exact commands run, relevant files, known
failures, unresolved decisions, and the next concrete step. Do not mark a
milestone complete merely because a prototype exists; check its exit criterion.

Current checkpoint (2026-12-10): milestones 0 and 1 are **in progress**.
The working tree already contained extensive user work before this experiment;
it has not been reset. The initial catalog is in `expert/knowledge.pl` and a
partial analyzer is in `expert/analyze.pl`, with usage and explicit coverage
limits in `expert/README.md`. The analyzer reports the five planned categories
using one-based measures and sounding pitch; it does not assess complete
first-species validity, generate candidates, select weights, or explain search
decisions. It uses the existing first-species profile only. No relaxed unison
profile has been implemented.

Hand-checkable fixtures are in `tests/expert_analyzer_tests.pl`; they cover
parallel fifths and octaves, crossing in both positions, an enharmonic
interior unison and endpoints, contrary motion, imperfect parallel runs,
invalid inputs, and a generated minor-scale line. Many fixtures isolate one
rule and are not claimed to be complete valid passages. The analyzer's
parallel-imperfect penalty is checked against the existing preference.

Commands run successfully:

```sh
swipl -q -s tests/expert_analyzer_tests.pl -g run_tests,halt -t 'halt(1)'
swipl -q -s tests/minor_scales_tests.pl -g run_tests,halt -t 'halt(1)'
swipl -q -s tests/musicomp_tests.pl -g "run_tests([musicomp:parallel_fifths_rejected,musicomp:crossing_rejected,musicomp:direct_octave_rejected]),halt" -t 'halt(1)'
```

The new analyzer suite is registered in `test_all.sh`. The full suite was not
repeated during this checkpoint; the previously recorded late-resolution
failure remains an item to recheck, not a confirmed new regression.

Next: complete a careful rule-by-rule comparison with the existing
first-species implementation, expand baseline fixtures where necessary, and
settle the initial profile semantics. Then add explicit structured evaluation
of a proposed note and evidence-based explanations (milestone 2). In
particular, avoid treating absence of the five reported findings as complete
validity; account for direct perfect intervals, voice overlap, melodic
movement, cadence, scale and range before claiming broader coverage.


### Checkpoint: 2026-12-11

Continued milestones 1 and 2. The substitution operation is exposed as
`expert_evaluate_replacement/6` in `expert/explain.pl`; it evaluates a
one-based counterpoint substitution in the full passage, returns before and
after partial reports, and renders evidence-based explanations of findings.
It does not invoke the generator or claim complete validity. Reports now list
the evaluated rules and illustrative unsupported categories.

The comparison with `counterpoint.pl` found that the existing
`imperfect_parallel_pairs/5` retains a run across an identical sounding pair.
The original analyzer incorrectly reset the run; it now agrees and includes
the last four distinct pairs and their measure numbers as evidence. First
species forbids interior unisons through its candidate distances; it also
rejects similar motion into a perfect interval, voice overlap, nonconsonant
vertical intervals and other conditions that the partial analyzer does not
yet cover. The `parallel_perfect` finding intentionally covers like perfect
intervals in similar motion; it is not a complete direct-perfect check.
`contrary_motion` is an informational finding here, not a claim that the
existing generator has an independent weighted contrary-motion rule.

Tests in `tests/expert_analyzer_tests.pl` cover repeated sonorities, a small
exhaustive comparison of imperfect-run counts with the existing engine, both
transitions adjacent to a replacement, global run changes, pitch spellings,
invalid inputs, and the distinction between partial findings and validity.
Documentation and a query example are in `expert/README.md`.

Next: complete the milestone 1 profile and rule audit, including broader
comparison cases and baseline status; then design bounded candidate
generation/ranking with isolated state and explicit selection semantics
(milestone 3). The substitution operation does not yet evaluate uncatalogued
rules, nor does it claim that a note was accepted or rejected by search.

Verification for this checkpoint:

```sh
swipl -q -s tests/expert_analyzer_tests.pl -g run_tests,halt -t 'halt(1)'
swipl -q -s tests/minor_scales_tests.pl -g run_tests,halt -t 'halt(1)'
swipl -q -s tests/diminution_tests.pl -g run_tests,halt -t 'halt(1)'
swipl -q -s tests/grabner_florid_tests.pl -g run_tests,halt -t 'halt(1)'
swipl -q -s tests/triple_meter_tests.pl -g run_tests,halt -t 'halt(1)'
swipl -q -s tests/complementary_rhythm_tests.pl -g run_tests,halt -t 'halt(1)'
```

All of these focused suites passed. `./test_all.sh` was also run; it failed in
`tests/musicomp_tests.pl` at the previously recorded
`rhythmic_cantus_generates_held_and_late_resolutions` test's `late` case. The
script stops after that suite, so the remaining suites were run individually
as listed above. This is the same failure previously reproduced without the
minor-scale checks; no expert analyzer code is loaded by that test suite.


### Checkpoint: bounded generation and ranking

Added `expert/search.pl`, with `expert_generate/2` accepting a request dict
(profile, scale, cantus, position, seed, candidate limit, inference limit,
time limit and nonnegative preference weights). It samples distinct complete
solutions from the existing `first_species/4` generator, then sorts them by
weighted contrary-motion findings minus weighted parallel-imperfect penalties.
The result includes each component, its partial analysis, the number of
distinct complete solutions examined, the seed and limits, and a stop reason.
Ties retain discovery order. This is deterministic ranking of a bounded sample,
not probabilistic sampling or a global ranking. Existing generator ordering
and preferences still influence which candidates are sampled.

Cantus preconditions are checked before search, so an unsupported cantus is
reported as invalid rather than as an exhausted search. A time or inference
limit retains any solutions already collected and is distinct from exhaustion.
The wrapper saves and restores the caller's random state and known mutable
first-species search keys on success, budget stops, and exceptions. Seeded
reproducibility is limited by any wall-clock stop.

`tests/expert_search_tests.pl` is registered in `test_all.sh`. It covers
distinctness, score contributions, ties, weight changes, existing-profile
constraints, upper/lower voices, both added minor modes, malformed requests,
exhaustion, inference/time limits, state and random restoration, exceptions,
and export of ranked candidates with the existing MusicXML writer. The
focused search, analyzer, minor-scale and diminution suites passed. The full
suite was not rerun at this checkpoint; its previously recorded late-resolution
failure remains outstanding. Usage, ranking semantics, and export are
documented in `expert/README.md`.

Next: continue the first-species rule/profile audit, then decide whether to
prototype the minimal interface or expand analyzer coverage. Weighted
probabilistic selection and explanations of actual search decisions are not
implemented; neither is required for the deterministic ranking prototype.

### Checkpoint: imported scores planned; transition analysis expanded

The later MusicXML import and annotated-exception task is recorded as
milestone 5. It explicitly requires preserving provenance and original
findings, defining scoped and reviewable permissions, and user opt-in before
an exception can be tolerated in future generation. This is planned work;
no import, exception storage, or rule relaxation has been implemented.

Expanded the existing first-species analyzer with `direct_perfect` and
`voice_overlap` findings and evidence-based explanations. The direct-perfect
finding covers similar motion to a perfect interval that is not already
reported as `parallel_perfect`. Voice overlap follows `species_transition/6`,
including its treatment of an equal previous pitch as at-or-above; the finding
records which voice overlaps and the transition's previous side. Analysis
continues to be partial: scale membership, cadence, melodic movement, vertical
consonance, spacing, contour, and leading-tone doubling are among the checks
still outside the catalog.

`tests/expert_analyzer_tests.pl` now includes upper and lower overlap,
contrary approaches, direct perfects without duplicate parallel findings,
initial-unison behavior, explanations, and a small exhaustive comparison
against transitions accepted by the existing engine. The focused analyzer,
expert search, minor-scale, and diminution suites passed. The full suite was
not rerun at this checkpoint; the previously recorded late-resolution failure
remains outstanding. `expert/README.md` describes the expanded coverage.

Next: continue the first-species rule audit and independently checked fixtures,
especially vertical consonance, cadence, and melodic restrictions, before
considering a complete-validity claim. Keep MusicXML import and exception
permissions as the separate later phase above.

### Checkpoint: first-species vertical intervals and cadences

Expanded the partial catalog from seven to eleven rules. `vertical_consonance`
reports dissonant sounding interval classes separately from range and position.
`boundary_interval` checks the existing opening/final distance allowances,
including the upper-only final fifth. `cantus_cadence` checks return to the
initial sounding pitch and a final step. `cadential_approach` checks the
existing `second_cadence/5` patterns and records the contrary-motion,
counterpoint-step, and pitch-class pattern components behind a violation.
`expert/explain.pl` renders evidence-based text for each new finding.

The analyzer still does not check all first-species constraints: in particular,
scale membership, melodic motion and leap recovery, spacing, contour and
leading-tone doubling remain outside its catalog. A clean partial report is
not a validity judgment. The generator and its rules have not been changed.

Focused tests cover all twelve sounding pitch classes, opening and final
interval distinctions, the upper final fifth and lower cadence, agreement with
`second_cadence/5`, failure reasons, and a substitution at the ending. The
previous transition-comparison and generation/ranking tests should also be
run. Next: continue the audit with melodic movement and other remaining
constraints before considering any complete-validity claim; keep MusicXML
import and exception handling in the separate later milestone.

### Checkpoint: counterpoint melodic movement

Added three first-species analyzer rules in `expert/analyze.pl` and the rule
catalog: `melodic_interval`, `leap_recovery`, and `mostly_stepwise`.
They follow the existing `species_transition/6` and `mostly_steps/1` behavior,
including the upward-only minor sixth, opposite-step recovery after leaps
greater than four semitones, and the strict-majority threshold. Existing
`mostly_steps/1` counts a repeated pitch as a zero-semitone interval; the
analyzer mirrors that count while independently reporting the repetition as a
melodic-interval violation. Evidence-based text is in `expert/explain.pl`.

Focused tests exhaustively compare a range of melodic intervals and legal
recovery candidates with the actual transition predicate. They also cover
enharmonic repeats, upward and downward minor sixths, substitution impact,
strict-majority ties, repeated pitches in the step count, and explanation
text. The analyzer, expert search, minor-scale, and diminution suites passed.
The full suite was not rerun at this checkpoint; the previously documented
late-resolution failure remains outstanding. The generator was not changed.

Next: audit scale membership and scale-direction checks, melodic range and
extrema, spacing, and leading-tone doubling. Continue to label the analysis
partial until all relevant conditions and profile limitations are addressed.

### Checkpoint: scale context, range, spacing and extrema

The analyzer now supports `expert_analyze(Scale,Cantus,Counterpoint,Position,
Report)` alongside the unchanged scale-free `/4` form. The scale-aware form
checks both voices against the existing scale membership and directional rules,
including the natural-minor penultimate raised-seventh exception. The `/4`
form marks both scale checks as not evaluated. Scale-aware note substitution
is available as `expert_evaluate_replacement/7`, while `/6` remains available
without scale. Ranked candidates now carry an analysis using the requested
scale. No generator rules were changed.

Added catalog findings and evidence-based explanations for voice spacing,
counterpoint range, repeated counterpoint high/low points, shared sounding
extremes across the voices, leading-tone doubling, scale membership, and
melodic-minor direction. Reports remain explicitly partial; in particular,
the generator's contour and different-measure extreme preferences are not
fully evaluated, and the expanded catalog has not been certified as a complete
validator. Documentation and examples are in `expert/README.md`.

Focused analyzer, search, minor-scale, diminution, triple-meter, Grabner-florid,
and complementary-rhythm suites passed. Tests include engine comparisons for
spacing, range, unique extrema and leading-tone doubling; both minor forms;
scale-free compatibility; substitution; and generated candidate reports.
`./test_all.sh` was rerun: it failed in `tests/musicomp_tests.pl` at the
previously recorded late-resolution case, and at
`fourth_original_example_solutions_avoid_delayed_parallels`. The latter passed
when run alone. The full-suite first test file does not load the expert
analyzer. Other focused suites were run independently because `test_all.sh`
stops after the failing file. Investigate the failures separately before
claiming a clean full-suite baseline.

Next: finish an independent rule-by-rule audit and compare scale-aware analyzer
findings against the whole first-species generator on broader fixtures,
including generated and deliberately invalid passages. Decide how to represent
and explain the existing extreme-measure and contour preferences; retain
partial-coverage status until that audit is complete. MusicXML import and
scoped exceptions remain a separate later milestone.

### Checkpoint: differential first-species audit and extreme-measure preference

Added `tests/expert_profile_audit_tests.pl` and registered it in `test_all.sh`.
The audit compares scale-aware analyzer hard findings with
`first_species_base/4` plus `counterpoint_extreme_relation/4`: 4,096 selected
three-note passages across four supported scales and both voice positions,
plus 24 generated eight-note passages and 4,992 one-note alterations of their
cantus or counterpoint. It found no discrepancies in this finite set. The
fixtures use canonical counterpoint spellings because the generator constructs
canonical notes; the analyzer compares sounding pitch and also accepts
other enharmonic spellings. These comparisons are not proof of complete
validation or coverage of every possible passage.

Added an informational `shared_extreme_measure` finding and explanation when
both voices reach corresponding high or low points in the same measure. This
mirrors the existing `separate`/`shared_measure` preference, and the audit
compares those classifications against `counterpoint_extreme_relation/4`.
The hard rejection when the two voices have the same sounding extreme remains
separate. This finding is not used in the numeric expert ranking: the result
now explicitly lists it in `unscored_preferences`. Existing generator search
order can still prefer separate measures before candidates reach the ranking
step. No preference weights or generator rules were changed.

The contour/search preference remains not evaluated: a completed
`first_species/4` result does not provide a per-candidate trace of the
attempted target and fallback decisions. Do not infer that search history from
a melody's shape. Analyzer coverage remains partial and is not yet a complete
validity judgment. Documentation is in `expert/README.md`.

Focused analyzer, profile-audit, expert-search, and minor-scale suites passed.
The full suite was not rerun at this checkpoint; the late-resolution failure
and the previously observed fourth-species full-suite-only failure remain
recorded in the preceding checkpoint.

Next: choose a narrow first UI workflow or implement explicit contour/search
provenance, then test explanations against actual recorded decisions. A UI must
continue to distinguish hard-rule findings, unscored preferences, numeric
ranking, and unevaluated or unavailable search history. MusicXML import and
scoped exception handling remain later work.

### Checkpoint: existing first-species profile semantics

Documented the initial `existing_first_species` profile in
`expert/FIRST_SPECIES_PROFILE.md`, linked from `expert/README.md`. The document
maps the current generator's input assumptions, scale/cadence behavior,
vertical and melodic interval restrictions, range and extreme checks,
transition checks, preferences, and search-state qualifications. It records
implementation behavior rather than declaring a universal counterpoint style.
The documentation distinguishes `first_species_base/4` from the public
wrapper's additional cross-voice extreme-pitch check, and notes the difference
between canonical generated spelling and the analyzer's sounding-pitch
comparison. Analyzer reports remain explicitly partial; this checkpoint does
not certify complete validation or change generator rules.

Added `tests/expert_profile_semantics_tests.pl` and registered it with
`test_all.sh`. Its fixtures check opening and final distances, the effective
interior distance limit, all three cadential degree patterns, the natural-minor
penultimate exception, melodic-minor turning notes, minor-sixth recovery,
enharmonic extrema, repeated-note step counting, leading-tone doubling,
previous-unison overlap behavior, and the distinction between shared pitches
and shared extreme measures.

The profile-semantics, differential-audit, expert-analyzer, expert-search, and
minor-scale suites all passed using their individual `swipl -q -s ... -g
run_tests,halt -t 'halt(1)'` commands. The full suite was not rerun at this
checkpoint; the earlier late-resolution and full-suite-only fourth-species
failures remain recorded above. Milestones 0 and 1 now meet their stated
initial exit criteria for this documented profile and finite fixtures. This
does not make the analyzer a complete validator.

Next: continue the experiment with the minimal user workflow (milestone 4) or
with explicit search/contour provenance; keep those decisions distinct from
post-hoc score explanations. The later MusicXML import and opt-in scoped
exception milestone remains separate.


### Checkpoint: minimal first-species workspace

A local browser prototype is implemented in `expert/ui_server.py`,
`expert/ui_worker.pl`, and `expert/ui/`. Start it with
`python3 expert/ui_server.py` and open the printed loopback address. It
accepts note names, scale and position, analyzes a complete passage, generates
and ranks a bounded set of candidates, previews and applies a note replacement,
plays simple synthesized tones, and downloads a two-staff piano MusicXML
score. The display is a measure-by-measure pitch table; staff editing, MusicXML
import, exact search tracing, and MuseScore integration beyond export remain
outside this prototype. Partial analysis and the unscored extreme-measure
preference are identified in the interface. The browser receives structured
JSON from a fixed Prolog worker; it does not execute arbitrary Prolog input.

The end-to-end suite `python3 -m unittest discover -s tests -p
'test_expert_ui.py'` passed. It exercises HTTP requests, analysis, a note
replacement, bounded generation, MusicXML export for both voice positions,
input errors, and origin/host rejection. It is run separately rather than
being added to `test_all.sh`, because Python is optional for the core suites.
A headless Chrome check exercised generating and selecting four candidates,
previewing and applying/editing a proposal, and updating the incomplete
passage display. A separate browser check verified that playback started and
stopped, scheduling both voices at the expected C4 frequency; the synthesized
audio was not assessed by ear. MuseScore 4 converted a UI-exported example to
a one-page PDF in an offscreen command-line check. These are not claims of
full cross-browser, audio-quality, or notation-editing coverage.

Milestone 4's implementation tasks have a working first-species prototype.
User review remains necessary to decide whether the workflow is useful and
what should come next; in particular, the plan's broader imitation workflow
is not implemented because imitation was excluded from this experiment. The
previously documented full-suite failures remain outstanding; the full suite
was not rerun at this checkpoint. MusicXML import and user-approved scoped
exceptions remain a separate later milestone.

Additional checkpoint verification: the focused `expert_analyzer`,
`expert_search`, and `expert_profile_semantics` plunit suites also passed after
the UI changes. The workspace server was started on loopback port 8765 for
review; if it is no longer running in a later session, start it with the
command above. A running server is not assumed to persist across sessions.

### Checkpoint: recorded first-species search provenance

`expert_generate/2` now records per-candidate provenance at the point the
existing first-species search returns a result. For randomized contour trials,
the record contains the attempt number, chosen curve and target measure,
direction-first bias, drawn and realized opening distances, verification of
the target, the successful bounded trial stage (`zero_parallel_penalty` or
`target_only`), and the actual extreme-measure relation. For ordered fallback,
it records the selected opening stream and extreme-measure phase; a
per-candidate contour target is explicitly not recorded. The record does not
claim to include failed note choices or the complete search history. The
generator's ordinary public output remains unchanged when tracing is disabled.

`expert/explain.pl` renders this recorded information, and the local interface
displays it under “Recorded search” separately from rule findings and score
contributions. The UI hides that history for a proposed replacement, because
the modified passage was not returned by that search. The wrapper preserves
and restores tracing keys along with existing search and random state.
`tests/expert_provenance_tests.pl`, registered in `test_all.sh`, checks recorded
values against the actual candidate, a seeded candidate-set comparison with
ordinary generation, ordered-phase and end-to-end fallback provenance, and
tracing-disabled behavior. The expert-search tests also check restoration of
pre-existing trace state on success and an inference stop.

The provenance, expert-search, analyzer, profile-audit, minor-scale, and
triple-meter focused suites passed, as did the local HTTP/UI suite. A headless
Chrome check verified that a generated candidate displays recorded provenance
and that it is hidden for a note-replacement preview. A full-suite run during
this checkpoint again stopped on the previously documented late-resolution
failure in `tests/musicomp_tests.pl`; the focused suites were run separately.
The generator was changed only to add opt-in event recording and propagate the
ordered phase; finite seeded comparisons do not prove identical behavior for
all seeds or near inference/time limits.

Added milestone 6 for filling selected open note positions under constraints.
An initial REPL experiment confirmed that the existing first-species predicate
already supports a partially instantiated counterpoint list against a fixed
cantus, but this is not yet exposed as a bounded expert request or UI workflow.
Next: design and test that partial-score request, including fixed-note
preservation, shared variables, search limits, and honest failure status, before
adding lock/unlock controls. MusicXML import and exception handling remain the
separate milestone 5.

### Checkpoint: partial counterpoint requests

`expert_generate/2` in `expert/search.pl` accepts an optional `template` list
for a fixed cantus. Each slot is a complete note triple or a plain unbound
variable. Fixed triples must match the existing generator's canonical spelling
exactly; a repeated variable requires the same complete triple in each of its
positions. The wrapper copies the template for search, so request variables
remain unbound, and returns a ground summary of fixed measures and groups of
open measures. A request without a template keeps its existing unconstrained
behavior. Partly instantiated note triples and attributed variables are
explicitly rejected rather than silently discarding constraints.

Completions use the existing first-species hard rules, bounded randomized and
ordered search, preference ranking, and recorded provenance. Invalid template
syntax raises an error; a well-formed but musically conflicting template can
exhaust the existing generator, and time/inference stops remain distinct from
exhaustion. Exact spelling, fixed-cantus scope, guitar-transposition limits,
and the possibility that tight templates need larger budgets are documented
in `expert/README.md`. No rule exception is inferred or enabled.

`tests/expert_partial_score_tests.pl` is registered in `test_all.sh`. It covers
multiple independent holes, shared variables, fully fixed lines, invalid and
conflicting constraints, exact enharmonic spelling, above/below position,
melodic minor, reproducibility and ranking, partial results, time/inference
stops, caller-variable and state preservation, and unchanged unconstrained
requests. The partial-score, expert-search, provenance, analyzer, profile-audit,
profile-semantics, minor-scale, and existing HTTP/UI suites passed individually.
The UI was intentionally not changed; note locking there is deferred as the user
requested. Open cantus positions, partially specified triples, attributed
constraints, and optional range/contour restrictions remain future work.

The full suite was not rerun during this checkpoint. Its previously recorded
late-resolution failure remains outstanding. Next: investigate the outstanding
baseline failures or continue another explicitly selected project task; return
to UI locking when requested. Do not mark the entire partial-score milestone
complete while its open-cantus and UI items remain unfinished.

### Checkpoint: counterpoint note locking in the workspace

The passage table now has per-measure Keep note checkboxes and Keep all/Open all
controls. “Complete open notes” sends the current fixed cantus, locked written
counterpoint pitches, and independent open positions to the bounded expert
search. Selecting a completion preserves the lock choices; a fresh unconstrained
search resets them to Keep. An unapplied replacement preview disables completion.
The existing alternatives, analysis, ranking, provenance, and MusicXML export
work with a selected completion. Search exhaustion is distinguished from reaching
a time or inference limit. Locked spelling is exact and chromatic generator
pitches use canonical sharps.

The UI uses a ten-second/100-million-inference completion budget and supports up
to eight candidates. The HTTP-to-Prolog tests exercise preservation, independent
open positions, impossible constraints, and invalid masks. A headless Chrome
check exercised completion, selecting another candidate, preview disabling, and
resetting locks after unconstrained generation. Shared variables remain available
through the Prolog API; the UI does not expose them. Open cantus positions and
other partial-score extensions remain future work, so the broader milestone is
not complete. The full suite was not rerun for this UI checkpoint; previously
recorded baseline failures remain outstanding.

### Checkpoint: late-resolution test failure

The `late` fixture in `rhythmic_cantus_generates_held_and_late_resolutions`
requested A4–G4 over the cantus E4, followed by A4 over F4. The existing
generator found no complete line satisfying that fixture and all its rules.
In diagnostic searches, dropping any one of the suspension-resolution,
single-eighth-pair, or unique-extrema checks separately allowed a valid
timeline. This establishes a conflict with the complete fixture, not a reason
to relax any of those rules.

The test now uses A4–B4 over E4, followed by A4 over F4. It still exercises
an attacked dissonance on beat four, a stepwise eighth-note resolution, and
the full rhythmic timeline validation. The focused test and `./test_all.sh`
passed. The previously observed fourth-species failure did not recur in this
run; this single pass does not establish why it occurred previously.

### Checkpoint: open cantus positions

`expert_generate/2` accepts whole-note variables in `cantus`, including open
tonic and final positions. Fixed notes and shared variables, including variables
shared across both voices, are preserved. The bounded search completes a
cantus before invoking the existing first-species generator, deduplicates and
ranks complete pairs, and returns each completed cantus with its candidate.
Fixed-cantus request and result behavior remains unchanged. The browser has
separate keep/open controls for both voices, and selecting a completion updates
both voices for subsequent analysis, playback, and export.

Cantus pitches are tried in a deterministic order and can consume the budget
before other completions are reached. Generated notes use canonical spelling;
fixed cantus spellings are preserved. Cantus checks are the existing
first-species preconditions, not the full `isometric_phrase/3` rules. The UI
uses independent open positions; cross-voice shared variables are available
through the Prolog API. Search budget, coverage, and representation details
are documented in `expert/README.md`. Optional range, contour and meter
constraints remain future work; do not mark the broader milestone complete.

`./test_all.sh`, the focused partial-score suite, and the Python HTTP/UI suite
passed. A headless Chrome check opened a cantus note, completed the passage,
and verified that selection retained the open choice. This does not cover all
browsers or establish the musical quality of a generated cantus.

### Checkpoint: direct profile validation and initial score import

`expert_validate/5` directly checks a fully specified line against
`first_species_base/4` and the public generator's cross-voice extreme rule.
It reports sounding-pitch and exact generator-spelling results separately,
while retaining the partial analyzer's evidence and restoring caller search
state. The workspace displays this result for analysis and replacement
previews. It does not treat this implementation profile as a universal
counterpoint standard or claim that every rejected line has a diagnosis.

The workspace imports a documented, deliberately narrow first-species subset
of UTF-8 MusicXML and compressed `.mxl`: one part, voices 1 and 2, a whole
note per voice per 4/4 measure, and 3–32 measures. It records source part,
voice and measure labels, meter and key metadata, displays a source-measure
mapping and warns about information not preserved by export. It rejects ties,
transpositions, other rhythms, multiple parts, and unsupported notation;
the user chooses voice position and scale. It does not yet support general
MusicXML, persistent source round trips, exceptions, or scoped exception
generation. Do not mark milestone 5 complete. See `expert/README.md` for the
supported subset and limitations.

The profile-semantics tests cover valid, invalid, enharmonic, and isolated
search-state cases. The HTTP/UI suite exercises generated and independently
written XML, compressed MusicXML, both voice mappings, rejection of unsupported
features, and validation. A headless Chrome check imported and analyzed a
score and verified the displayed source measure mapping. `./test_all.sh`
and `python3 -m unittest discover -s tests -p 'test_expert_ui.py'` passed.

### Checkpoint: scoped voice-crossing exceptions

The user clarified that the previously implemented parallel-perfect exceptions
were a misunderstanding and must be removed. They have been replaced by
explicitly authorized, evidence-bound voice-crossing exceptions.
Parallel fifths, octaves and direct perfects remain prohibited.

An annotation records the crossing finding, its source passage, reason, and
any adjacent voice-overlap findings from that passage. A search must opt in;
the crossing must match its measure and exact pitches, and any adjacent overlap
is permitted only if all its recorded transition evidence matches. Other hard
rules and other overlap findings remain active. The original findings are
retained, and each candidate reports exceptions actually used. Records can be
saved and restored as JSON; older parallel-perfect records are rejected. The
exception search uses ordered enumeration under the existing budgets.

The focused exception tests cover crossings in both voice positions and at an
opening, opt-in, exact adjacent-overlap scope, restoration and tamper rejection,
and continued rejection of parallel fifths and octaves. `./test_all.sh` and
`python3 -m unittest discover -s tests -p 'test_expert_ui.py'` passed. A
headless browser check recorded and applied a crossing and displayed the
original crossing and overlap findings.

See `expert/README.md` for the supported scope. Broader MusicXML import,
additional exception types and more general scopes remain future work; do not
mark milestone 5 complete.

### Checkpoint: strong preference for voice independence

The user clarified that runs beyond three parallel thirds, sixths or tenths
should remain allowed but be strongly discouraged. The workspace default
parallel-imperfect penalty is now 10 per extra interval, versus a default
contrary-motion weight of 1; both remain adjustable and apply only to ranking
the bounded sample. The initial example now has no extended parallel-imperfect
run. A fixed candidate with a longer run can still be returned and is scored
with a penalty. Existing Prolog API callers continue to supply their own weights.

An experimental increase in the first-species zero-penalty trial budget was
reverted after a reproducibility test showed different results on repeated
requests with the same seed. The existing generator's bounded preference and
fallback were retained. Focused search, provenance and HTTP/UI tests verify
the retained soft rule and workspace defaults.

### Checkpoint: initial second-species expert workspace

Added `expert/second_species.pl` for the existing two-half-notes-against-one
engine. The partial, measure-aware explanation catalog covers weak-beat
passing dissonance, consecutive/downbeat approaches to perfect intervals,
and voice crossing. A separate profile check uses `second_species_base/4`
plus the public generator's cross-voice extreme check, distinguishing sounding
pitch from exact canonical spelling. It is not a general historical validator.

The bounded generator preserves caller search/random state and ranks its sample
using contrary motion between downbeats and the existing second-species
parallel-imperfect penalty. It reports time/inference/exhaustion separately;
unsupported first-species templates and exceptions are rejected rather than
ignored. Detailed search provenance is not recorded for this profile.

A separate page at `/second` provides analysis, generation, a measure table,
playback with two half notes per measure and a final whole note, and piano
MusicXML export. The first-species workspace remains available at `/`. The
second-species page does not yet provide locking, note replacement, score
import, or the first-species crossing-exception mechanism. Its initial
eight-measure passage is a generated example. See `expert/README.md`.

The full `./test_all.sh` suite and the Python HTTP/UI suite passed. Focused
second-species tests cover passing dissonance, downbeat perfects, crossing,
both voice positions, input errors, bounded stops and state restoration. A
headless browser check exercised the page, generation and playback scheduling;
MuseScore converted a lower-counterpoint MusicXML example to PDF. These checks
do not replace musical review or make the explanation catalog complete.

### Checkpoint: second-species playback audibility

The user reported that some notes or a voice seemed missing in the UI player.
An offline browser render of the default passage showed both voices and all
scheduled note fundamentals at their expected times; this does not establish
what was audible on the user's speakers. The original player used pure sine
waves. The second-species player now gives cantus and counterpoint distinct
harmonic-rich synthesized tones and separate volume controls, adjustable while
playing. The rhythm and pitches are unchanged. Offline rendering verified all
8 cantus and 15 counterpoint notes, audible harmonic energy, and the live
counterpoint volume control. A browser check verified the original half/whole
scheduling and stop behavior. The user should review the revised sound on their
own device; it is still synthesized rather than MuseScore's instrument sound.

### Checkpoint: second-species position selection

The user expected selecting above or below to produce a new counterpoint, not
just reorder the table. The second-species position selector now searches the
same cantus automatically. When a solution is returned, it selects and displays
the new line. If the search exhausts or stops without a result, it restores the
previous position and line and explains the outcome. Editing during a pending
request cancels the position change. A headless browser check covered successful
above generation and preservation of the previous line when none was found.

The initial eight-note C-major cantus has no upper second-species solution under
the current engine's rules, confirmed by exhaustive `second_species_base/4`
plus the public extreme check; selecting Above for that particular example
therefore reports no solution. The shorter cantus C4–D4–C4 has an upper
solution. No generation rules or the user's cantus are silently changed.

### Checkpoint: second-species cantus alternatives

The user requested independent actions for regenerating counterpoint against a
fixed cantus and generating cantus alternatives against fixed counterpoint.
The existing Generate button already ignored counterpoint text; the UI now says
so and explains that an unchanged seed can repeat a sample. A separate Find
cantus alternatives action keeps every counterpoint note, the cantus tonic,
length and position fixed. It excludes the original cantus, enumerates
candidate notes with second-species transition pruning, checks each result
against the complete existing generator profile and extreme-pitch rule, and
ranks the bounded sample. It uses a fixed enumeration order; the seed does not
randomize this search. The existing profile does not enforce all independent
cantus melody rules, so results require musical review. Exact counterpoint
spelling follows the existing generator.

The focused tests cover preserved counterpoint and tonic, distinct valid
alternatives, bounded stops and search-state restoration. An HTTP test and a
headless browser check exercised the new operation; the browser check also
confirmed that Generate accepts even invalid existing counterpoint text.

### Checkpoint: cantus melody observations and ranking

Second-species analysis now reports a separate partial cantus-melody assessment
based on selected existing isometric checks. Findings identify measures for
range, repeated highest pitches and notes, melodic sevenths, intervals beyond
an octave, tritones, sixths, leap recovery, broken triads, repeated patterns,
and leading-tone approach. Notated interval quality and the full isometric
profile remain unevaluated. These observations are preferences and do not
change the counterpoint generator's validity rules.

When finding cantus alternatives, each observation contributes a three-point
penalty to the existing preference score. The bounded ordered search samples up
to five times the requested number (maximum 40), then ranks and returns the
requested number. Its result reports both the number examined and pool limit.
The second-species page displays the individual observations and score
components. A browser check showed the leap-recovery finding on the generated
example and confirmed the counterpoint stayed fixed. In the default example,
all five sampled cantus alternatives have at least one melody observation;
these are still returned rather than treated as invalid. Further musical review
is needed; no claim of a complete cantus validator is made.

### Checkpoint: upper second-species search correction

The user observed that upper second-species solutions were unavailable. The
previous position-selection checkpoint's no-solution statement described the
then-current implementation; it is superseded. Investigation found that
`second_species_measures/9` applied the shared stricter `second_downbeat_rule/4`
to nonadjacent downbeats. This rejected similar downbeat motion into a perfect
interval even when the intervening half note creates a contrary actual barline
approach. The default cantus had no upper local solutions under that check.

Second species now uses `second_species_downbeat_rule/4`, which still rejects
the same perfect fifth or octave on consecutive downbeats. The existing
`species_transition/6` still rejects similar motion into a perfect interval
at the actual weak-to-strong barline. Third and later species retain their
previous stricter shared downbeat check. The distinction follows Open Music
Theory's second-species discussion, linked in the main README. The expert
analyzer and reverse cantus search use the corrected second-species check.

Focused tests cover a valid formerly rejected upper line, the actual contrary
barline approach, rejection of consecutive downbeat octaves and actual direct
perfect approaches, and upper generation for the default cantus. A headless
browser check selected Above for the existing eight-note cantus, generated two
alternatives and validated the selected line.
The full `./test_all.sh` suite and the Python HTTP/UI suite passed after this
correction. The upper default-cantus search remains bounded and may produce a
limit result for other requests; a limit is not proof of no solution.

### Checkpoint: third-species accented perfect intervals

The third-species generator previously rejected any similar motion from one
downbeat into a perfect interval, even when the actual beat-four-to-downbeat
approach was contrary. It now checks consecutive downbeats for repeated
perfect fifths or octaves without treating the nonadjacent motion as an actual
barline approach. The existing transition check continues to prohibit similar
motion into a perfect interval across the barline. A third-species-specific
accent check also prohibits repeating a perfect fifth or octave from beat 3 to
the next downbeat, following the third-species reference linked in README.md.
The fourth- and fifth-species rules are unchanged.

A complete upper third-species passage demonstrates a formerly rejected
similar-downbeat, contrary-barline approach; tests check that passage and reject
repeated downbeat fifths and octaves, repeated perfects from beat 3, and an
actual similar barline approach. The workspace completion API is checked with
the same formerly rejected passage.

### Checkpoint: third-species explanations and scoped crossings

The third-species workspace now analyzes selected, measure- and beat-aware
rules: crossing, interior unison, spacing, melodic intervals, leap recovery,
downbeat consonance, dissonance treatment, the third-beat accent, repeated
motifs and measure patterns, accented perfect intervals and actual barline
approaches. The catalog is partial and does not certify the whole profile.

A crossing can be recorded with its measure, beat, reason, exact notes and
adjacent overlap evidence. Records can be saved and restored; restoration and
search reconstruct and validate them against the source passage. An explicit
opt-in enables those exact crossings and transitions during ordered third-
species generation or locked-note completion. Other crossings and perfect-
interval or melodic restrictions remain in force, and an applied crossing
continues to appear as an analysis finding. A scoped result is not guaranteed
and a search budget stop is not proof that no result exists. Tests include a
valid actual crossed passage, refusal without opt-in, tampered evidence,
restrictions on direct perfect intervals, equivalence checks for an unscoped
engine and end-to-end completion; the browser check recorded and applied an
exception to the passage.

### Checkpoint: fourth-species after-beat perfects

The user's review of fourth-species example 01 identified the successive
weak-beat fifths C4–G4, E4–B4 and D4–A4. The existing fourth-species check
for a dissonant suspension between perfect intervals did not catch these
because the intervening downbeat is consonant. Fourth species now prohibits
repeating a perfect fifth or octave between consecutive weak beats, including
the first preparation and a broken penultimate measure. Existing other voice
leading, suspension and cadence checks remain in force. This is a hard rule,
not an exception or preference. Fifth species was not changed.

The first upper review score contains the weak-beat fifths above, and the
third has weak-beat octaves in measures 1–2; both are retained as historical
review material and no longer meet the revised profile. The two original lower
examples still pass. New 05/06 upper and lower MusicXML scores were generated
for C4 D4 F4 E4 D4 C4; tie and weak-beat interval checks passed. The existing
seven-measure cantus had no upper solution under the revised profile in an
ordered search, so the new pair uses a different cantus.

### Checkpoint: fourth-species interior-unison preference

The user identified the held F4 in measure 3 of fourth-species review example
05, where the cantus also sounds F4. It is a consonant tie and a true interior
unison, not a dissonant suspension. The original generator allows this, and
some fourth-species traditions permit interior unisons, so fourth-species
randomized contour trials now first make a bounded attempt to avoid them.
Tied notes count as sounding; opening and final unisons do not count. If the
preferred trial fails, the existing trial and complete ordered fallback remain
available; no general hard rule was added. Repeated weak-beat fifths and
unisons/octaves remain hard restrictions.

The example 05 cantus has no upper no-interior-unison solution under the
current fourth-species profile in an ordered search. New example 07 uses the
cantus C4 B3 C4 D4 E4 D4 C4 and has no interior unison or successive weak-beat
perfects. Tests cover detection of the tied unison, preferred sampling and
fallback, and verify the original passage remains valid under this preference.

During regression, the initial preference trial changed the random stream on
failure and made an existing sampling issue more frequent. The failed trial now
restores the random stream before the ordinary search, with a regression test.
A pre-existing issue remains: with the original implementation and seed 14,
`findall/3` over `fourth_species/4` can collect no results for the original
eight-note cantus, even though `once/1` and the ordered search find a line.
The new preference restores that same baseline behavior; the seed-dependent sampler issue still needs an
independent investigation and should not be mistaken for proof of no solution.
This investigation is recorded in the later fourth-species collection checkpoint.
The existing delayed-parallels regression now uses a fixed seed to avoid
conflating its rule check with that separately documented sampler issue. An
unrelated second-species minor-cadence test was corrected to search for the
specific octave cadence it tests instead of assuming the first random solution
uses it; its previous first solution can legitimately end in unison.

### Checkpoint: initial fourth-species workspace

The new `/fourth` page generates distinct bounded fourth-species alternatives
above or below a fixed cantus, plays both voices with independent volume and
measure highlighting, and exports MusicXML. The initial C D C F E D C cantus
has generated lines in both positions without interior unisons. The page shows
interior-unison counts as observations, not hard failures or global rankings.

The editable counterpoint uses bar separators, `rest`, and `~` for a tied
continuation. The client verifies tie continuity, schedules one sustained
attack across each tie, and supports an untied penultimate measure. The worker
validates the JSON event representation and tie structure before export;
manual pitch edits are not analyzed for complete rule validity. Searches use
bounded sampling with a separate duplicate pool and an ordered fallback,
without wrapping the search in `findall/3`; the seed-14 case previously known
to yield an empty collection is covered by an HTTP test. Note locking, cantus
alternatives, analysis, score import and crossing exceptions are future work.

### Checkpoint: fourth-species result collection

The seed-14 failure was reproduced in direct `findall/3` calls, even though
the generator produced a line before backtracking. Fourth-species checks now
build their small intermediate lists directly during bounded sampling, avoiding
the nested collections associated with the failure. A regression compares
solutions and random state with an independent collector for several seeds,
including seed 14, and checks the resulting lines and preference scores. The UI
continues to collect its limited pool incrementally.

### Checkpoint: fourth-species completion, analysis and import

The fourth-species workspace now supports independent cantus locks and
counterpoint-attack locks. A tied continuation shares its preparation's lock
and a single search variable; completion preserves the original tie pattern,
including an explicitly untied penultimate bar. The base generator unifies its
measure template before searching so locked pitches prune the search. A delayed
list constraint keeps an open untied attack from becoming a tie. Completion
is ordered and bounded, and keeps exact written spelling for locked pitches.

The workspace can search for cantus alternatives against a fixed counterpoint,
using an ordered bounded sample and ranking selected cantus-melody findings and
interior unisons as soft penalties. A partial location-aware analyzer reports
crossing, unisons, suspensions, perfect-motion issues, and melodic concerns;
it does not certify the complete profile.

Fourth-species crossing records identify one measure and sounding beat, exact
pitches, reason and adjacent overlaps. Explicit opt-in is required for use in
generation, completion, or cantus search. A tied crossing can require records
for both affected beats. Tied barline overlaps are checked against the exact
recorded transitions even though they involve no new attack; all other musical
restrictions, including parallel fifths and octaves, remain in force. Records
can be saved and restored with validation. The crossing fixture is a technical
example, not an endorsement of its cantus melody.

MusicXML/MXL import accepts a strict 3–32-measure, two-voice, one-part 4/4
subset with whole-note cantus and the supported fourth-species rhythm. It
checks tie continuity and matching written pitches, rejects unsupported or
transposing notation, and does not claim to validate musical rules. The user
chooses the counterpoint position separately for import and checks the scale.
The imported score does not silently enable saved crossing records.
