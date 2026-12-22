# Species counterpoint expert tools (experimental)

## Initial fifth-species workspace

Start `python3 expert/ui_server.py` and open the fifth-species link. The page
generates distinct counterpoint alternatives above or below a fixed cantus,
plays and highlights each measure with separate voice volumes, and exports
piano MusicXML. Changing position searches for a new line; an unsuccessful
search leaves the previous position and line in place. Generate alternatives
ignores the counterpoint text. The search uses a budget of ten seconds and
100 million inferences. It lists the lines it finds with fewer interior
unison measures first. Tied notes count while they sound, and opening and
closing unisons are exempt. Among lines with the same unison count, it favors
those that reuse more rhythmic figures from the first half of the phrase.
An exact match uses the same durations, rests, and ties in a measure of at
least three events. Among lines with equal rhythmic reuse, exact melodic
transpositions break ties. They keep each interval's size and direction at
a different starting pitch. The results mark where each kind of return
occurs. The search ranks up to 12 lines or four times the requested number
of alternatives, whichever is greater.

Separate measures with `|` and add `:w`, `:h`, `:q`, or `:e` to each pitch
for whole, half, quarter, or eighth notes. Use `rest:h` for a half rest; put
`~` after a note to start a tie and before the next note to continue it, as in
`C5:h~ | ~C5:h`. Playback checks bar durations and ties and sustains tied
fragments as a single attack. Export checks the supported fifth-species rhythm
and tie structure, but does not validate edited pitches against every musical
rule. The generator uses the limited florid profile in the main README.

**Complete open notes** changes pitches at unchecked notes in either voice.
Each tie shares one checkbox at its attack. Completion keeps every duration,
rest, and tie marker, along with the exact spelling of locked pitches.
It searches in a fixed order and uses the same budget and preference against
interior unisons as counterpoint generation. Every completion has the same
rhythmic reuse because the rhythm is fixed. Completions can earn a higher
rank through exact melodic transpositions.

## Fourth-species workspace

Start `python3 expert/ui_server.py` and open the fourth-species link. The page
generates counterpoint above or below a fixed cantus, plays and highlights the
passage, and exports piano MusicXML. Changing position searches for a new line;
if the search does not find one, the previous position and line are retained.
Generate alternatives ignores the counterpoint text. Search uses a ten-second,
100-million-inference budget and returns distinct lines in search order, not a
global ranking. A budget stop is not proof that no solution exists. Each
result displays its count of interior unisons, which are a preference rather
than a ban. The initial cantus has solutions in both positions.

Use `|` to separate bars, `rest` for the opening half rest, and `~C4` to
continue a C4 tied from the preceding bar. For example, `rest C4 | ~C4 B3 |
C5` is a three-bar passage. The penultimate bar may start with a newly attacked
note instead of a tie; the final bar contains one whole note. Playback merges
tied continuations into a single sustained sound and gives the voices separate
volume controls. Export checks the note and tie structure, not the musical
validity of manually edited pitches.

**Complete open notes** can open individual cantus pitches and counterpoint
attacks. A tied continuation shares the checkbox and pitch of its preceding
attack; it is not an independent note. Completion preserves the tie pattern,
including whether the penultimate bar is tied. Kept notes retain exact written
spelling. The search is ordered and bounded; changing the seed does not alter
its order, and a limit is not proof that no completion exists.

**Find cantus alternatives** keeps the counterpoint pitches and tie rhythm,
the cantus tonic and measure count. It examines an ordered sample of up to
five times the requested number of candidates (maximum 40) and ranks that
sample: each partial cantus-melody observation and each interior-unison
measure subtracts three points. These are preferences, not validity rules.
The cantus melody assessment is partial, and the counterpoint's fixed pitches
must have the canonical spellings used by the generator. The seed does not
randomize this ordered search.

The partial explanation catalog reports crossings, interior unisons as a
preference, spacing, suspension and cadential resolution, weak-beat and
delayed perfect intervals, barline approaches, and melodic interval and leap
recovery observations. It also displays the selected cantus-melody checks. A
clear report is not a complete profile validation.

Crossings can be documented at a particular measure and sounding beat (1 or
3). Each record retains the exact crossed notes and adjacent overlap
transitions; source data and records can be saved and restored as JSON.
Restoration and each search validate records against their source. An explicit
opt-in allows only those exact crossings and adjacent overlaps in generation,
completion, and cantus alternatives. A crossing still appears as a finding;
the selected result identifies applied records. No parallel fifths, octaves,
or forbidden direct approaches are waived. A tied crossing may require
separate records for each sounding beat. Records do not generalize to
enharmonic respellings; generated pitches use canonical sharps, so a flat
spelling may prevent a matching completion. With exceptions enabled, generation
uses a bounded ordered search; the seed does not randomize it, and the record
does not guarantee a matching completion.

MusicXML/MXL import supports a strict subset: a single part, voices 1 and 2,
4/4 meter, one whole-note cantus per bar, an opening half rest, tied half-note
counterpoint, an optional untied penultimate bar, and a final whole note.
Scores must contain 3–32 measures and be at most 1 MB; transposing instruments,
repeats, and unsupported notation are rejected. The import-position selector
identifies which voice is the counterpoint. Check the scale after import;
formatting and original score metadata are not retained on export. Import
validates ties and rhythm, not the full contrapuntal profile.

## Initial third-species workspace

Start `python3 expert/ui_server.py` and open the third-species link. The page
generates counterpoint above or below a fixed cantus, plays four quarter notes
per cantus measure with a sustained final note, and exports piano MusicXML.
Changing position searches for a new line; if none is found within the budget,
the previous position and line are retained. Generate alternatives ignores the
counterpoint text. Playback has independent voice volumes and highlights the
current measure. The search is bounded to ten seconds and 100 million
inferences; a budget stop does not mean no solution exists. Results are in
generator order, without a separate preference ranking.

The workspace uses the existing conservative third-species profile described
in the main README. Its partial explanation catalog covers crossings, interior
unisons, spacing, melodic intervals and leap recovery, downbeat consonance,
passing and neighboring dissonances, third-beat accents, repeated motifs and
measure patterns, accented perfects, and actual approaches to barline perfects.
It does not assess every rule or establish complete validity. Finding cantus
alternatives and importing scores are not yet supported. Export checks note
format and lengths, not whether an edited passage satisfies the profile.

To document a crossing, enter its measure, beat, and reason and record it from
the current passage. The record includes the exact crossing and any adjacent
overlap transitions, with their pitches; each can be saved and restored as
JSON. Restored records are validated against their source passage. Generation
and completion use these records only when explicitly enabled. They authorize
only their exact recorded crossing and adjacent overlap transitions; other
crossings, parallel perfect intervals, and similar barline approaches to a
perfect remain prohibited. An allowed crossing remains visible as a finding,
and selected results identify which records were used. When crossings are
enabled, generation uses an ordered bounded search, so the seed does not
randomize it and an allowed crossing is not guaranteed to appear.

## Initial second-species workspace

Start the local server with `python3 expert/ui_server.py`, then follow the
second-species link on the first-species page. The separate workspace accepts
one cantus note per measure and two counterpoint notes per measure, ending
with one counterpoint whole note. It can analyze a supplied passage, generate
and rank a bounded sample, play the half-note rhythm, and export MusicXML.
Playback uses distinct synthesized tones for the two voices, with separate
cantus and counterpoint volume controls that can be adjusted while playing.
Changing the counterpoint position searches for a new line against the same
cantus. If the search finds none, the workspace retains the previous position
and line and reports whether the search exhausted or reached its budget.
**Generate alternatives** keeps the cantus and ignores the current
counterpoint text; change the seed to try a different sample. **Find cantus
alternatives** instead keeps the counterpoint, tonic and measure count and
searches for a different cantus. This latter search is ordered and is not
randomized by the seed. It checks the existing second-species profile, whose
cantus preconditions do not enforce every independent cantus-melody rule.
The workspace reports selected melody observations using existing isometric
checks: range, a repeated highest pitch, repeats, melodic sevenths, large
intervals, tritones, sixths, leap recovery, broken triads, repeated two-note
patterns and leading-tone approach. Observations include measure locations.
For leap recovery, a movement of at least five semitones (a fourth or more)
is expected to be followed by a step in the opposite direction.
Notated interval quality and the complete isometric profile are not checked;
the resulting melodies need musical review.

For cantus alternatives, each melody observation subtracts 3 points from the
existing counterpoint preference score. This is a soft preference, not a
validity condition. The search samples up to five times the requested number
of candidates (at most 40) within the same time and inference limits, ranks
that sample, and displays the requested number. `candidates_examined` is the
number sampled and `candidate_pool_limit` is its bound. A sampled melody with
concerns can still be returned. Fixed counterpoint pitches must use the
generator's canonical spelling, including sharps for chromatic notes.

The initial explanation catalog reports weak-beat dissonances that are not
stepwise passing tones, violations of the downbeat perfect-interval rule,
and voice crossing. Its coverage is explicitly partial. A separate profile
check evaluates the supplied passage against `second_species_base/4` and the
generator's cross-voice extreme condition; sounding pitch and exact generator
spelling are reported separately. Neither is a claim about all historical
schools. The generator uses the documented hard rules and does not yet apply
the first-species voice-crossing exception mechanism to second species.

For second species, consecutive downbeats cannot repeat a perfect fifth or
octave. A similar-motion comparison between nonadjacent downbeats is not by
itself prohibited: the intervening half note determines the actual approach.
Similar motion into a perfect interval across the barline remains prohibited.

Rankings use the requested contrary-motion weight for contrary motion between
successive downbeats and the requested parallel-imperfect penalty for the
existing second-species sounding-note preference. Search order and bounded
sampling affect which lines are ranked; a budget stop is not proof that no
solution exists. The generator's preference for different extreme measures
is not part of the numeric score and is identified in `unscored_preferences`.
The workspace currently uses ten seconds and 100 million
inferences, and may return fewer candidates than requested. Detailed search
provenance, note replacement, score import, and
exceptions remain future second-species work. The built-in eight-measure
passage uses counterpoint below the cantus and is a generated example for review.

Both second- and third-species pages provide **Complete open notes**. The
checkboxes under each measure independently keep or open each cantus note and
each counterpoint beat; keep/open all buttons set both voices at once. The
completion search retains exact written spellings for kept notes. It uses an
ordered search with a ten-second, 100-million-inference budget; changing the
seed does not randomize this search. A limit is not proof that no completion
exists. Results satisfy the existing species profile and cross-voice extreme
condition. Second species does not support crossing exceptions; third-species
completion can use explicitly enabled records as described above. Second-species completions
with an open cantus also include the partial cantus-melody preference penalty.
Ordinary **Generate alternatives** still ignores the counterpoint text and
keeps the cantus fixed.

For Prolog, load `expert/second_species.pl` and use
`expert_second_analyze/5`, `expert_second_validate/6`, or
`expert_second_generate/2`. `expert_second_generate_cantus/2` accepts an
additional fixed `counterpoint` field and uses the supplied `cantus` to define
tonic, measure count and the original line to omit. Both generation calls use
the same scale, position, cantus, seed, candidate and search limits, and two
ranking weights as the first-species request, but neither accepts templates or
exceptions.

## First-species expert analyzer

The current first-species generator profile and its exact documented
boundaries are recorded in [FIRST_SPECIES_PROFILE.md](FIRST_SPECIES_PROFILE.md).

This initial layer catalogs twenty-two rule categories and reports findings for
fully specified, equal-length first-species pitch lists. It uses the existing
Musicomp note representation and sounding-pitch comparisons. It does not
change the generator or decide whether a passage satisfies all first-species
rules. Findings use one-based measure numbers.

From the repository root:

```prolog
?- ensure_loaded('expert/analyze.pl').
?- C = [[c,0,4],[d,0,4],[c,0,4]],
   P = [[g,0,4],[a,0,4],[g,0,4]],
   expert_analyze(C, P, above, Report).
```

`Report` is a dict with `profile`, `coverage:partial`, and `findings`. Each
finding identifies its rule, severity, status, affected measures, and
rule-specific evidence. The catalog is available via `expert_rule/4`; the
scale-aware form evaluates all catalog entries, while the scale-free form
omits the two scale-dependent checks.
`contrary_motion`, `parallel_imperfect_run`, and `shared_extreme_measure`
are informational preferences in the analyzer. `shared_extreme_measure` reports
when both voices reach their high or low points in the same measure, after
their high and low sounding pitches have been established as different. The
existing generator prefers separate measures but allows shared measures. The
separate generation wrapper below applies configurable weights when ranking a sample; no probabilistic candidate selection is
implemented. The wrapper records limited per-candidate search provenance, as
described below. No finding means only that the
evaluated checks did not report an issue.

Vertical consonance, opening/final interval allowances, the cantus's return
to its starting sounding pitch and final step, and the existing contrary-step
cadential patterns are reported separately. The upper final fifth permitted
by the engine is distinguished from the lower position. These checks compare
sounding semitones; they do not independently evaluate scale membership or
all other cadence constraints. Multiple findings can describe different
aspects of the same note or ending.

For the counterpoint melody, `melodic_interval` checks the exact intervals
allowed by `species_transition/6`, including its upward-only minor sixth;
`leap_recovery` checks that a leap larger than a major third is followed by an
opposite step; and `mostly_stepwise` checks `mostly_steps/1`'s strict-majority
threshold. The existing step count includes repeated pitches as zero-semitone
intervals, although the separate melodic-interval rule rejects those repeats.
Findings include the relevant measures, notes and semitone movements. These
checks reproduce the existing profile; they do not exhaust all melodic rules.

The analyzer also checks the existing major-tenth voice spacing and
counterpoint range limits, the counterpoint's repeated extremes, shared highest
or lowest sounding pitches between the voices, and doubling a cantus note one
semitone below the tonic. The high/low check allows a counterpoint extreme at
both endpoints if it occurs nowhere else, matching `unique_extremes/1`.

`expert_analyze/4` has no scale argument, so its report marks scale membership
and direction as not evaluated. To include those checks, pass the scale first:

```prolog
?- expert_analyze(melodic_minor, C, P, above, Report).
```

The five-argument form accepts `major`, `minor`, `harmonic_minor`, and
`melodic_minor`. It uses the first cantus note as tonic and checks both voices
against `species_scale_note/4`, including its natural-minor penultimate
raised-seventh exception. It applies the existing direction-of-approach rule
to both lines. Reports identify their scale and which rules were evaluated.
Generated candidate reports receive the requested scale automatically.

Both forms reject malformed notes, unequal or too-short lines, and invalid
positions with Prolog errors. Coverage remains partial; in particular, the
contour/search preferences are not evaluated here. A report is not a complete validity
judgment. Use the existing generator when a complete existing-profile
first-species solution is required.

For a fully specified passage, `expert_validate/5` performs a separate direct
check against `first_species_base/4` and the public generator's cross-voice
extreme-pitch condition:

```prolog
?- ensure_loaded('expert/validate.pl').
?- expert_validate(major, C, P, above, Validation).
```

`sounding_pitch_result` is `accepted` or `rejected` after canonicalizing the
counterpoint's enharmonic spelling. `exact_generator_result` also requires
the counterpoint's original triples to match the generator's canonical
spelling. The validation contains the existing partial analysis for
location-aware explanations; it does not guarantee that every reason for a
rejection has a finding. This checks the documented existing profile, not all
first-species traditions or the separate isometric cantus-melody rules, and it
does not say what a bounded search has actually found. The workspace shows the
result for analysis and replacement previews.

Run the focused tests with:

```sh
swipl -q -s tests/expert_analyzer_tests.pl -g run_tests,halt -t 'halt(1)'
```

## Evaluating a proposed note

Load the explanation layer to analyze a substitution in the full passage:

```prolog
?- ensure_loaded('expert/explain.pl').
?- C = [[c,0,4],[d,0,4],[c,0,4]],
   P = [[g,0,4],[f,0,4],[g,0,4]],
   expert_evaluate_replacement(C, P, above, 2, [a,0,4], Evaluation).
```

Use `expert_evaluate_replacement(Scale, C, P, Position, Measure, Note, Result)`
to include scale membership and direction in both reports. The six-argument
form shown above leaves them unevaluated.

The result contains the original and revised counterpoint, before-and-after
reports, and explanations for findings in the revised passage. This example
reports parallel fifths at both transitions touching measure 2. Findings and
explanations are derived from the full revised passage, so a substitution can
also affect a longer parallel run. No generator is invoked; the explanation
describes the analyzer's evaluation, not a search decision.

## Importing a first-species score

The local workspace can import UTF-8 `.musicxml` or `.xml`, or a compressed
`.mxl` with one declared root score. This initial subset accepts a partwise
score with exactly one part, voices `1` and `2`, 3–32 measures of 4/4, and
one untied whole pitched note in each voice per measure. Notes may have a
single sharp or flat and must fit the piano range. Voice 1 is treated as the
upper line and voice 2 as the lower line; choose the counterpoint position
before importing. Select the scale explicitly after import: key signatures
do not determine whether a minor line is natural, harmonic, or melodic.

The import result records the filename, part ID, original measure labels,
voice mapping, meter, and key-signature data. Workspace measure numbers map
to the original labels until the passage is edited or replaced. The original
file is not modified. Export writes a new score; layout, key signature, meter
metadata, original labels, and other source metadata are not round-tripped,
and the interface displays that limitation. It reports rejected structures
instead of silently treating them as analyzed: multiple parts, ties, rests,
rhythmic subdivisions, transposing instruments or octave-transposing clefs,
repeats, and other unsupported notation cannot currently be imported. This is
not yet a general MusicXML importer or an exception-annotation workflow.

Reports identify the catalog rules evaluated and give examples of checks not
yet evaluated. That list is illustrative rather than exhaustive. There is no
complete-validity result; passing these checks does not establish that a
passage is valid. The current `parallel_perfect` check detects like perfect
intervals in similar motion. The separate `direct_perfect` finding covers
other similar-motion approaches to a perfect interval, and `voice_overlap`
mirrors the existing transition predicate. To avoid duplicate findings, the
direct-perfect category excludes approaches already reported as parallels.
The existing transition predicate treats the previous voices as at-or-above
when their pitches are equal, even for a counterpoint requested below; the
analyzer mirrors this behavior and records `previous_side` in its evidence.

For an individual finding, `expert_explain_finding(Finding, Text)` renders its
recorded evidence. The imperfect-run check matches the existing preference's
handling of repeated identical sounding pairs: they do not break or extend a
run. Its finding records the last four distinct pairs when a penalty is
incurred, so the listed measures may be nonconsecutive.

## Bounded generation and ranking

`expert_generate/2` in `expert/search.pl` wraps the existing first-species
generator and returns a ranked, distinct sample. From the repository root:

```prolog
?- ensure_loaded('expert/search.pl').
?- C = [[c,0,4],[b,0,3],[c,0,4],[d,0,4],
        [c,0,4],[e,0,4],[d,0,4],[c,0,4]],
   Request = request{
       profile:existing_first_species, scale:major, position:above,
       cantus:C, seed:42, candidate_limit:3,
       inference_limit:10000000, time_limit_seconds:5,
       weights:weights{contrary_motion:1,parallel_imperfect_run:2}},
   expert_generate(Request, Result).
```

The profile preserves the existing generator's constraints, including its
extreme-pitch rules. The request validates the cantus preconditions used by
that generator: a supported scale and position, at least three valid notes,
matching sounding tonic endpoints, scale membership with its cadence
exception, the scale-direction rule, and a step into the final. A cantus that
fails these checks raises an error. Passing them does not guarantee that a
counterpoint exists.

Every returned candidate contains its counterpoint, the partial analysis, a
score, and two component contributions. Higher scores rank first:

```text
score = contrary_motion_weight * number_of_contrary_transitions
      - parallel_imperfect_run_weight * number_of_run_penalties
```

Weights must be finite and nonnegative; zero disables that contribution.
Equal scores retain the order in which distinct solutions were found. This is
deterministic ranking of a bounded sample, not weighted sampling, a global
ranking, or a probability of musical correctness. An explanation of a score is
not an explanation of why the search proposed a candidate.

`candidates_examined` counts distinct complete generator solutions collected
for ranking, not partial notes or branches considered inside the generator.
`stop` is `candidate_limit`, `inference_limit`, `time_limit`, or `exhausted`.
The last means this generator's search completed; a budget stop is not proof
that no solution exists. Partial results are retained when a budget stops the
search. The result records the seed and budgets. The seed makes the search
reproducible when it reaches the same non-time-based stopping condition;
wall-clock timeouts can produce different-sized samples on different runs.
The wrapper restores the caller's random state and its known first-species
search context on success, budget stops, and exceptions.

Run the focused search tests with:

```sh
swipl -q -s tests/expert_search_tests.pl -g run_tests,halt -t 'halt(1)'
```

The existing generator's own search order and preferences, including its
extreme-measure preference, still influence which candidates enter the sample.
`shared_extreme_measure` findings are informational and are not included in the
numeric ranking; `unscored_preferences` in the result makes this explicit. The weights above rerank those candidates;
they do not retroactively change the generator's traversal or turn its
preferences into hard rules. To export the ranked solutions with the existing
writer after the preceding query:

```prolog
?- findall(P, (member(Candidate, Result.candidates),
               P = Candidate.counterpoint), Solutions),
   write_solutions_musicxml(C, first, above, Solutions,
                            'ranked_first_species.xml', piano).
```

The writer requires a nonempty solution list and overwrites the destination.


## Differential profile audit

`tests/expert_profile_audit_tests.pl` compares the analyzer's reported hard
violations against `first_species_base/4` plus the existing cross-voice
extreme-pitch check. It exhaustively considers selected three-note inputs and
checks generated eight-note passages with individual counterpoint and cantus
notes replaced, in all four supported scales and both positions. It also
compares the shared-extreme-measure preference with
`counterpoint_extreme_relation/4`. The comparison uses canonical note
spellings, because the generator constructs canonical counterpoint notes;
the analyzer also accepts enharmonic spellings and compares sounding pitch.
This is a finite differential audit, not a proof of complete coverage.

```sh
swipl -q -s tests/expert_profile_audit_tests.pl -g run_tests,halt -t 'halt(1)'
```

## Completing a partial score

`expert_generate/2` also accepts an optional `template` field: a list with
one item per cantus measure. An item is either a fully specified note triple
or an unbound Prolog variable representing an entire note. For example:

```prolog
?- ensure_loaded('expert/search.pl').
?- Cantus = [[c,0,4],[b,0,3],[c,0,4],[d,0,4],
             [c,0,4],[e,0,4],[d,0,4],[c,0,4]],
   Template = [[c,0,4],[d,0,4],_,_,_,[g,0,4],[b,0,4],[c,0,5]],
   Request = request{profile:existing_first_species, scale:major,
                     position:above, cantus:Cantus, template:Template,
                     seed:42, candidate_limit:3, inference_limit:10000000,
                     time_limit_seconds:5,
                     weights:weights{contrary_motion:1,parallel_imperfect_run:2}},
   expert_generate(Request, Result).
```

Here measures 3–5 are open and all other counterpoint notes stay fixed.
Reusing the same variable in two positions requires
those generated note triples to be identical; separate `_` occurrences are
independent. The wrapper copies the template before search and does not bind
variables in the request. Results include a ground `template` summary listing
fixed notes and the measure numbers belonging to each open-variable group.
The other fields, search budgets, ranking, and provenance work as for an
unconstrained request. A request without `template` remains unconstrained.

The template matches the generator's **exact canonical note triples**, not
only sounding pitch. For example, a fixed E-flat is not silently rewritten to
D-sharp. If the existing generator emits the equivalent pitch under its other
spelling, that fixed spelling may leave the search with no result. Reused
variables also enforce equality of the full triple. Template pitches use the
engine's internal representation; the search does not perform guitar
transposition or check guitar fingering or range. A separate guitar MusicXML
writer interprets those pitches as written an octave above their sound. The
current interface accepts whole-note variables only: a partly instantiated note triple and an
attributed variable (such as one carrying `dif/2`) are rejected. Build a new
template to open a position; Prolog cannot unbind a value already assigned.

Malformed templates raise an error. A well-formed template with conflicting
musical constraints may return no candidates: `exhausted` means the existing
profile's search completed, while a time or inference limit does not establish
that no completion exists. Tightly constrained requests may require larger
budgets because the existing randomized search and ordered fallback are still
used. No rule is relaxed or exception inferred from a template. In the browser,
use the keep checkboxes to hold selected notes in either voice, open the others,
and choose “Complete open notes.” Each open position
is independent. Shared variables remain available through the Prolog API.

The `cantus` list can also contain whole-note variables. For example, replace
the fourth cantus note above with `_` to allow that note to change, with or
without counterpoint holes. A variable may appear in multiple positions or in
both the cantus and `template`; those positions then receive the same complete
note triple. Caller variables are never bound. Partly specified triples and
attributed variables are rejected. Fixed cantus spelling is preserved; open
notes use canonical natural/sharp spelling in the piano range A0–C8. If the
first or final cantus note is open, it is filled as well; their sounding
pitches must match. When both are open, the tonic itself is searched.

Each result for an open cantus includes `candidate.cantus` as well as
`candidate.counterpoint`, and the result includes a `cantus_template` summary.
Distinctness is by the complete pair. The summary lists shared groups within
each voice; a variable shared across voices is enforced even though the two
summaries do not indicate the cross-voice link. Existing fully fixed cantus
requests retain their original result shape.

The search enumerates cantus pitches, then uses the existing first-species
generator and its cantus preconditions, including scale, endpoints, cadence
and melodic-minor direction. It does **not** apply all the separate
`isometric_phrase/3` melody-generation rules to a completed cantus. Open
cantus search is ordered (interior pitches nearer the tonic are tried first),
and may spend much of its budget on early cantus possibilities. Scores rank
only the pairs found; a time or inference stop does not prove no other pair
exists. The seed controls the existing counterpoint search; it does not
randomize cantus enumeration. In the browser, both voices now have keep/open
checkboxes, with independent open positions. Selecting an alternative replaces
both voices; playback and MusicXML export use the selected pair.

Run the focused tests with:

```sh
swipl -q -s tests/expert_partial_score_tests.pl -g run_tests,halt -t 'halt(1)'
```

## Documenting a voice crossing

The workspace can record an existing `voice_crossing` finding as a
deliberate exception. Enter its measure and a musical reason, then choose
**Record exception**. The original crossing finding remains visible. A record
includes the complete source passage, profile, scale, position, exact notes at
the crossing, reason, and any source-file metadata available in the workspace.
Source metadata is supplied by the caller; it is not proof of authorship.
Records can be saved and restored as Musicomp JSON; they include the source
pitches and reason. Earlier parallel-perfect exception records are rejected.

Recording alone does not change generation. To authorize records for a search,
explicitly select **Allow documented voice-crossing exceptions**. The crossing
must match the recorded measure, written pitches, profile, scale and position.
Crossing a voice can also cause a voice-overlap finding on either adjacent
transition. The record includes any such findings from the original passage;
those overlaps are allowed only when their measure and all four transition
notes exactly match the recorded evidence. Other overlap findings remain
prohibited. The interface shows the recorded adjacent overlaps; the original
crossing and overlap findings remain visible in generated results.

These permissions do not generalize to transpositions, enharmonic respellings,
other crossings, or other rules. Parallel fifths, parallel octaves and direct
perfect intervals remain prohibited. Restored records are checked against their
original passage and opt-in is reset. The ordinary profile validator remains
strict and will report the crossing as a violation.

For example, the following technical fixture documents one crossing; it is not
a judgment that the accompanying cantus melody is stylistically desirable:

```prolog
?- ensure_loaded('expert/search.pl').
?- C = [[c,0,4],[b,0,3],[c,0,4],[a,0,4],
        [c,0,4],[e,0,4],[d,0,4],[c,0,4]],
   P = [[c,0,4],[d,0,4],[e,0,4],[f,0,4],
        [e,0,4],[g,0,4],[b,0,4],[c,0,5]],
   expert_annotate_crossing(major, above, C, P, 4,
                            "Intentional voice crossing", Exception),
   Request = request{profile:existing_first_species, scale:major,
       position:above, cantus:C, template:P, seed:42, candidate_limit:2,
       inference_limit:10000000, time_limit_seconds:5,
       weights:weights{contrary_motion:1,parallel_imperfect_run:2},
       exceptions:[Exception], allow_exceptions:true},
   expert_generate(Request, Result),
   member(Candidate, Result.candidates),
   maplist(writeln, Candidate.counterpoint).
```

`expert_annotate_crossing/8` additionally accepts a caller-supplied origin
dict before the result. Supplying exception records without explicit
`allow_exceptions:true` is an error. The exception-enabled search uses a
separate ordered generator and a final analyzer check, under the same budgets.
Its order differs from the ordinary randomized search and the seed does not
randomize its enumeration. The recorded scope does not guarantee that a
completion exists or that the budget will find one. Other rules cannot be waived through this interface.

## Recorded search provenance

`expert_generate/2` records limited provenance when each first-species
candidate is returned, separately from its post-hoc analysis and its numeric
ranking. For a sampled-contour result, `candidate.provenance` records the
randomized attempt, chosen curve, target measure, direction-first bias, drawn
opening and actual opening, whether the target was verified, the successful
trial stage (`zero_parallel_penalty` or `target_only`), and the voices' actual
extreme-measure relation. The drawn opening is a preference and may differ
from the resulting interval. The bias controls search ordering; it is not the
probability of the final result.

For an ordered-search result, provenance records its selected opening stream
and the separate/shared extreme-measure phase. A per-candidate contour target
is not recorded for this phase. The record does not include every rejected
note, unsuccessful trial, or backtracking step, and it does not explain why a
candidate ranked above another. Ordinary `first_species/4` calls do not turn
tracing on or return this metadata. `expert_explain_provenance/2` in
`expert/explain.pl` renders recorded provenance; the browser displays it under
“Recorded search” for the selected generated candidate. A user-edited or
proposed replacement is not assigned the original candidate's search history.

The analyzer's `contour_preference` remains marked as not evaluated: its
post-hoc melody analysis does not know a search target. Provenance is a
separate record of the actual search event, not an inference from a melody's
shape.

## Local first-species workspace

With Python 3 and SWI-Prolog installed, start the local interface from the
repository root:

```sh
python3 expert/ui_server.py
```

Open the address printed by the server (normally
`http://127.0.0.1:8765/`). Use `--port 8766` to choose another port. Stop the
server with Ctrl-C. It listens only on the local loopback interface; it does
not require a network service or Python packages outside the standard library.

Enter pitches such as `C4`, `F#4`, and `Bb3`, one per measure. Choose a scale
and whether the counterpoint lies above or below. You can analyze the entered
passage, generate and select ranked alternatives, preview a proposed note
change before applying it, play both voices using simple synthesized tones,
and download a piano MusicXML score for MuseScore. A preview is played as
shown; apply it before exporting. The measure table is not engraved notation
and is not a staff editor.

The interface uses the existing partial analyzer and bounded generation
wrapper. It displays hard-rule findings separately from preference
observations, reports why generation stopped, and labels scores as rankings
of the sampled solutions. The extreme-measure preference is displayed but is
not included in the numeric score. The workspace defaults to a weight of 10
for each extra parallel third, sixth or tenth beyond a run of three, compared
with 1 for each contrary-motion observation. Both weights are adjustable; a
longer run remains allowed, and only the sampled candidates are ranked. The
underlying Prolog API still uses the weights supplied explicitly in each
request. Unconstrained generation uses a five-second and ten-million-inference budget;
completion uses ten seconds and 100 million inferences. Both return at most
eight alternatives. Locked notes retain their exact written spelling, and the
generator uses canonical sharps for chromatic pitches, so an enharmonic flat
may prevent a completion.
A timeout or an inference limit is not proof that no solution exists. The
simple audio preview uses equal-tempered sine tones rather than a piano sample;
MuseScore can provide its own playback and engraving after export.

The worker uses a fixed JSON protocol to invoke Prolog, without evaluating
user input as Prolog code. MusicXML is generated in a temporary file and
returned as a browser download. The interface does not save or overwrite a
score in the repository. Its MusicXML import supports the subset described
above; it does not edit notation on a staff or explain unrecorded search
decisions beyond the limited candidate provenance above.

Run the end-to-end HTTP, Prolog, and MusicXML tests separately:

```sh
python3 -m unittest discover -s tests -p 'test_expert_ui.py'
```
