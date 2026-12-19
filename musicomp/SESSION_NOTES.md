# Musicomp: session handoff

Updated 2026-12-01. The project is an experimental SWI-Prolog melody and
counterpoint generator. See README.md for commands and DEVELOPMENT.md for the
broader roadmap. These notes record the recent fifth-species work and the
user's preferences for continuing it.

## Current state

- The work described below was committed as `61da60c` (Counterpoint
  refinements) and pushed. At the start of the 2026-12-01 session, `main`
  matched `origin/main` and the working tree was clean. Check `git status`
  for changes made after that snapshot; do not assume a later tree is clean.
- The parent repository ignores `*.xml`, `*.mid`, `*.mscz`, and `*.png`.
  The Grabner scans and generated review scores are available locally but
  are ignored by Git; they will not be included in an ordinary commit.
  Decide deliberately how to preserve or regenerate examples before moving to
  another machine. Do not assume the ignored scores are disposable.
- Run all three local suites with `./test_all.sh`. They were passing after the
  latest fifth-species and cross-bar cambiata changes. The suite can take a
  while due to randomized counterpoint searches.
- The predicate index is available in the Prolog REPL as `musicomp_help.`;
  `musicomp_help(fifth_species/4).` gives focused help. The index data is in
  `musicomp_help.pl`.

## What was developed

Diminution now has a `neighbors` mode and revised source-peak and trough
handling: a measure anchored on an extreme may go beyond it, and must do so
if the preceding measure already sounded that extreme. The user approved the
examples reviewed so far. A local benchmark is available as
`swipl -q -s tests/benchmark_diminution.pl`.

Fifth species has expanded from a continuously tied fourth-species skeleton:

- Internal breaks into consonant half notes, then resumption of syncopation.
- Stepwise quarter-note passing figures, consonant quarter-note neighbors,
  and a limited eighth-note neighbor or passing pair. At most one eighth-note
  pair is currently permitted per line, a conservative program choice.
- An attacked opening and an untied second-species cadence as alternatives to
  the half-rest opening and suspended cadence.
- Two narrow *nota cambiata* figures from the user's readings of Grabner's
  example 50. The first has lower A–G–E–F in quarters over C, continuing to
  G over B. The second has upper quarter rest–G–C–B over C, followed by
  G–A–B–C over E; its first G is a fifth above C. The latter is implemented
  for the verified interval pattern and transpositions. See GRABNER_FLORID.md.
- A check of Grabner's tie-duration rule and rejection of delayed parallel
  octaves/fifths through dissonant suspensions.
- `fifth_species_guitar/4` limits both voices to sounding E2–E6, corresponding
  to internal E3–E7 in the guitar MusicXML layout; `fifth_species_in_range/6`
  accepts other inclusive internal-pitch bounds. These are pitch-range checks,
  not fingering validation.
- Soft voice-independence preferences favor avoiding interior unisons and a
  changed cantus pitch that the counterpoint sounded in the previous measure. They are bounded
  preference in fifth-species randomized trials, with the ordinary search and
  complete ordered fallback retained. The named penalty is separate from
  validity rules so future qualifiers can be added.

The user liked the reviewed diminution, fifth-species, and first cambiata
examples. On 2026-12-01 the user also found the second, cross-bar cambiata
example acceptable.

## User preferences and future direction

- Provide **MusicXML**, not MIDI, for new review examples. Existing MIDI code
  and files need not be removed.
- Include `maplist(writeln, Counterpoint)` or the corresponding variable in
  future Prolog examples when printing measures is useful.
- Respect guitar range: notes below sounding E2 need retuning, and retuning
  below D2 is unusual. Keep written/internal pitch versus guitar sounding
  octave explicit. Range alone does not establish playable fingering.
- The user noticed a cantus note entering a pitch that the counterpoint had
  sounded earlier in the preceding measure. Treat this as a preference, not a
  prohibition. The user expects more such qualifiers in future.
- The user eventually wants a friendly web GUI on Cognotrend and may want to
  integrate with a MuseScore-like notation editor. No architecture or editor
  clone has been selected. Keep the musical core and structured data reusable;
  MusicXML is the current interchange format.

## Suggested next work

1. The fifth-measure G–F–D example in Grabner example 50 has been transcribed:
   the lower counterpoint has quarter G, quarter F, half D, then whole C;
   the upper cantus has dotted-half B, the same B reattacked as a quarter,
   then whole C. The opening interval is a third. `grabner_examples.pl`
   records it, and `write_event_counterpoint_xml/4` exports the independently
   rhythmic voices. `fifth_species/4` still uses a whole-note cantus and does
   not generate this figure. An initial `fifth_species_rhythmic/4` accepts
   mixed untied cantus events, but requires the final two measures to retain
   one sounding pitch each. Pitch-changing measures permit weak-beat stepwise
   passing and neighboring dissonances while the counterpoint is sustained;
   other dissonances remain restricted. It derives a skeleton from downbeats, then checks
   the actual timeline; its unison preference checks actual sounding pitches,
   while the previous-measure overlap preference uses downbeats. Review the
   Git-ignored generated examples `rhythmic_cantus.xml` and
   `rhythmic_cantus_b.xml` before extending this profile. Invite review of
   the local Git-ignored score
   `examples/florid_review/grabner_50_cadence.xml`. Other possible work
   includes additional passing and neighbor placements, ornamented suspension
   resolutions, dotted rhythms, and carefully scoped exceptional practices.
   Distinguish Grabner's general rules, preferences, and occasional liberties;
   verify notation before treating an example as authoritative.
2. Revisit search performance as figures are added. Range filtering happens
   after candidate generation, and randomized searches may be slow.
3. Longer term, define a stable module/API and explicit state for a web or
   notation interface. The current main application remains non-modular;
   test suites intentionally run in separate Prolog processes.
