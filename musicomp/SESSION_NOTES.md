# Musicomp: session handoff

Updated 2026-11-30. The project is an experimental SWI-Prolog melody and
counterpoint generator. See README.md for commands and DEVELOPMENT.md for the
broader roadmap. These notes record the recent fifth-species work and the
user's preferences for continuing it.

## Current state

- The working tree contains substantial **uncommitted** changes on `main`.
  Preserve them; they include the work described here. No commit or push was
  requested.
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
- A soft voice-independence preference favors avoiding a changed cantus pitch
  that the counterpoint sounded in the previous measure. It is a bounded
  preference in fifth-species randomized trials, with the ordinary search and
  complete ordered fallback retained. The named penalty is separate from
  validity rules so future qualifiers can be added.

The user liked the reviewed diminution, fifth-species, and first cambiata
examples. The latest second cambiata was transcribed and implemented, and a
score was generated, but its musical evaluation has not yet been reported.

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

1. Invite review of `examples/florid_review/florid_cross_cambiata.xml`, whose
   verified second Grabner figure spans measures 3–4. It is Git-ignored.
2. Continue only after musical review: the fifth-measure G–F–D example in
   Grabner example 50 is still only partially transcribed. Other possible work
   includes additional passing and neighbor placements, ornamented suspension
   resolutions, dotted rhythms, and carefully scoped exceptional practices.
   Distinguish Grabner's general rules, preferences, and occasional liberties;
   verify notation before treating an example as authoritative.
3. Revisit search performance as figures are added. Range filtering happens
   after candidate generation, and randomized searches may be slow.
4. Longer term, define a stable module/API and explicit state for a web or
   notation interface. The current main application remains non-modular;
   test suites intentionally run in separate Prolog processes.
