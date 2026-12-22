# Musicomp

Musicomp is an experimental SWI-Prolog program for generating constrained melodic phrases and exporting them as MIDI or MusicXML. The directory also contains MuseScore scores, PDFs, and example exports from earlier experiments.

## Files

- `musicomp.pl` defines notes, scales, phrase constraints and generators, and MIDI output. It loads `musicxml.pl`.
- `counterpoint.pl` generates first- through fifth-species counterpoint against a cantus firmus; it is loaded by `musicomp.pl`.
- `diminution.pl` generates rhythmic variations and their MIDI output; it is loaded by `musicomp.pl`.
- `musicxml.pl` exports phrases and two-voice scores to MusicXML and constructs timestamped filenames.
- `musicomp_help.pl` supplies a short predicate index and interactive help.
- `grabner_examples.pl` records transcribed examples with independent voice rhythms.
- The `.mscz`, `.pdf`, `.mid`, and `.xml` files are existing scores or exports. Their provenance and intended status still need review; the parent repository ignores some of these file types. `.mscbackup/` is ignored.
- [Code review and roadmap](DEVELOPMENT.md) records the review, limitations, and proposed next steps. [GitHub setup](GITHUB.md) explains the parent repository's SSH configuration.
- [Session handoff](SESSION_NOTES.md) summarizes recent work, review status, and priorities for resuming.

## Getting started

Install SWI-Prolog, then from this directory run:

```sh
swipl -q -l musicomp.pl
```

At the Prolog prompt:

```prolog
?- interval([c,0,4], [g,0,4], I).
I = 7.
?- note_to_midi([c,0,4], M).
M = 60.
?- write_midi([[c,0,4],[d,0,4]], 'example.mid', quarter).
?- write_musicxml([[[c,0,4],[d,0,4]]], 'example.xml').
```

A note is `[Name, Accidental, Octave]`, where `Name` is `c` through `b`, accidental is -1, 0, or 1, and octave is a number. The isometric generators accept `major`, `minor` (natural minor), `harmonic_minor`, `melodic_minor`, or `dorian`; species counterpoint accepts all of these except `dorian`. The `gen_phrases` convenience predicates use major and write files in the current directory. For example, `gen_phrases(xml, 10)` writes `combined_output.xml`, overwriting an existing file. Phrase searches can be slow. See the roadmap for remaining limitations.

Run the local test suites with:

```sh
./test_all.sh
```

The script runs each suite in a separate Prolog process and stops on failure.
The parent repository has its own separate test scripts.

The history-aware predicates `isometric_phrase/4` and
`isometric_phrase_constrained/6` share a per-thread list of previously
generated phrases. Their history persists across queries and backtracking;
call `reset_generated_phrases` to start a fresh history. Other Prolog threads
should call this reset before using the history-aware predicates. The
history-free variants `isometric_phrase/3` and
`isometric_phrase_constrained/5` do not consult or update this list.

Pitch checks use the standard 88-key range A0–C8, including accidentals. Isometric generators spell scale degrees relative to the tonic when a single accidental suffices; pitch comparisons and duplicate detection use sounding pitch. Isometric lines allow an upward minor sixth, but reject downward minor sixths, major sixths in either direction, all sevenths, and all augmented or diminished intervals. Interval quality uses the actual written letter names and accidentals. If a scale degree would require a double accidental, the generator falls back to its canonical sharp spelling, which can conservatively exclude an interval that would be acceptable with the unavailable spelling. The leading-tone approach rule applies in major, harmonic minor and melodic minor; natural minor and Dorian have a subtonic and do not apply that rule. In major, an ascending dominant–leading-tone–tonic figure is an allowed exception in any key.

MusicXML export writes one phrase per repeated measure, with whole notes, a treble clef and no time signature. Durations use one division per quarter note. It preserves supplied pitch spelling but does not infer key signatures.

## Predicate index and help

After loading `musicomp.pl`, list the main entry points or ask for a particular
indexed predicate:

```prolog
?- musicomp_help.
?- musicomp_help(diminution/5).
?- musicomp_help(first_species/4).
```

`Name/Arity` gives a predicate's name and number of arguments. In the displayed
signatures, `+` marks an input, `-` an output, and `?` an input or output.
The short index groups the principal entry points as follows:

| Area | Main predicates |
| --- | --- |
| Melodies | `isometric_phrase/3`, `isometric_phrase_constrained/5`, `choosenisosols/5` |
| Diminution | `diminution/5` |
| Counterpoint | `first_species/4` through `fifth_species/4`, `species_with_contour/8` |
| Output | `write_midi/3`, `write_musicxml/2`, `write_counterpoint_xml/4`, `write_solutions_musicxml/6`, and the diminution writers |
| History | `reset_generated_phrases/0` and the history-aware generator variants |

The index covers common entry points; this README documents additional variants
and the musical rules. SWI-Prolog's `help/1` remains available for its own
manual. Structured index entries are also available through
`musicomp_predicate(Indicator, Category, Signature, Description)`.

To reproduce the transcribed cadence from Grabner's example 50:

```prolog
?- use_module(grabner_examples),
   grabner_50_cadence(Cantus, Counterpoint),
   write_event_counterpoint_xml(Cantus, Counterpoint, 'grabner_cadence.xml', guitar),
   maplist(writeln, Cantus),
   maplist(writeln, Counterpoint).
```

This is a standalone score, not output of `fifth_species/4`. The event writer
accepts two lists of measures in upper-voice, lower-voice order. Each measure
must total a whole note, using `note(Pitch, Duration, Tie)` or
`rest(Duration)` events; durations are `eighth`, `quarter`, `half`,
`dotted_half`, and `whole`. `Tie` is `none`, `start`, or `stop`; starts and
stops must be adjacent fragments of the same written pitch. It validates the rhythm and pitch representation,
not counterpoint rules, and overwrites a valid destination. Guitar layout
sounds one octave below the internal pitches.

## Isometric lines with a chosen high or low

To specify an isometric line's unique peak or trough, use
`isometric_phrase_extreme(Scale, Root, Direction, Extreme, Measure, Line)`.
`Direction` is `up` for a highest note or `down` for a lowest note; `Measure`
is one-based, from 2 through 11, and must be an interior measure of the
generated 8–12 measure line. The specified extreme must be in the scale,
within an octave of the root, and strictly above the root for `up` or below it
for `down`. Pitches are compared by sounding value; the result uses the
key-appropriate spelling where possible. The extreme occurs exactly once.

Both forms begin and end on the specified root and retain the usual scale,
range, cadence and melodic restrictions. For `down`, uniqueness applies to
the lowest rather than the highest note: the opening and closing root may
otherwise make a unique maximum impossible. A selected extreme fixes the
overall high or low; it does not require every note to move monotonically
toward and away from that point, or stay on one side of the root. Backtracking
returns alternatives; a particular combination of inputs may have no solution.
Existing `isometric_phrase/3` calls remain unconstrained by this option.
To require a particular length, bind it before the generator, for example
`length(Line, 8), isometric_phrase_extreme(major, [c,0,4], up, [e,0,4], 6, Line)`.

```prolog
?- findnsols(5, Line,
             isometric_phrase_extreme(major, [c,0,4], up, [e,0,4], 6, Line),
             Lines),
   maplist(writeln, Lines).

?- findnsols(5, Line,
             isometric_phrase_extreme(major, [c,0,4], down, [a,0,3], 6, Line),
             Lines),
   maplist(writeln, Lines).
```

The resulting `Line` can be passed to `triple_isometric/2`,
`triple_diminution/5`, or the existing isometric and counterpoint writers.

For guitar, use the corresponding `isometric_phrase_guitar/3`,
`isometric_phrase_constrained_guitar/5`, or `isometric_phrase_extreme_guitar/6`.
Each tries the standard 24-fret range first: sounding E2–E6, represented
internally as E3–E7. On backtracking, drop-D results may extend down to
sounding D2 (internal D3); pitches below D2 are outside this guitar profile.
The form with one extra final argument returns or selects `standard` or
`drop_d`. A `drop_d` result actually contains a pitch below standard low E.
The unrestricted generators remain available for piano and other instruments.
Searching exhaustively for all standard results before drop-D results can take
time; bind the tuning argument to `drop_d` to request that group directly.

For example, to generate a guitar score with the C-minor peak from above:

```prolog
?- once(isometric_phrase_extreme_guitar(minor, [c,0,4], up, [a,-1,4], 6,
                                        Line, Tuning)),
   triple_isometric(Line, Measures),
   write_triple_musicxml([Measures], 'guitar_line.xml', guitar),
   format('Required tuning: ~w~n', [Tuning]),
   maplist(writeln, Measures).
```

The guitar layout writes the score an octave above its sounding pitch; the
range check does not determine fingerings. For a drop-D example, replace the
generator call with
`isometric_phrase_extreme_guitar(major, [c,0,4], down, [d,0,3], 6, Line, drop_d)`.

For a labeled, repeating C-major comparison of 20 guitar lines, run
`swipl -q -s examples/isometric_twenty_guitar.pl`. Eighteen examples fit
standard tuning; two explicitly demonstrate the drop-D low D. The labels use
the written guitar octave, one octave above the sounding pitch.

For a listening score with 20 different extreme-pitch and measure combinations
in C major, run:

```bash
swipl -q -s examples/isometric_twenty_extremes.pl
```

It writes labeled, ten-measure 3/4 lines with individual repeat signs. Every
line begins and ends on C4; the examples vary the peak or trough and its
measure, with each selected pitch shown at two positions. The same pitch can
therefore appear as the extreme in more than one line.
`write_triple_labeled_lines_xml/3` also accepts a list of `line(Label, Pitches)`
terms for other labeled isometric scores.

## Randomly choose isometric lines for MusicXML

`choosenisosols(Count, CandidateLimit, Scale, Root, Filename)` collects up to
`CandidateLimit` isometric solutions, randomly chooses `Count` without
replacement, and writes them to a MusicXML file. For example:

```prolog
?- choosenisosols(5, 100, dorian, [d,0,4], 'd_dorian_lines.xml').
```

Use `major`, `minor` (natural minor), `harmonic_minor`, `melodic_minor`, or `dorian` and the desired tonic. Both
counts must be positive integers and `Count` must not exceed `CandidateLimit`.
If the search finishes with fewer than `Count` lines, the predicate fails
without opening the file. Otherwise it overwrites the specified file. The
random selection is uniform over the candidates found, which are the first
solutions in Prolog's search order; it is not a uniform sample of all possible
lines. During the search it reports elapsed time and a rough remaining-time
estimate from the average candidate rate. Updates appear as candidates are
found; search difficulty can change, so the estimate can be inaccurate,
especially early on. Finding a large candidate pool may take time.

## Harmonic and melodic minor

Use `harmonic_minor` for a minor scale with a raised seventh, or
`melodic_minor` for the classical directional form. For C, the harmonic
form contains A-flat and B-natural. The melodic form uses A-natural and
B-natural when approached from below, and A-flat and B-flat when approached
from above. A turning note retains the form with which it was approached;
a repeated note does not change direction. The first note has no approach
and therefore has no directional restriction. These are explicit generator
rules, rather than a general treatment of chromatic inflection.

`in_scale/3` treats both forms of the melodic sixth and seventh as candidates;
complete melodies are checked for direction separately. This applies to
isometric lines, diminution, species counterpoint and moving cantus lines,
including the triple-meter profiles. Existing range, cadence, interval and
counterpoint restrictions still apply and can make some searches slow or
leave them without a solution. Natural minor remains available as `minor`.
For example:

```prolog
?- once(isometric_phrase_extreme(melodic_minor, [c,0,4], up,
                                 [a,0,4], 6, Line)).
?- once(isometric_phrase_extreme(harmonic_minor, [c,0,4], up,
                                 [e,-1,4], 6, Line)).
```

## Dorian isometric lines

Choose `dorian` and a tonic to generate a modal line; for example,
`isometric_phrase(dorian, [d,0,4], Line)` uses D E F G A B C. The same
isometric constraints apply as in major and minor. Dorian's seventh is a
whole tone below the tonic, so the major leading-tone approach rule is not
applied; no optional raised leading tone is introduced. Isometric scale degrees
use the tonic's spelling when a single accidental is sufficient.
Dorian is also supported by `diminution/5`; species counterpoint currently
supports major, natural minor, harmonic minor and melodic minor.

For all counterpoint species, including triple meter and moving cantus lines,
the highest and lowest sounding pitches in both voices within each measure
must fit within a major tenth (16 semitones). This includes notes sounding at
different times and tied notes; rests do not contribute to the span.

## First-species counterpoint

For the ordinary 4/4 species generators, a cantus leading tone at the
downbeat is not doubled at the unison or octave (in minor, this means the
raised seventh). The generators also prefer to avoid more than three
consecutive parallel thirds, sixths, or tenths; this is a bounded search
preference, not a validity rule. In fifth species, both voices may not skip
in the same direction across a barline, and a dissonant suspension may not
resolve to an octave. The moving-cantus profile checks the pitches actually
sounding at the barline and at the resolution.

Generate a cantus and an upper counterpoint, then write both voices together:

```prolog
?- once((isometric_phrase(major, [c,0,4], Cantus),
         first_species(major, Cantus, above, Counterpoint))),
   write_counterpoint_midi(Counterpoint, Cantus, 'counterpoint.mid', quarter),
   write_counterpoint_xml(Counterpoint, Cantus, 'counterpoint.xml', piano).
```

The search can take time. Keeping both generators inside `once/1` lets Prolog try another cantus if a given one has no solution. To use a phrase you already have, pass its list as `Cantus`. Use `below` instead of `above` to place the counterpoint below the cantus; then pass `Cantus, Counterpoint` in that order to the writers, which expect upper voice first. `first_species(Scale, Cantus, Counterpoint)` defaults to `above`. Press `;` to find alternatives when not using `once/1`.

`write_counterpoint_midi/3` defaults to whole notes; `/4` accepts `whole`, `half`, or `quarter`. Both voices start together and each note has the same duration. `write_counterpoint_xml/4` accepts `piano` (treble and bass staves), `single` (two voices on one treble staff), or `guitar` (two voices on one octave-below treble staff); `/5` adds a title as its last argument. MusicXML uses whole notes. Both writers require nonempty voices of equal length. Output filenames are relative to the Prolog working directory and existing files are overwritten.

The generator implements a **defined introductory first-species rule set**, rather than every historical school's rules. The cantus must be a valid piano-range major or supported minor-scale phrase beginning and ending on the same tonic, with a step into the final. The added voice stays on the requested side; vertical intervals are consonant, with a perfect opening and an ending at a unison, octave, or (for upper counterpoint) fifth. There are no interior unisons, voice crossing or overlap, parallel perfect intervals, or similar motion into a perfect interval. A unison or octave cadence approaches the tonic in contrary steps from scale degrees 2 and 7; minor permits the raised seventh at the cadence. An upper fifth ending uses cantus 2–1 against counterpoint 4–5 in contrary stepwise motion. The added voice moves mostly by step, has unique highest and lowest sounding pitches and a range of at most 16 semitones, and recovers from leaps greater than a major third by an opposite step. Larger leaps are restricted. An extreme may occur twice only when it occurs as both the first and last notes, with no interior occurrence. This high- and low-point rule applies to all species. The two voices must have different highest sounding pitches and different lowest sounding pitches. Solutions where their respective high points and low points occur in different measures are returned first; solutions that share an extreme’s measure are returned only after those preferred solutions are exhausted. Tied notes count in every measure where they sound. This ordering can increase search time, particularly when requesting several solutions. Enharmonic intervals are judged by sounding pitch, not notated interval spelling, and generated spellings use sharps. Some valid cantus melodies have no solution under these rules. See [development notes](DEVELOPMENT.md) for limitations and sources.

## Second-species counterpoint

Use `second_species/4` to generate two counterpoint notes for each cantus note, with one final sustained note. For example:

```prolog
?- once((isometric_phrase(major, [c,0,4], Cantus),
         second_species(major, Cantus, above, Counterpoint))),
   write_second_species_midi(Cantus, Counterpoint, 'second.mid'),
   write_second_species_xml(Cantus, Counterpoint, above, 'second.xml', piano).
```

`second_species/3` defaults to `above`; `/4` also accepts `below`. Keep both generators inside `once/1` to let Prolog try a different cantus if needed. The added voice contains `2*N-1` pitches for `N` cantus notes. Its first `2*N-2` pitches are half notes, followed by one whole note; each cantus note is a whole note. MIDI writes synchronized tracks at 480 ticks per quarter note. MusicXML writes one 4/4 measure per cantus note, using either `piano` or `single` layout. For a lower counterpoint, pass `below` to the MusicXML writer as well; the MIDI writer always takes cantus first. The optional sixth argument of `write_second_species_xml/6` specifies a title.

The implementation uses the first-species melodic and cadence rules above, adapted to second species: downbeats are consonant; a weak beat may be dissonant only when approached and left by step in the same direction. Consecutive perfect fifths and octaves on downbeats are excluded. Similar motion between nonadjacent downbeats into a perfect interval can be allowed because an intervening half note changes the actual voice leading; similar-motion approaches at the barline remain excluded. This follows the distinction described by [Open Music Theory](https://human.libretexts.org/Bookshelves/Music/Music_Theory/Open_Music_Theory_2e_%28Gotham_et_al.%29/02%3A_Counterpoint_and_Galant_Schemas/2.03%3A_Second-Species_Counterpoint). The first note sounds on the downbeat; opening rests and a whole-note penultimate measure are not implemented. Both voices finish on a whole note, with the last counterpoint half note and penultimate cantus note approaching the tonic by contrary step. The same caveats about pitch spelling, historical rule variations, and unsatisfiable cantus phrases apply.

## Third-species counterpoint

Generate four notes against each cantus note with:

```prolog
?- once((isometric_phrase(major, [c,0,4], Cantus),
         third_species(major, Cantus, above, Counterpoint))),
   write_third_species_midi(Cantus, Counterpoint, 'third.mid'),
   write_third_species_xml(Cantus, Counterpoint, above, 'third.xml', piano).
```

Third-species direction choices use the shared contour bias described below, while retaining all the third-species rules.

`third_species/3` defaults to `above`; `/4` also accepts `below`. The added voice has `4*N-3` pitches for `N` cantus notes: four quarter notes per whole-note cantus, then a final whole note in both voices. For a lower counterpoint, also pass `below` to the XML writer. XML layout can be `piano` or `single`; an optional sixth argument supplies the title. Both exports take the cantus first and overwrite existing files.

This is a conservative third-species rule set: beat 1 is consonant. Beat 3 must also be consonant unless beats 2 and 4 are both consonant and beat 3 is approached by step. A dissonance on beats 2, 3, or 4 must also be approached and left by step as a passing or neighboring tone. Consecutive dissonances are excluded, as is repeating the first two quarter notes on beats 3 and 4 of a measure (such as E–F–E–F). Successive four-quarter measures must also have different melodic motion patterns: semitone and whole-tone steps count alike, as do minor and major thirds, with direction preserved. For example, ascending E–F–G–A followed by F–G–A–B is prohibited. Larger leaps are compared by semitone size, and the final whole-note measure is excluded. Pitch comparison uses sounding pitch. The cadence and voice-crossing restrictions follow the shared species predicates. Consecutive downbeats may not repeat a perfect fifth or octave, and neither may beat 3 and the following downbeat. Similar motion between nonadjacent downbeats into a perfect interval is allowed when the actual beat-4-to-downbeat approach satisfies the barline rule. This distinction is described in [Open Music Theory’s third-species chapter](https://human.libretexts.org/Bookshelves/Music/Music_Theory/Open_Music_Theory_1e_%28Wharton_and_Shaffer_Eds%29/02%3A_Voice-Leading_and_Model_Composition/2.05%3A_Strict_Two-Voice_Composition_-_Composing_a_Third-Species_Counterpoint). An upper final fifth is supported. The counterpoint moves mostly by step, stays within 16 semitones, and follows the same high- and low-point rule as the other species. Opening rests, double neighbors, and the *cambiata* are not implemented. Searches can be slow or fail for some cantus melodies; pitch-spelling limitations also apply.

## Fourth-species counterpoint

Generate a syncopated line with tied suspensions:

```prolog
?- once((isometric_phrase(major, [c,0,4], Cantus),
         fourth_species(major, Cantus, above, Counterpoint))),
   write_fourth_species_midi(Cantus, Counterpoint, 'fourth.mid'),
   write_fourth_species_xml(Cantus, Counterpoint, above, 'fourth.xml', piano).
```

`fourth_species/3` defaults to `above`; `/4` also accepts `below`. Use the same position for the XML writer, which supports `piano` and `single`; an optional sixth argument sets the title. Both writers take the cantus first and overwrite existing files.

`Counterpoint` is a list of measures. The first is `[rest, Note]` (a half rest followed by a half note); each tied interior measure is `[tie(Note), NextNote]`, where `tie(Note)` continues the preceding measure's note through the downbeat. The penultimate measure may instead be `[Strong, Weak]`, two newly attacked half notes with a second-species cadence; the final measure is `[Note]`, a whole note. For example, `[[rest,[c,0,5]],[tie([c,0,5]),[b,0,4]],[[c,0,5]]]` contains a 7–6 suspension over C–D–C. MIDI sustains the tied note without a new attack. MusicXML writes the ties for playback and notation. The high- and low-point rule counts note attacks, not tied continuations.

The line uses continuous syncopation until the penultimate measure; other internal breaks and opening alternatives are not implemented. Weak-beat notes are consonant; held downbeats may be consonant or prepared dissonances. Supported upper suspensions are 4–3, 7–6, and 9–8; lower suspensions are 2–3, 4–5, and 9–10, including octave compounds. Dissonant suspensions resolve downward by step. The penultimate measure may use a 7–6 suspension above or 2–3 below, or break the tie and use two consonant half notes followed by a second-species cadence. The cadence normally approaches the tonic in contrary steps from scale degrees 2 and 7; the shared cadence checker also admits cantus 2–1 against an upper 4–5 ending. The existing motion, range, and unique-extrema rules also apply. This strict profile can have no solution for a given cantus; interval qualities are still assessed by sounding pitch rather than written spelling.

A pair of consecutive weak beats cannot form two perfect fifths or two
octaves, even if the intervening downbeat is consonant. These after-beat
perfect intervals can sound like parallels in the underlying line; see
[Open Music Theory's fourth-species discussion](https://openmusictheory.github.io/fourthSpecies.html).
A dissonant suspension cannot separate two perfect fifths or two octaves:
the fourth-species skeleton and fifth-species ornament check reject these
delayed parallel perfect intervals.

## Fifth-species counterpoint

Generate a mixed-rhythm florid line and export it:

```prolog
?- once((isometric_phrase(major, [c,0,4], Cantus),
         fifth_species(major, Cantus, above, Counterpoint))),
   write_fifth_species_midi(Cantus, Counterpoint, 'fifth.mid'),
   write_fifth_species_xml(Cantus, Counterpoint, above, 'fifth.xml', piano),
   maplist(writeln, Counterpoint).
```

`fifth_species/3` defaults to `above`; `/4` also accepts `below`. Pass the same position to the XML writer and choose `piano` or `single`. An optional sixth XML-writer argument sets the title. The writers take the cantus first, and overwrite existing files.

The output is a list of measures containing explicit events: `rest(half)` and `note(Pitch, Duration, Tie)`, where duration is `quarter`, `half`, or `whole` and tie is `start`, `stop`, or `none`. Each measure lasts one cantus whole note. Tie continuations are sustained rather than reattacked; both voices end with a whole note.

This florid profile starts from a fourth-species-style line, with optional
breaks into newly attacked half notes. In a break, stepwise passing notes may
appear on the second quarter or on the third beat, between consonant notes.
The third-beat figure uses the existing third-species accent rule. An optional
eighth-note neighbor leaves a consonant note by step and returns to it; it may
be dissonant. Alternatively, two eighth notes may pass by step in the same
direction between consonant notes; at most one of the two may be dissonant.
The implementation uses at most one eighth-note pair per line,
a conservative program choice reflecting Grabner's advice to use eighths
sparingly. Another figure shortens a tied half note to a quarter and adds a
consonant quarter attack. At least one quarter- or eighth-note figure is
required.

The randomized search favors lines that bring back a rhythmic figure from
the first half of the phrase. A later measure counts when it matches the
durations, rests, and ties of an early measure with at least three events.
Pitches and melodic intervals can differ. Each later occurrence counts once.
When two sampled lines reuse the rhythm equally often, the search can
favor the one with more returns that preserve the exact melodic intervals
at a different pitch.
This is a search preference, so a line without a repeat is still eligible.

An untied measure may also use four quarters with a consonant stepwise
neighbor returning to the first pitch, followed by another consonant note.
The final quarter of this figure is untied. Dissonant quarter-note neighbors
are not enabled in this profile.

The generator also supports a narrow *nota cambiata* based on Grabner's
example 50: four quarters descend by step, descend by a third, and rise by
step; the next measure begins with a further rising step to the second pitch.
The second note is dissonant; the first, third, fourth and following downbeat
are consonant. The figure occurs in an untied measure and resolves to a newly
attacked next downbeat.

A second supported example spans two measures: a quarter rest, then G–C–B
in quarters above a whole-note C, followed by G–A–B–C in quarters above E.
The G starts a fifth above the cantus, the B at the barline is dissonant and
leaps down to G, and the subsequent notes rise by step. This exact interval
pattern can be transposed; it does not implement every cross-bar cambiata.

The line may start with a half rest or two consonant half notes, and may use
either a suspended cadence or an untied second-species cadence. Existing
range, unique-extrema and motion checks apply. Dotted rhythms, additional
passing and neighbor placements, and more elaborate suspension figures are
not yet implemented. Some valid cantus lines have no solution in this profile.
See [development notes](DEVELOPMENT.md) for planned extensions.

For standard 24-fret guitar range, use `fifth_species_guitar/4`; it checks
both voices against sounding E2–E6 (internal pitches E3–E7). This checks pitch
range only, not fingering. Custom inclusive internal-pitch limits are available
with `fifth_species_in_range/6`. For example:

```prolog
?- Cantus = [[g,0,4],[b,0,4],[c,0,5],
             [b,0,4],[a,0,4],[g,0,4]],
   once(fifth_species_guitar(major, Cantus, below, Counterpoint)),
   write_fifth_species_xml(Cantus, Counterpoint, below, 'guitar_florid.xml', guitar),
   maplist(writeln, Counterpoint).
```

For `fifth_species_in_range(Scale, Cantus, Position, Low, High, Counterpoint)`,
`Low` and `High` use the internal note representation; guitar MusicXML sounds
an octave lower. A range excludes a cantus outside it and can make a search
slow or leave it without a solution.

### Comparing complementary rhythms

Run `swipl -q -s examples/complementary_guitar.pl` to sample valid pairs
for one isometric source and export the three highest-scoring pairs to
`examples/florid_review/`. The example compares alternative diminutions and
counterpoints, including a passing figure into the next measure. The score
adds one for an offbeat attack while the other voice sustains and subtracts
one for simultaneous offbeat attacks; barline attacks and attacks during a
rest do not count. Tied continuations are not attacks. It is a simple soft
ranking of a bounded sample, not a guarantee of the best or most musical pair.
The moving-cantus profile still requires the final two measures to hold one
pitch and restricts which diminished figures can accompany counterpoint.

### Rhythmic cantus: initial support

`fifth_species_rhythmic/4` accepts the cantus as a list of measures. Each
measure contains one or more untied `note(Pitch, Duration, none)` events
totaling a whole note. The generator uses each downbeat pitch as the existing
fifth-species skeleton, then checks the actual pitches and rhythms against
the counterpoint. For guitar range use `fifth_species_rhythmic_guitar/4`:

```prolog
?- Cantus = [[note([c,0,4],whole,none)],
             [note([b,0,3],dotted_half,none),note([b,0,3],quarter,none)],
             [note([c,0,4],dotted_half,none),note([b,0,3],quarter,none)],
             [note([d,0,4],whole,none)], [note([c,0,4],whole,none)],
             [note([e,0,4],whole,none)], [note([d,0,4],whole,none)],
             [note([c,0,4],whole,none)]],
   once(fifth_species_rhythmic_guitar(major, Cantus, above, Counterpoint)),
   write_fifth_species_rhythmic_xml(Cantus, Counterpoint, above,
                                   'rhythmic_cantus.xml', guitar),
   maplist(writeln, Cantus),
   maplist(writeln, Counterpoint).
```

This is deliberately conservative: in a measure where the cantus changes
sounding pitch, dissonances are limited to weak-beat eighth or quarter notes
approached and left by step as passing or upper/lower neighboring tones. The
counterpoint normally stays sustained through the dissonant note. For a
passing tone, it may instead resolve the dissonance by step to a consonance
while the cantus note is still sounding; if it attacks at the passing tone's
onset, it must also approach by step. The intervals before and after the
cantus dissonance must be consonant. For a second-beat passing quarter,
generation offers quarter–eighth–eighth–half and dotted-quarter–eighth–half
counterpoint rhythms; the dotted quarter is held into the dissonance. For a
fourth-beat passing quarter resolving across the barline, it also offers
half–quarter–eighth–eighth. The resolution may occur in the same
measure or across a barline, and the counterpoint may move at the resolution.
To regenerate and print a guitar example of counterpoint moving during a
passing tone, run `swipl -q -s examples/rhythmic_moving_counterpoint_example.pl`.
For the held and fourth-beat figures, run
`swipl -q -s examples/rhythmic_passing_rhythms.pl`.
Simultaneous changes are checked for crossing, overlap, parallel perfects and
similar motion into a perfect interval. Fifth-species dissonance rules still
apply in measures where the cantus holds or reattacks the same pitch. The final
two measures must each retain a single sounding cantus pitch, though they may
reattack it; the input cantus cannot yet contain rests or ties. The supplied
notes must be in the scale (with the existing minor-cadence exception); the
program does not validate every melodic convention of a user-supplied cantus.
The contour and previous-measure pitch-overlap preferences currently use the
cantus downbeats; the interior-unison preference checks the actual sounding
timeline. Some searches may be slow or have no solution.

To recreate two comparison scores using the same counterpoint and a D–E–D
cantus neighbor or D–E–F passing figure, run from this directory:

```sh
swipl -q -s examples/rhythmic_cantus_examples.pl
```

This prints both voices and writes (or overwrites)
`examples/florid_review/rhythmic_quarter_neighbor.xml` and
`examples/florid_review/rhythmic_quarter_passing.xml`.

The generator also checks Grabner's tie-duration rule: a tied continuation
must be no longer than the preceding written note. Its current half-to-half
and half-to-quarter ties already satisfy this rule; it will matter as further
rhythms are added.

## Several solutions in one MusicXML score

Use `findnsols/4` to collect solutions for one fixed cantus, then pass the resulting list to `write_solutions_musicxml/6`:

```prolog
?- Cantus = [[c,0,4],[b,0,3],[c,0,4],[d,0,4],
             [c,0,4],[e,0,4],[d,0,4],[c,0,4]],
   findnsols(5, Counterpoint,
             third_species(major, Cantus, above, Counterpoint),
             Solutions),
   write_solutions_musicxml(Cantus, third, above, Solutions,
                            'solutions.xml', piano).
```

The species argument is `first`, `second`, `third`, `fourth`, or `fifth`; it must match the generator used to produce `Solutions`. Set position to `above` or `below`, matching the generator, and layout to `piano`, `single`, or `guitar`. The optional seventh argument supplies a score title. Solutions appear sequentially, each labeled and accompanied by the same cantus; double barlines separate them. The combined MusicXML requests a system break after every eight measures across the full score, in either staff layout. A notation program may still reflow the score or insert earlier breaks if the measures do not fit. Clefs and time signatures are declared once at the beginning rather than repeated for each solution. Rhythms and ties follow the corresponding single-solution writers.

`findnsols/4` may find fewer results than requested and can take time. The writer requires at least one solution, validates the shape and ties of each input, and overwrites the destination. It does not independently verify every counterpoint rule or infer the species or position. The combined writer produces MusicXML; there is no combined MIDI writer yet.

An upper fifth is permitted by the shared ending and cadence predicates, and can be generated in first and third species. Other existing constraints still apply. In particular, the second- and fourth-species profiles' rules against repeated counterpoint notes and hidden or parallel perfect intervals can prevent fifth endings; the current fifth-species profile also requires a suspended tonic cadence. The cantus continues to end on its tonic. These limitations mean that requesting more solutions does not guarantee a fifth ending for every species or cantus.

## Melodic contour and direction bias

All five species choose `up` or `down` with equal probability at the start of a randomized search. For a multi-solution query, each species makes a fresh choice on each of up to 40 randomized attempts and suppresses duplicate melodies before continuing with the complete search. It also chooses a target measure uniformly from the first through the penultimate measure. For targets after the first, up to and including the target it tries the chosen direction first with 60% probability at each eligible interior note; afterward, it biases motion in the opposite direction to encourage a return toward the cadence. When the target is the first measure, it instead biases subsequent eligible choices downward, for either curve. During randomized trials it seeks a solution whose high point (for `up`) or low point (for `down`) sounds in the target measure. For example, `up` encourages an arch and `down` encourages a valley. The bias affects candidate order, not a mandatory shape or the probability distribution of the resulting solutions. Existing constraints, forced suspension resolutions, tied notes, and cadences take precedence; backtracking can use the other direction.

To choose a different probability and see the selected curve, use `species_with_contour/7`:

```prolog
?- Cantus = [[c,0,4],[d,0,4],[c,0,4]],
   once(species_with_contour(first, major, Cantus, above,
                             0.75, Curve, Counterpoint)).
```

The arguments are species (`first` through `fifth`), scale, cantus, position, bias, curve, and result. To inspect or specify the target measure, use the eight-argument form, with the one-based target immediately before the result:

```prolog
?- Cantus = [[c,0,4],[b,0,3],[c,0,4],[d,0,4],
             [c,0,4],[e,0,4],[d,0,4],[c,0,4]],
   once(species_with_contour(first, major, Cantus, above,
                             0.6, up, 4, Counterpoint)).
```

Leave the target unbound to see the randomly selected measure; specify an integer from 1 through the penultimate measure to choose it. If no target-matching result is found within the bounded random trials, the ordered fallback may have its extreme elsewhere. Bias is a number between `0.0` and `1.0`: `0.75` tries the preferred direction first 75% of the time. Leave `Curve` unbound for a 50–50 random choice, or supply `up` or `down` to select it. The usual species predicates use `0.6` and choose the curve randomly. Call `set_random(seed(42))` before the query for reproducible results.

To avoid very slow random search paths, randomized trials have a fixed search budget. If they do not find a solution, the generator uses the complete ordered search. For all species, further solutions on backtracking first come from additional independent randomized attempts, with duplicates removed; after those attempts, the complete fallback search supplies remaining solutions while drawing among opening intervals. Direct `species_with_contour` calls use the complete fallback after their first randomized result. The returned curve and target identify the preference attempted, not a guarantee that a fallback or later backtracking solution reaches that extreme in the chosen measure. A 50–50 choice of contour is not a guarantee that half the returned melodies will have each shape: constraints, unsuccessful attempts, and duplicate filtering affect the result. In particular, if a minimum occurs in the first measure, subsequent notes cannot descend below it while it remains the overall minimum, so the downward bias must give way to other choices or the fallback. Tied notes count in every measure where they sound. The high- and low-point preference between the voices remains in force.

For fourth species, randomized contour trials first make a bounded attempt to
avoid interior unisons while retaining the parallel-imperfect preference.
Tied notes count as sounding; opening and final unisons remain unpenalized.
The ordinary trial and complete ordered search remain available, so an
interior unison is a less-preferred solution, not a prohibition or a
guarantee that the first returned line avoids one.

For fifth species, each randomized contour trial first makes a bounded attempt
to find a line where a changed cantus pitch was not sounded by the counterpoint
in the preceding measure and the voices avoid interior unisons. Tied notes
count as sounding and enharmonic pitches compare by sound. Opening and final
unisons are not penalized. If that attempt does not find one, the ordinary search is
used; the complete ordered fallback retains less-preferred lines. This is a
voice-independence preference, not a prohibition or a guarantee that results
are globally ordered by preference.

## Guitar notation

All two-voice and multi-solution MusicXML writers accept `guitar` as the layout. It places both voices on one treble staff with an 8 below the clef. For guitar layout, an input such as G4 is displayed at the written G4 position and sounds as G3 in MuseScore. The XML encodes the sounding pitch one octave below the input and uses the octave-below clef without a second transposition. This is an octave lower than a MIDI file written directly from the same input. The option does not check a guitar's physical range, fingering, or whether both voices can be played simultaneously. Inputs in octave 0 cannot be represented one octave lower in MusicXML and are rejected for this layout.

To try it with your cantus:

```prolog
?- Cantus = [[c,0,4],[b,0,3],[c,0,4],[d,0,4],
             [c,0,4],[e,0,4],[d,0,4],[c,0,4]],
   findnsols(3, Counterpoint,
             third_species(major, Cantus, above, Counterpoint), Solutions),
   write_solutions_musicxml(Cantus, third, above, Solutions,
                            'guitar_test.xml', guitar).
```

Open `guitar_test.xml` in MuseScore and check the 8 below the treble clef, both voices, and playback. The same layout option works with `write_counterpoint_xml/4` and the single-solution `write_second_species_xml/5` through `write_fifth_species_xml/5` predicates.

## Random starting interval

For every species, the first sounding counterpoint note is selected relative to the opening cantus note. Each randomized solution attempt draws a unison with 30% probability, a perfect fifth with 30%, or an octave with 40%; this applies above or below the cantus and includes fourth and fifth species after their initial rest. A multi-solution search makes fresh weighted draws rather than fixing one opening for the whole batch.

These are probabilities for the **draw**, not guarantees about a batch's final proportions. Range limits, the other counterpoint rules, contour preferences, duplicate removal, and finite randomized search can prevent a drawn opening from producing a result. The generator can backtrack to another opening. Its complete fallback draws among opening-specific searches using the same weights, adjusting for searches that have been exhausted. Set `set_random(seed(42))` before a query to reproduce its random choices.

## Diminution of an isometric melody

`diminution(Scale, Root, Phrase, Mode, Measures)` generates a monophonic
variation of a line of whole-note pitches. `Scale` is `major`, `minor` (natural minor), `harmonic_minor`, `melodic_minor`, or `dorian`,
`Root` and each pitch have the usual `[letter, accidental, octave]` form, and
`Mode` is `halves`, `quarters`, `neighbors`, `syncopated`, or `mixed`. Each original pitch
sounds at the beginning of its corresponding measure, and the final pitch
fills a whole measure. The final sounding pitch is approached from the
previous attack by a semitone or whole tone; a tied continuation is not a
new attack. Added pitches stay within the original pitch range except in a
measure whose anchor is a highest or lowest pitch of the source line. Such a
measure may rise above the source high or fall below the source low,
respectively. If the preceding measure already sounds that source extreme,
the corresponding measure must go beyond it. Tied notes count as sounding;
all occurrences of a tied source high or low are treated as extreme measures.
Scale and piano-range limits still apply.
Backtracking yields alternative variations.

The `neighbors` mode generates quarter-note measures and requires at least one
neighbor figure: the anchor moves by a scale step to an upper or lower
neighbor, returns to the anchor, and departs by step. Other measures can use
the ordinary quarter-note figures. Existing range, repetition, cross-bar leap
recovery, and final-cadence rules still apply, so some lines have no solution.

For example, in `swipl -q -l musicomp.pl`:

```prolog
?- Line = [[c,0,4],[b,0,3],[c,0,4],[d,0,4],
           [c,0,4],[e,0,4],[d,0,4],[c,0,4]],
   once(diminution(major, [c,0,4], Line, quarters, Variation)),
   write_diminution_xml(Variation, 'diminution.xml', guitar),
   write_diminution_midi(Variation, 'diminution.mid'),
   maplist(writeln, Variation).
```

Use `single` in place of `guitar` for an ordinary treble clef. As with the
other guitar writers, the guitar score is encoded to sound an octave below the
internal notes in MuseScore; the MIDI writer uses the internal pitches.
The optional fourth argument of `write_diminution_xml/4` supplies a title.
The result is a list of measures containing events such as
`note([c,0,4],half,none)`; durations are `whole`, `half`, `quarter`, and
`eighth`, and ties are `none`, `start`, or `stop`.

The implementation follows the photographed instructions conservatively:
for half-note, quarter-note and mixed variations, an immediately repeated
two-note motif is rejected, including across bar lines; adjacent four-quarter measures cannot repeat the same directional
interval pattern, and an identical four-quarter measure cannot recur later.
Quarter-note downbeats cannot leap upward, and leaps across bar lines require
contrary stepwise continuation. It favors stepwise motion and avoids two
successive thirds in the same direction (a triad outline). Syncopated
variations anticipate selected anchors with a tied half note and also include
ordinary half notes. Mixed variations combine half and quarter measures,
including half–quarter–quarter and half–quarter–eighth–eighth measures;
eighth notes occur only in pairs following a quarter, in at most one measure. Mixed mode also permits tied half notes alongside quarters. The generator
does not implement every possible changing-note or syncopation figure shown
in the source. Preserving anchors and the placement of extremes helps retain the original profile,
but does not guarantee every aspect of a melody's perceived contour.

Run the focused tests with:

```sh
swipl -q -s tests/diminution_tests.pl -g run_tests,halt -t 'halt(1)'
```

To time the first one and first 20 variations in each mode for the C-major
and D-Dorian sample lines, run `swipl -q -s tests/benchmark_diminution.pl`.
The output reports elapsed time, inference counts, and how many variations
were found, with a 10-second limit per request. Timings depend on the machine.

To put several diminution variations in a single MusicXML score:

```prolog
?- Line = [[c,0,4],[b,0,3],[c,0,4],[d,0,4],
           [c,0,4],[e,0,4],[d,0,4],[c,0,4]],
   findnsols(5, Variation,
             diminution(major, [c,0,4], Line, quarters, Variation),
             Variations),
   write_diminution_solutions_xml(Variations, 'quarter_solutions.xml', guitar).
```

The writer accepts `single` or `guitar`, labels the variations, separates them
with double barlines, and requests a system break after every eight measures.
It validates all variations before opening the output file. An empty list or
an invalid variation fails; a valid call overwrites an existing file. Use
`write_diminution_solutions_xml(Variations, Filename, Layout, Title)` to set a
custom title. MuseScore may insert additional system breaks to fit the music.

## Initial triple-meter support

The 3/4 profile uses the same pitch lists as the isometric generators, with
one dotted half note per measure. `triple_isometric(Line, Measures)` adds the
rhythms; `triple_diminution(Scale, Root, Line, Mode, Measures)` accepts
`quarters` (three quarter notes per measure) or `triplets` (quarter-note
measures with at least one group of three eighth-note triplets on the first
beat, followed by two quarters). The last measure is a dotted half. The
existing peak/trough placement, cadence, scale and melodic restrictions apply.
The highest sounding pitch in the complete diminution occurs once. In the
measure anchored on the isometric high point, a shorter note may rise above
that source pitch to create the unique peak.
`triplet_eighth` means one third of a quarter note, not an ordinary eighth.

`triple_counterpoint(Scale, Cantus, Position, Style, Measures)` supports
`first` (dotted halves), `second` (two dotted quarters), `third` (three
quarters), `triplets` (three-quarter counterpoint with a stepwise neighbor
figure in one beat), and `florid` (a limited mixture of repeated triplet
neighbors and quarters with either a half-note break or a prepared suspension
tied over the barline). The last measure
is a dotted half. For three-quarter
counterpoint the first beat is consonant and weak-beat dissonances must be
approached and left by step as passing or neighbor notes; downbeat perfect
intervals and the cadence follow the existing counterpoint checks. In the
triplet figure the middle note may be dissonant between consonant neighbors.
At a measure opening, the leading tone in the cantus is not doubled at the
unison or octave. In minor this applies to the raised seventh, one semitone
below the tonic.
Counterpoint generation also prefers to break a run after three consecutive
parallel thirds, sixths or tenths. This is a soft preference: the generator
may return another valid line if its bounded search does not find a preferred
one. A rest, intervening melodic motion, contrary or oblique motion, or a
different interval breaks the run; thirds and tenths are counted separately.
`triple_counterpoint_guitar/5` additionally checks that both voices fit the
standard 24-fret guitar pitch range; it does not check fingering.
These are conservative initial profiles; the 3/4 florid style currently has
two matching triplet neighbors within eight measures and either a half-note
break or one quarter-to-quarter suspension, rather than the full range of
fifth-species rhythms and figures.
The repeat is tried at a different pitch level first. A suspension may not
resolve to an octave, and at a cantus change both voices may not skip in the
same direction. General 3/4 fourth species
and moving rhythmic cantus are not yet implemented.

Write one or two event-based voices with
`write_triple_musicxml(Voices, Filename, Layout)`, where `Voices` is a list
containing one or two lists of measures. For a generated counterpoint, use
`write_triple_counterpoint_xml(Cantus, Counterpoint, Position, Filename, Layout)`.
The writer declares 3/4, uses actual triplet timing and notation, and accepts
`single`, `guitar`, or `piano` layout. The writer supports matched ties between
ordinary notes; tied triplet notes are not yet supported. As with the other
guitar exporters, pitches sound an octave lower
than their internal representation.

To combine counterpoint solutions with the same isometric cantus, use
`write_triple_solutions_xml(Cantus, Solutions, Position, Filename, Layout)`.
Each section is labeled and has forward and backward repeat signs, so each
solution plays twice in an application that observes MusicXML repeats. Adjacent
sections meet at a backward/forward repeat boundary. For example:

```prolog
?- Line = [[c,0,4],[b,0,3],[c,0,4],[d,0,4],
           [c,0,4],[e,0,4],[d,0,4],[c,0,4]],
   findnsols(20, P, triple_counterpoint(major, Line, above, first, P), Solutions),
   length(Solutions, 20),
   write_triple_solutions_xml(Line, Solutions, above, 'twenty_counterpoints.xml', piano),
   forall(nth1(N, Solutions, Measures),
          (format('~nSolution ~d~n', [N]), maplist(writeln, Measures))).
```

To put different cantus/counterpoint pairs in one labeled, repeating score,
use `write_triple_counterpoint_pairs_xml(Pairs, Filename, Layout)`. Each item
is `pair(Label, Cantus, Counterpoint, Position)`, where Position is `above`
or `below`. `swipl -q -s examples/twenty_guitar_florid.pl` generates a
20-pair guitar comparison using the same C-major extreme specifications as
the earlier isometric examples. Three cantus lines are alternate solutions for
their specified extremes, selected to make florid generation practical.
Both voices are checked against the standard or drop-D pitch range indicated
in each label; simultaneous guitar fingering is not checked.

For examples to print and open in a score editor:

```bash
swipl -q -s examples/triple_meter_examples.pl
```

For 20 labeled florid examples with repeat signs, run
`swipl -q -s examples/triple_twenty_florid.pl`.

Or try a query in `swipl -q -l musicomp.pl`:

```prolog
?- Line = [[c,0,4],[b,0,3],[c,0,4],[d,0,4],
           [c,0,4],[e,0,4],[d,0,4],[c,0,4]],
   once(triple_diminution(major, [c,0,4], Line, triplets, Variation)),
   write_triple_musicxml([Variation], 'triple_diminution.xml', guitar),
   maplist(writeln, Variation).
```
