:- module(musicomp_help, [musicomp_help/0, musicomp_help/1, musicomp_predicate/4]).
:- use_module(library(error)).

% The index is data as well as terminal help; descriptions are plain text.
% musicomp_predicate(?Indicator, ?Category, ?Signature, ?Description).
musicomp_predicate(isometric_phrase/3, melody,
    'isometric_phrase(+Scale, +Root, -Phrase)',
    'Generate an 8–12 note isometric line. Scale is major, minor (natural minor), harmonic_minor, melodic_minor, or dorian; Root is [Name,Accidental,Octave]. Written augmented and diminished intervals, sevenths, downward minor sixths and all major sixths are excluded; upward minor sixths are permitted. Backtrack for alternatives.').
musicomp_predicate(isometric_phrase/4, melody,
    'isometric_phrase(+Scale, +Root, -Phrase, -History)',
    'Generate an isometric line and add it to the current thread’s shared history. History persists across queries and backtracking. Use reset_generated_phrases/0 to clear it.').
musicomp_predicate(isometric_phrase_extreme/6, melody,
    'isometric_phrase_extreme(+Scale, +Root, +Direction, +Extreme, +Measure, -Phrase)',
    'Generate an isometric line with a unique high point (Direction up) or low point (down), at the specified sounding pitch and one-based interior measure. Root and Extreme are note triples; generated notes use key-appropriate single-accidental spelling where possible. The line begins and ends at Root, has 8–12 measures and follows the usual melodic rules. Downward arcs require a unique low instead of a unique high.').
musicomp_predicate(isometric_phrase_guitar/3, melody,
    'isometric_phrase_guitar(+Scale, +Root, -Phrase)',
    'Generate a guitar-range isometric line, trying standard tuning before drop D. Internal pitches are an octave above sounding guitar pitches. The /4 form also returns standard or drop_d.').
musicomp_predicate(isometric_phrase_guitar/4, melody,
    'isometric_phrase_guitar(+Scale, +Root, -Phrase, ?Tuning)',
    'Generate a guitar-range line and report the tuning required: standard or drop_d. A drop_d result contains a pitch below the standard low E.').
musicomp_predicate(isometric_phrase_constrained_guitar/5, melody,
    'isometric_phrase_constrained_guitar(+Scale, +Root, +Second, +Penultimate, -Phrase)',
    'Generate a guitar-range isometric line with fixed second and penultimate notes, preferring standard tuning. The /6 form reports or selects the required tuning.').
musicomp_predicate(isometric_phrase_constrained_guitar/6, melody,
    'isometric_phrase_constrained_guitar(+Scale, +Root, +Second, +Penultimate, -Phrase, ?Tuning)',
    'Generate a fixed-second and penultimate guitar-range line, reporting the required standard or drop_d tuning.').
musicomp_predicate(isometric_phrase_extreme_guitar/6, melody,
    'isometric_phrase_extreme_guitar(+Scale, +Root, +Direction, +Extreme, +Measure, -Phrase)',
    'Generate a guitar-range isometric line with a fixed peak or trough, preferring standard tuning. The /7 form reports or selects the required tuning.').
musicomp_predicate(isometric_phrase_extreme_guitar/7, melody,
    'isometric_phrase_extreme_guitar(+Scale, +Root, +Direction, +Extreme, +Measure, -Phrase, ?Tuning)',
    'Generate a fixed-peak or fixed-trough line within the guitar range, reporting standard or drop_d. Standard results are returned first; drop_d results need a low D or E-flat.').
musicomp_predicate(isometric_phrase_constrained/5, melody,
    'isometric_phrase_constrained(+Scale, +Root, +Second, +Penultimate, -Phrase)',
    'Generate an isometric line with the second and penultimate notes fixed. Scale and note formats are the same as isometric_phrase/3.').
musicomp_predicate(isometric_phrase_constrained/6, melody,
    'isometric_phrase_constrained(+Scale, +Root, +Second, +Penultimate, -Phrase, -History)',
    'Generate a constrained isometric line and record it in the shared per-thread phrase history.').
musicomp_predicate(reset_generated_phrases/0, melody,
    'reset_generated_phrases',
    'Clear or initialize the current thread’s history for the history-aware isometric generators.').
musicomp_predicate(choosenisosols/5, melody,
    'choosenisosols(+Count, +CandidateLimit, +Scale, +Root, +Filename)',
    'Randomly select Count lines from the first CandidateLimit generated lines and write MusicXML. Fails without opening the file if too few candidates exist; otherwise overwrites it.').
musicomp_predicate(diminution/5, diminution,
    'diminution(+Scale, +Root, +Phrase, +Mode, -Measures)',
    'Generate a rhythmic variation preserving each original pitch as a measure anchor. Scale is major, minor, harmonic_minor, melodic_minor, or dorian; Mode is halves, quarters, neighbors, syncopated, or mixed. Measures contain note(Pitch,Duration,Tie) events. Backtrack for alternatives; some inputs have no solution. See README for peak, rhythm, and repetition rules.').
musicomp_predicate(triple_isometric/2, melody,
    'triple_isometric(+Line, -Measures)',
    'Place each pitch in a 3/4 measure as a dotted half note.').
musicomp_predicate(triple_diminution/5, diminution,
    'triple_diminution(+Scale, +Root, +Line, +Mode, -Measures)',
    'Generate a 3/4 diminution with three quarters per bar, or triplets mode mixing quarter bars with at least one group of three eighth-note triplets. The highest sounding pitch occurs once; the measure of the isometric peak may rise above its anchor. The final note is a dotted half.').
musicomp_predicate(triple_counterpoint/5, counterpoint,
    'triple_counterpoint(+Scale, +Cantus, +Position, +Style, -Measures)',
    'Generate 3/4 counterpoint: first uses dotted halves, second uses pairs of dotted quarters, third uses three quarters, triplets adds an eighth-triplet neighbor, and florid repeats a triplet figure with a half-note break or prepared suspension. Florid suspensions do not resolve to octaves; simultaneous similar-motion skips are excluded. At a measure opening the cantus leading tone cannot be doubled at a unison or octave.').
musicomp_predicate(triple_counterpoint_guitar/5, counterpoint,
    'triple_counterpoint_guitar(+Scale, +Cantus, +Position, +Style, -Measures)',
    'Generate 3/4 counterpoint with both voices in the standard 24-fret guitar pitch range. Fingering is not checked.').
musicomp_predicate(voice_preference_penalty/5, counterpoint,
    'voice_preference_penalty(+Rule, +Cantus, +Species, +Counterpoint, -Penalty)',
    'Score a soft voice preference. Rules include recent_cantus_overlap, interior_unison, and parallel_imperfects; the last counts each third, sixth, or tenth beyond three consecutive parallel intervals. A positive score does not make a line invalid.').
musicomp_predicate(triple_parallel_penalty/3, counterpoint,
    'triple_parallel_penalty(+Cantus, +Measures, -Penalty)',
    'Count each additional parallel third, sixth, or tenth after the third consecutive interval in 3/4 event-based counterpoint.').
musicomp_predicate(write_triple_musicxml/3, export,
    'write_triple_musicxml(+Voices, +Filename, +Layout)',
    'Write one or two event-based voices in 3/4, including complete eighth-note triplets. Layout is single, guitar or piano. Voices is a list of measure lists.').
musicomp_predicate(write_triple_counterpoint_xml/5, export,
    'write_triple_counterpoint_xml(+Cantus, +Counterpoint, +Position, +Filename, +Layout)',
    'Write a dotted-half isometric cantus and generated 3/4 counterpoint.').
musicomp_predicate(write_triple_solutions_xml/5, export,
    'write_triple_solutions_xml(+Cantus, +Solutions, +Position, +Filename, +Layout)',
    'Write numbered 3/4 counterpoint solutions with the same dotted-half cantus. Each solution has forward and backward repeat signs for two plays. Position is above or below; Layout is piano, single, or guitar.').
musicomp_predicate(write_triple_counterpoint_pairs_xml/3, export,
    'write_triple_counterpoint_pairs_xml(+Pairs, +Filename, +Layout)',
    'Write labeled, independently repeated 3/4 counterpoint sections, each with its own cantus. Each item is pair(Label,Cantus,Counterpoint,Position), where Position is above or below. Layout is piano, single, or guitar.').
musicomp_predicate(write_triple_labeled_lines_xml/3, export,
    'write_triple_labeled_lines_xml(+LabeledLines, +Filename, +Layout)',
    'Write labeled isometric lines in 3/4, with a separate two-play repeat for each. LabeledLines contains line(Label, Pitches) terms; Layout is single, piano, or guitar.').
musicomp_predicate(first_species/4, counterpoint,
    'first_species(+Scale, +Cantus, +Position, -Counterpoint)',
    'Generate one-against-one counterpoint. Scale is major, minor, harmonic_minor, or melodic_minor; Position is above or below. Backtrack for alternatives. first_species/3 defaults to above.').
musicomp_predicate(second_species/4, counterpoint,
    'second_species(+Scale, +Cantus, +Position, -Counterpoint)',
    'Generate two-against-one counterpoint with a whole-note ending. Scale is major, minor, harmonic_minor, or melodic_minor; Position is above or below. second_species/3 defaults to above.').
musicomp_predicate(third_species/4, counterpoint,
    'third_species(+Scale, +Cantus, +Position, -Counterpoint)',
    'Generate four-against-one counterpoint with a whole-note ending. Scale is major, minor, harmonic_minor, or melodic_minor; Position is above or below. third_species/3 defaults to above.').
musicomp_predicate(fourth_species/4, counterpoint,
    'fourth_species(+Scale, +Cantus, +Position, -Measures)',
    'Generate syncopated counterpoint as measures with rests and ties. Scale is major, minor, harmonic_minor, or melodic_minor; Position is above or below. fourth_species/3 defaults to above.').
musicomp_predicate(fifth_species/4, counterpoint,
    'fifth_species(+Scale, +Cantus, +Position, -Measures)',
    'Generate a limited florid line with suspensions, breaks, passing and neighbor figures, and a narrow descending nota cambiata. Scale is major, minor, harmonic_minor, or melodic_minor; Position is above or below. fifth_species/3 defaults to above.').
musicomp_predicate(fifth_species_guitar/4, counterpoint,
    'fifth_species_guitar(+Scale, +Cantus, +Position, -Measures)',
    'Generate fifth species with both voices in the range of a standard 24-fret guitar: sounding E2 through E6. Pitches are specified internally one octave higher for guitar MusicXML. This range check does not guarantee playable fingering.').
musicomp_predicate(fifth_species_rhythmic/4, counterpoint,
    'fifth_species_rhythmic(+Scale, +CantusMeasures, +Position, -Counterpoint)',
    'Generate fifth species against an event-based cantus. Measures contain untied note(Pitch,Duration,none) events totaling a whole note, including dotted quarters. Weak-beat passing and neighbor dissonances require stepwise approach and resolution. Counterpoint may resolve by step during a cantus passing tone, including a beat-four tone resolving across the barline; neighboring dissonances require sustained counterpoint. The final two measures retain one cantus pitch each.').
musicomp_predicate(fifth_species_rhythmic_guitar/4, counterpoint,
    'fifth_species_rhythmic_guitar(+Scale, +CantusMeasures, +Position, -Counterpoint)',
    'Generate fifth species for a rhythmic cantus with both voices inside the standard 24-fret guitar pitch range. This does not check fingering.').
musicomp_predicate(fifth_species_in_range/6, counterpoint,
    'fifth_species_in_range(+Scale, +Cantus, +Position, +Low, +High, -Measures)',
    'Generate fifth species with both voices within the inclusive internal-pitch limits Low and High, each a note triple. Guitar MusicXML sounds one octave below internal pitches. Some ranges or cantus lines may have no solution.').
musicomp_predicate(species_with_contour/8, counterpoint,
    'species_with_contour(+Species, +Scale, +Cantus, +Position, +Bias, ?Curve, ?Target, -Counterpoint)',
    'Generate a species line with a contour preference. Species is first through fifth; Bias is between 0 and 1; Curve is up or down; Target is a one-based measure through the penultimate. Unbound Curve or Target is chosen by the search. A fallback may not meet the target. The /7 form omits Target.').
musicomp_predicate(write_musicxml/2, export,
    'write_musicxml(+Phrases, +Filename)',
    'Write a list of phrases to MusicXML, overwriting Filename. The /4 form also takes Title and Subtitle.').
musicomp_predicate(write_midi/3, export,
    'write_midi(+Phrase, +Filename, +Duration)',
    'Write a monophonic MIDI file, overwriting Filename. Duration is whole, half, or quarter; the /2 form defaults to whole.').
musicomp_predicate(write_counterpoint_xml/4, export,
    'write_counterpoint_xml(+Upper, +Lower, +Filename, +Layout)',
    'Write first-species voices to MusicXML. Layout is piano, single, or guitar. Upper and Lower must be supplied in pitch order. The /5 form adds Title. Existing files are overwritten.').
musicomp_predicate(write_event_counterpoint_xml/4, export,
    'write_event_counterpoint_xml(+Upper, +Lower, +Filename, +Layout)',
    'Write two independently rhythmic voices as MusicXML. Each measure must total a whole note. Notes and rests use eighth, quarter, half, dotted_half, or whole durations; adjacent note fragments may be tied. Layout is piano, single, or guitar. The writer validates structure, not musical rules, and overwrites existing files.').
musicomp_predicate(write_fifth_species_rhythmic_xml/5, export,
    'write_fifth_species_rhythmic_xml(+Cantus, +Counterpoint, +Position, +Filename, +Layout)',
    'Write a rhythmic cantus and fifth-species event measures to MusicXML. Position is above or below; layout is piano, single, or guitar. The writer validates event structure, not musical correctness.').
musicomp_predicate(write_counterpoint_midi/4, export,
    'write_counterpoint_midi(+Upper, +Lower, +Filename, +Duration)',
    'Write equal-length counterpoint voices to MIDI. Duration is whole, half, or quarter; the /3 form defaults to whole. Existing files are overwritten.').
musicomp_predicate(write_solutions_musicxml/6, export,
    'write_solutions_musicxml(+Cantus, +Species, +Position, +Solutions, +Filename, +Layout)',
    'Write labeled counterpoint solutions to one MusicXML score. Species is first through fifth; Position is above or below; Layout is piano, single, or guitar. The /7 form adds Title. Existing files are overwritten.').
musicomp_predicate(write_diminution_xml/3, export,
    'write_diminution_xml(+Measures, +Filename, +Layout)',
    'Write one diminution as MusicXML. Layout is single or guitar; the /4 form adds Title. Existing files are overwritten. Guitar notation sounds an octave below the internal pitches in MuseScore.').
musicomp_predicate(write_diminution_midi/2, export,
    'write_diminution_midi(+Measures, +Filename)',
    'Write one diminution as MIDI using its internal pitches and preserving ties. Existing files are overwritten.').
musicomp_predicate(write_diminution_solutions_xml/3, export,
    'write_diminution_solutions_xml(+Solutions, +Filename, +Layout)',
    'Write labeled diminution variations to one MusicXML score. Layout is single or guitar; the /4 form adds Title. An empty or invalid list fails before opening the file. Valid calls overwrite the file.').

% Print a short index; the structured facts can also be queried directly.
musicomp_help :-
    writeln('Musicomp predicate index (use musicomp_help(Name/Arity) for details):'),
    forall(musicomp_predicate(Indicator, Category, _, _),
           format('  ~w  [~w]~n', [Indicator, Category])),
    writeln('See README.md for examples, additional predicates, and musical rules.').

% Show the signature and usage for one indexed predicate.
musicomp_help(Indicator) :-
    must_be(nonvar, Indicator),
    ( musicomp_predicate(Indicator, Category, Signature, Description) ->
        format('~w  [~w]~n~w~n', [Signature, Category, Description])
    ; format('No Musicomp help for ~w. Use musicomp_help/0 for the index.~n', [Indicator]),
      fail ).
