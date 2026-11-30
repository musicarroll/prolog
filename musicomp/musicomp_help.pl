:- module(musicomp_help, [musicomp_help/0, musicomp_help/1, musicomp_predicate/4]).
:- use_module(library(error)).

% The index is data as well as terminal help; descriptions are plain text.
% musicomp_predicate(?Indicator, ?Category, ?Signature, ?Description).
musicomp_predicate(isometric_phrase/3, melody,
    'isometric_phrase(+Scale, +Root, -Phrase)',
    'Generate an 8–12 note isometric line. Scale is major, minor (natural minor), or dorian; Root is [Name,Accidental,Octave]. Backtrack for alternatives.').
musicomp_predicate(isometric_phrase/4, melody,
    'isometric_phrase(+Scale, +Root, -Phrase, -History)',
    'Generate an isometric line and add it to the current thread’s shared history. History persists across queries and backtracking. Use reset_generated_phrases/0 to clear it.').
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
    'Generate a rhythmic variation preserving each original pitch as a measure anchor. Scale is major, minor, or dorian; Mode is halves, quarters, neighbors, syncopated, or mixed. Measures contain note(Pitch,Duration,Tie) events. Backtrack for alternatives; some inputs have no solution. See README for peak, rhythm, and repetition rules.').
musicomp_predicate(first_species/4, counterpoint,
    'first_species(+Scale, +Cantus, +Position, -Counterpoint)',
    'Generate one-against-one counterpoint. Scale is major or natural minor; Position is above or below. Backtrack for alternatives. first_species/3 defaults to above.').
musicomp_predicate(second_species/4, counterpoint,
    'second_species(+Scale, +Cantus, +Position, -Counterpoint)',
    'Generate two-against-one counterpoint with a whole-note ending. Scale is major or minor; Position is above or below. second_species/3 defaults to above.').
musicomp_predicate(third_species/4, counterpoint,
    'third_species(+Scale, +Cantus, +Position, -Counterpoint)',
    'Generate four-against-one counterpoint with a whole-note ending. Scale is major or minor; Position is above or below. third_species/3 defaults to above.').
musicomp_predicate(fourth_species/4, counterpoint,
    'fourth_species(+Scale, +Cantus, +Position, -Measures)',
    'Generate syncopated counterpoint as measures with rests and ties. Scale is major or minor; Position is above or below. fourth_species/3 defaults to above.').
musicomp_predicate(fifth_species/4, counterpoint,
    'fifth_species(+Scale, +Cantus, +Position, -Measures)',
    'Generate a limited florid line with suspensions, breaks, passing and neighbor figures, and a narrow descending nota cambiata. Scale is major or minor; Position is above or below. fifth_species/3 defaults to above.').
musicomp_predicate(fifth_species_guitar/4, counterpoint,
    'fifth_species_guitar(+Scale, +Cantus, +Position, -Measures)',
    'Generate fifth species with both voices in the range of a standard 24-fret guitar: sounding E2 through E6. Pitches are specified internally one octave higher for guitar MusicXML. This range check does not guarantee playable fingering.').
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
