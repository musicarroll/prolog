:- begin_tests(minor_scales).
:- ensure_loaded('../musicomp.pl').

test(harmonic_minor_pitch_classes) :-
    scale_degrees(harmonic_minor,[0,2,3,5,7,8,11]),
    in_scale([b,0,4],[c,0,4],harmonic_minor),
    \+ in_scale([b,-1,4],[c,0,4],harmonic_minor).

test(melodic_minor_spells_altered_degrees, [nondet]) :-
    isometric_scale_spelling([c,0,4],melodic_minor,[g,1,4],[a,-1,4]),
    isometric_scale_spelling([c,0,4],melodic_minor,[a,0,4],[a,0,4]),
    isometric_scale_spelling([c,0,4],melodic_minor,[a,1,4],[b,-1,4]),
    isometric_scale_spelling([c,0,4],melodic_minor,[b,0,4],[b,0,4]).

test(classical_melodic_minor_directions, [nondet]) :-
    L=[[c,0,4],[d,0,4],[e,-1,4],[f,0,4],[g,0,4],[a,0,4],[b,0,4],[c,0,5],
       [b,-1,4],[a,-1,4],[g,0,4],[f,0,4],[e,-1,4],[d,0,4],[c,0,4]],
    maplist(diminution_in_scale([c,0,4],melodic_minor),L),
    check_scale_direction(melodic_minor,[c,0,4],L).

test(melodic_minor_rejects_flat_six_ascending, [fail]) :-
    check_scale_direction(melodic_minor,[c,0,4],[[g,0,4],[a,-1,4]]).
test(melodic_minor_rejects_raised_seven_descending, [fail]) :-
    check_scale_direction(melodic_minor,[c,0,4],[[c,0,5],[b,0,4]]).
test(melodic_minor_turning_note_uses_approach, [nondet]) :-
    check_scale_direction(melodic_minor,[c,0,4],[[g,0,4],[a,0,4],[g,0,4]]).

test(isometric_examples, [forall(member(Scale,[harmonic_minor,melodic_minor])),nondet]) :-
    once(isometric_phrase_extreme(Scale,[c,0,4],up,[e,-1,4],6,Line)),
    check_scale_direction(Scale,[c,0,4],Line).

test(melodic_minor_ordinary_isometric_search, [nondet]) :-
    once(isometric_phrase(melodic_minor,[c,0,4],Line)),
    check_scale_direction(melodic_minor,[c,0,4],Line).

test(melodic_minor_peak_retains_raised_sixth, [nondet]) :-
    once(isometric_phrase_extreme(melodic_minor,[c,0,4],up,[a,0,4],6,Line)),
    nth1(6,Line,[a,0,4]), check_scale_direction(melodic_minor,[c,0,4],Line).

test(first_species_support, [forall(member(Scale,[harmonic_minor,melodic_minor])),nondet]) :-
    C=[[c,0,4],[d,0,4],[c,0,4],[f,0,3],[g,0,3],[e,-1,4],[d,0,4],[c,0,4]],
    once(first_species_base(Scale,C,above,P)), check_scale_direction(Scale,[c,0,4],P).

test(triple_counterpoint_support, [forall(member(Scale,[harmonic_minor,melodic_minor])),nondet]) :-
    C=[[c,0,4],[d,0,4],[c,0,4],[f,0,3],[g,0,3],[e,-1,4],[d,0,4],[c,0,4]],
    once(triple_counterpoint(Scale,C,above,first,Measures)),
    diminution_attacks(Measures,Notes), check_scale_direction(Scale,[c,0,4],Notes).

test(rhythmic_cantus_rejects_wrong_direction, [fail]) :-
    C=[[note([c,0,4],whole,none)],
       [note([g,0,4],half,none),note([a,-1,4],half,none)],
       [note([d,0,4],whole,none)],[note([c,0,4],whole,none)]],
    rhythmic_cantus_input(melodic_minor,C,_).

:- end_tests(minor_scales).
