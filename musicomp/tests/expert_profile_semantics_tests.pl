:- begin_tests(expert_profile_semantics).
:- ensure_loaded('../expert/search.pl').
:- ensure_loaded('../expert/validate.pl').

% These fixtures document the implementation profile rather than asserting a
% universal contrapuntal doctrine. They exercise the engine and analyzer.
test(opening_and_final_distances, [forall(member(Position,[above,below]))]) :-
    expert_save_key(musicomp_forced_opening,Saved),
    setup_call_cleanup(expert_clear_key(musicomp_forced_opening),
        (findall(D,species_distance(start,Position,D),RawOpening), sort(RawOpening,Opening),
         findall(D,species_distance(end,Position,D),RawEnding), sort(RawEnding,Ending),
         once(expert_boundary_distances(opening,Position,ExpectedOpening)),
         once(expert_boundary_distances(ending,Position,ExpectedEnding)),
         sort(ExpectedOpening,Opening), sort(ExpectedEnding,Ending)),
        expert_restore_key(Saved)).

test(interior_candidate_distance_effective_limit) :-
    findall(D,(species_distance(middle,above,D),D=<16),Distances),
    Distances == [3,4,7,8,9,12,15,16],
    species_distance(middle,above,19),
    \+ species_candidate([c,0,4],[c,0,4],major,above,middle,[g,0,5]).

test(cadential_patterns_include_upper_fifth) :-
    Root=[c,0,4],
    second_cadence([d,0,4],[c,0,4],[b,0,4],[c,0,5],Root),
    second_cadence([b,0,3],[c,0,4],[d,0,4],[c,0,4],Root),
    second_cadence([d,0,4],[c,0,4],[f,0,4],[g,0,4],Root),
    once(species_distance(end,above,7)), \+ species_distance(end,below,7).

test(minor_raised_seventh_only_penultimate_exception) :-
    Root=[c,0,4], B=[b,0,4],
    once(species_scale_note(B,Root,minor,penultimate)),
    \+ species_scale_note(B,Root,minor,middle),
    once(species_scale_note(B,Root,harmonic_minor,middle)).

test(melodic_minor_turning_pitch_uses_approach) :-
    Root=[c,0,4],
    once(check_scale_direction(melodic_minor,Root,[[g,0,4],[a,0,4],[g,0,4]])),
    \+ check_scale_direction(melodic_minor,Root,[[b,-1,4],[a,0,4]]),
    once(check_scale_direction(melodic_minor,Root,[[b,-1,4],[a,-1,4]])).

test(minor_sixth_direction_and_recovery) :-
    C=[c,0,3], A=[c,0,4], B=[g,1,4],
    species_transition(C,C,A,B,none,leap(8)),
    \+ species_transition(C,C,B,A,none,_),
    species_transition(C,C,B,[g,0,4],leap(8),none),
    \+ species_transition(C,C,B,[a,1,4],leap(8),_).

test(extreme_endpoint_exception_uses_sounding_pitch) :-
    unique_extremes([[c,1,4],[d,0,4],[d,-1,4]]),
    \+ unique_extremes([[c,1,4],[d,-1,4],[d,0,4],[c,1,4]]).

test(step_count_includes_repetition_but_motion_rule_rejects_it) :-
    P=[[g,0,4],[g,0,4],[f,0,4],[e,0,4]], mostly_steps(P),
    expert_analyze([[c,0,3],[c,0,3],[c,0,3],[c,0,3]],P,above,R),
    once((member(F,R.findings),F.rule==melodic_interval,F.reason==repetition)),
    \+ (member(F,R.findings),F.rule==mostly_stepwise).

test(leading_tone_check_is_relative_to_tonic_not_scale_name) :-
    C=[[c,0,4],[b,0,3],[c,0,4]], P=[[c,0,5],[b,0,4],[c,0,5]],
    expert_analyze(minor,C,P,above,R),
    once((member(F,R.findings),F.rule==leading_tone_doubling,F.measures==[2])),
    \+ counterpoint_leading_tone_downbeats(C,first,P).

test(equal_previous_pitches_choose_at_or_above_overlap_branch) :-
    C1=[c,0,4], C2=[b,0,3], P1=[c,0,4], P2=[a,0,3],
    \+ species_transition(C1,C2,P1,P2,none,_),
    expert_analyze([C1,C2,C1],[P1,P2,[g,0,3]],below,R),
    once((member(F,R.findings),F.rule==voice_overlap,F.measures==[1,2],
          F.previous_side==at_or_above,F.counterpoint_overlaps==true)).

test(equal_extreme_pitch_is_hard_shared_measure_is_preference) :-
    C=[[c,0,4],[d,0,4],[e,0,4],[f,0,4]],
    P=[[g,0,4],[b,0,4],[c,0,5],[d,0,5]],
    counterpoint_extreme_relation(C,first,P,shared_measure),
    expert_analyze(major,C,P,above,R),
    once((member(F,R.findings),F.rule==shared_extreme_measure,F.severity==preference)),
    \+ (member(F,R.findings),F.rule==shared_voice_extreme).

validation_fixture(
    [[c,0,4],[b,0,3],[c,0,4],[d,0,4],[c,0,4],[e,0,4],[d,0,4],[c,0,4]],
    [[c,0,4],[d,0,4],[e,0,4],[f,0,4],[e,0,4],[g,0,4],[b,0,4],[c,0,5]]).

test(validation_accepts_generator_profile) :-
    validation_fixture(C,P), expert_validate(major,C,P,above,V),
    V.sounding_pitch_result==accepted, V.exact_generator_result==accepted,
    V.counterpoint_spelling==canonical, V.analysis.coverage==partial.

test(validation_rejects_profile_violation) :-
    validation_fixture(C,P), nth1(3,P,_,Rest), nth1(3,Bad,[c,0,4],Rest),
    expert_validate(major,C,Bad,above,V),
    V.sounding_pitch_result==rejected, V.exact_generator_result==rejected,
    once((member(F,V.analysis.findings),F.rule==interior_unison)).

test(validation_distinguishes_enharmonic_spelling) :-
    validation_fixture(C,P), nth1(3,P,_,Rest), nth1(3,Flat,[f,-1,4],Rest),
    expert_validate(major,C,Flat,above,V),
    V.sounding_pitch_result==accepted, V.exact_generator_result==rejected,
    V.counterpoint_spelling==noncanonical.

test(validation_ignores_and_restores_search_state) :-
    validation_fixture(C,P), getrand(Before),
    setup_call_cleanup(nb_setval(musicomp_forced_opening,7),
        ( expert_validate(major,C,P,above,V), V.exact_generator_result==accepted,
          nb_getval(musicomp_forced_opening,7), getrand(After), Before==After ),
        nb_delete(musicomp_forced_opening)).

:- end_tests(expert_profile_semantics).
