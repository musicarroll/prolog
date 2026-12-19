:- begin_tests(expert_analyzer).
:- ensure_loaded('../expert/explain.pl').

finding(Report,Rule,Finding) :-
    get_dict(findings,Report,Findings), member(Finding,Findings), get_dict(rule,Finding,Rule).

% Hand-checked fixtures target individual rules; they are not asserted to
% satisfy every unimplemented first-species rule.
test(catalog_contains_twenty_two_entries) :-
    findall(Id,expert_rule(Id,_,_,_),Ids), length(Ids,22).
test(parallel_fifths_locations, [nondet]) :-
    expert_analyze([[c,0,4],[d,0,4],[c,0,4]],
                   [[g,0,4],[a,0,4],[g,0,4]],above,R),
    finding(R,parallel_perfect,F), F.measures == [1,2], F.interval_class =:= 7,
    F.cantus == [[c,0,4],[d,0,4]].
test(parallel_octaves_below, [nondet]) :-
    expert_analyze([[c,0,5],[d,0,5],[c,0,5]],
                   [[c,0,4],[d,0,4],[c,0,4]],below,R),
    finding(R,parallel_perfect,F), F.measures == [1,2], F.interval_class =:= 0.
test(crossing_above_and_below) :-
    C=[[c,0,4],[d,0,4],[c,0,4]],
    expert_analyze(C,[[e,0,4],[c,0,4],[e,0,4]],above,R1),
    once((finding(R1,voice_crossing,F1), F1.measures == [2])),
    expert_analyze(C,[[a,0,3],[e,0,4],[a,0,3]],below,R2),
    once((finding(R2,voice_crossing,F2), F2.measures == [2])).
test(enharmonic_unison_only_in_interior) :-
    expert_analyze([[c,0,4],[d,-1,4],[c,0,4]],
                   [[c,0,4],[c,1,4],[c,0,4]],above,R),
    findall(M,(finding(R,interior_unison,F),M=F.measures),Ms), Ms == [[2]].
test(contrary_motion_both_positions) :-
    C=[[c,0,4],[d,0,4],[c,0,4]],
    expert_analyze(C,[[g,0,4],[f,0,4],[g,0,4]],above,R1),
    once((finding(R1,contrary_motion,F1),F1.measures == [1,2])),
    expert_analyze(C,[[e,0,3],[d,0,3],[e,0,3]],below,R2),
    once((finding(R2,contrary_motion,F2),F2.measures == [1,2])).
test(imperfect_run_matches_existing_penalty) :-
    C=[[c,0,4],[d,0,4],[e,0,4],[f,0,4],[g,0,4]],
    P=[[e,0,4],[f,0,4],[g,0,4],[a,0,4],[b,0,4]],
    expert_analyze(C,P,above,R),
    findall(F,finding(R,parallel_imperfect_run,F),Findings), length(Findings,2),
    voice_preference_penalty(parallel_imperfects,C,first,P,Penalty), Penalty =:= 2.
test(thirds_and_sixths_do_not_form_same_run) :-
    C=[[c,0,4],[d,0,4],[e,0,4],[f,0,4]],
    P=[[e,0,4],[f,0,4],[c,0,5],[d,0,5]],
    expert_analyze(C,P,above,R), \+ finding(R,parallel_imperfect_run,_).
test(similar_motion_into_perfect_is_not_mislabeled_parallel) :-
    C=[[c,0,4],[d,0,4],[c,0,4]],
    P=[[e,0,4],[a,0,4],[g,0,4]], expert_analyze(C,P,above,R),
    \+ (finding(R,parallel_perfect,F),F.measures==[1,2]),
    memberchk(direct_perfect,R.evaluated_rules),
    once((finding(R,direct_perfect,Direct),Direct.measures==[1,2])).
test(repeated_perfect_is_not_described_as_moving_parallel) :-
    C=[[c,0,4],[c,0,4],[d,0,4]], P=[[g,0,4],[g,0,4],[a,0,4]],
    expert_analyze(C,P,above,R),
    \+ (finding(R,parallel_perfect,F),F.measures==[1,2]),
    once((finding(R,parallel_perfect,F),F.measures==[2,3])).
test(direct_perfects_reported_without_duplicate_parallel) :-
    C=[[c,0,4],[d,0,4],[c,0,4]], P=[[e,0,4],[a,0,4],[g,0,4]],
    \+ species_transition([c,0,4],[d,0,4],[e,0,4],[a,0,4],none,_),
    expert_analyze(C,P,above,R),
    once((finding(R,direct_perfect,F),F.measures==[1,2],F.interval_class=:=7)),
    \+ (finding(R,parallel_perfect,F),F.measures==[1,2]).

test(contrary_approach_to_perfect_is_allowed) :-
    C=[[c,0,4],[d,0,4],[c,0,4]], P=[[b,0,4],[a,0,4],[g,0,4]],
    species_transition([c,0,4],[d,0,4],[b,0,4],[a,0,4],none,_),
    expert_analyze(C,P,above,R),
    \+ (finding(R,direct_perfect,F),F.measures==[1,2]),
    \+ (finding(R,parallel_perfect,F),F.measures==[1,2]).

test(overlap_above_without_crossing) :-
    C=[[c,0,4],[f,0,4],[e,0,4]], P=[[e,0,4],[g,0,4],[a,0,4]],
    \+ species_transition([c,0,4],[f,0,4],[e,0,4],[g,0,4],none,_),
    expert_analyze(C,P,above,R),
    once((finding(R,voice_overlap,F),F.measures==[1,2],
          F.cantus_overlaps==true,F.counterpoint_overlaps==false)),
    \+ finding(R,voice_crossing,_).

test(overlap_below_without_crossing) :-
    C=[[g,0,4],[c,0,4],[d,0,4]], P=[[e,0,4],[a,0,3],[b,0,3]],
    \+ species_transition([g,0,4],[c,0,4],[e,0,4],[a,0,3],none,_),
    expert_analyze(C,P,below,R),
    once((finding(R,voice_overlap,F),F.measures==[1,2],F.previous_side==below,
          F.cantus_overlaps==true,F.counterpoint_overlaps==false)),
    \+ finding(R,voice_crossing,_).

test(both_overlaps_reported_once) :-
    C=[[c,0,4],[f,0,4],[e,0,4]], P=[[e,0,4],[b,0,3],[a,0,3]],
    expert_analyze(C,P,above,R),
    findall(F,(finding(R,voice_overlap,F),F.measures==[1,2]),[F]),
    F.cantus_overlaps==true,F.counterpoint_overlaps==true,
    expert_explain_finding(F,Text),sub_atom(Text,_,_,_,'both voices'), !.

test(previous_unison_uses_existing_transition_branch) :-
    C=[[c,0,4],[b,0,3],[c,0,4]], P=[[c,0,4],[a,0,3],[g,0,3]],
    \+ species_transition([c,0,4],[b,0,3],[c,0,4],[a,0,3],none,_),
    expert_analyze(C,P,below,R),
    once((finding(R,voice_overlap,F),F.measures==[1,2],
          F.previous_side==at_or_above,F.counterpoint_overlaps==true)).

% A small exhaustive check: every transition accepted by the engine must be
% free of the analyzer's direct/parallel perfect and overlap violations.
test(accepted_engine_transitions_are_not_reported_as_violations) :-
    Notes=[[c,0,4],[d,0,4],[e,0,4],[f,0,4],[g,0,4]],
    forall((member(C1,Notes),member(C2,Notes),member(P1,Notes),member(P2,Notes),
            species_transition(C1,C2,P1,P2,none,_)),
        (expert_analyze([C1,C2,C1],[P1,P2,P1],above,R),
         \+ (member(F,R.findings),memberchk(F.rule,[parallel_perfect,direct_perfect,voice_overlap]),
             F.measures==[1,2]))).

test(direct_perfect_substitution_is_explained) :-
    C=[[c,0,4],[d,0,4],[c,0,4]], P=[[e,0,4],[f,0,4],[g,0,4]],
    expert_evaluate_replacement(C,P,above,2,[a,0,4],R),
    member(E,R.explanations), E.finding.rule==direct_perfect,
    E.finding.measures==[1,2], sub_atom(E.text,_,_,_,'similar motion'), !.

test(vertical_consonance_matches_sounding_pitch_classes) :-
    C=[[c,0,4],[c,0,4],[c,0,4]],
    forall(between(0,12,D),
        (V is 48+D, PC is V mod 12, Oct is V div 12,
         canonical_pitch_class(PC,Name,Acc), Note=[Name,Acc,Oct],
         expert_analyze(C,[[c,0,4],Note,[c,0,4]],above,R),
         Class is D mod 12,
         (memberchk(Class,[0,3,4,7,8,9]) ->
            \+ (finding(R,vertical_consonance,F),F.measures==[2])
         ; once((finding(R,vertical_consonance,F),F.measures==[2],
                 F.interval_semitones=:=D))))).

test(boundary_rules_and_final_fifth_by_position) :-
    C=[[c,0,4],[d,0,4],[c,0,4]],
    expert_analyze(C,[[e,0,4],[f,0,4],[g,0,4]],above,Above),
    once((finding(Above,boundary_interval,Opening),Opening.place==opening,Opening.measures==[1])),
    \+ (finding(Above,boundary_interval,Ending),Ending.place==ending),
    expert_analyze(C,[[c,0,4],[b,0,3],[f,0,3]],below,Below),
    once((finding(Below,boundary_interval,LowerEnding),LowerEnding.place==ending,
          LowerEnding.interval_semitones=:=7,LowerEnding.allowed==[0,12])).

test(tonic_unison_cadence_matches_engine) :-
    C=[[c,0,4],[d,0,4],[c,0,4]], P=[[c,0,5],[b,0,4],[c,0,5]],
    second_cadence([d,0,4],[c,0,4],[b,0,4],[c,0,5],[c,0,4]),
    expert_analyze(C,P,above,R),
    \+ finding(R,cantus_cadence,_), \+ finding(R,cadential_approach,_).

test(upper_final_fifth_cadence_matches_engine) :-
    C=[[c,0,4],[d,0,4],[c,0,4]], P=[[c,0,5],[f,0,4],[g,0,4]],
    second_cadence([d,0,4],[c,0,4],[f,0,4],[g,0,4],[c,0,4]),
    expert_analyze(C,P,above,R), \+ finding(R,cadential_approach,_),
    \+ (finding(R,boundary_interval,F),F.place==ending).

test(lower_cadence_matches_engine) :-
    C=[[c,0,5],[b,0,4],[c,0,5]], P=[[c,0,4],[d,0,4],[c,0,4]],
    second_cadence([b,0,4],[c,0,5],[d,0,4],[c,0,4],[c,0,5]),
    expert_analyze(C,P,below,R),
    \+ finding(R,cantus_cadence,_), \+ finding(R,cadential_approach,_).

test(cantus_cadence_reports_endpoint_and_step_separately) :-
    C=[[c,0,4],[d,0,4],[g,0,4]], P=[[g,0,4],[f,0,4],[e,0,4]],
    expert_analyze(C,P,above,R), finding(R,cantus_cadence,F),
    F.tonic_match==false, F.stepwise==false, F.step_semitones=:=5,
    expert_explain_finding(F,Text),sub_atom(Text,_,_,_,'does not return'), !.

test(cadential_approach_reports_reasons) :-
    C=[[c,0,4],[d,0,4],[c,0,4]], P=[[g,0,4],[a,0,4],[e,0,4]],
    \+ second_cadence([d,0,4],[c,0,4],[a,0,4],[e,0,4],[c,0,4]),
    expert_analyze(C,P,above,R), finding(R,cadential_approach,F),
    F.measures==[2,3], F.counterpoint_step==false, F.contrary==false,
    F.degrees_match==false, F.degrees==[2,9,4],
    expert_explain_finding(F,Text),sub_atom(Text,_,_,_,'do not move in contrary'), !.

test(boundary_violation_detected_after_substitution) :-
    C=[[c,0,4],[d,0,4],[c,0,4]], P=[[c,0,5],[b,0,4],[c,0,5]],
    expert_evaluate_replacement(C,P,above,3,[e,0,4],Result),
    member(E,Result.explanations), E.finding.rule==boundary_interval,
    E.finding.measures==[3], sub_atom(E.text,_,_,_,'ending interval'), !.

% With stationary cantus far below, overlap and direct-perfect checks do not
% interfere; this compares all tested melodic intervals to the real engine.
test(melodic_intervals_match_existing_transition) :-
    Cantus=[c,0,3], First=[g,0,4], note_value(First,V),
    forall(between(-13,13,Delta),
        (Target is V+Delta, PC is Target mod 12, Oct is Target div 12,
         canonical_pitch_class(PC,Name,Acc), Next=[Name,Acc,Oct],
         expert_analyze([Cantus,Cantus,Cantus],[First,Next,First],above,R),
         (species_transition(Cantus,Cantus,First,Next,none,_) ->
             \+ (finding(R,melodic_interval,F),F.measures==[1,2])
         ; once((finding(R,melodic_interval,F),F.measures==[1,2],
                 F.motion_semitones=:=Delta))))).

test(melodic_repetition_uses_sounding_pitch) :-
    C=[[c,0,4],[d,0,4],[c,0,4]], P=[[c,1,5],[d,-1,5],[c,0,5]],
    expert_analyze(C,P,above,R),
    once((finding(R,melodic_interval,F),F.measures==[1,2],F.reason==repetition,
          expert_explain_finding(F,Text),sub_atom(Text,_,_,_,'repeats'))).

test(minor_sixth_only_upward) :-
    C=[[c,0,3],[c,0,3],[c,0,3]],
    expert_analyze(C,[[c,0,4],[g,1,4],[c,0,4]],above,R),
    \+ (finding(R,melodic_interval,F),F.measures==[1,2]),
    once((finding(R,melodic_interval,F),F.measures==[2,3],
          F.reason==descending_minor_sixth,F.motion_semitones=:= -8,
          expert_explain_finding(F,Text),sub_atom(Text,_,_,_,'only upward'))).

test(leap_recovery_matches_existing_transition) :-
    Cantus=[c,0,3], First=[g,0,4], Second=[c,0,5], note_value(Second,V),
    species_transition(Cantus,Cantus,First,Second,none,leap(5)),
    forall((between(-8,8,Delta),Abs is abs(Delta),
            memberchk(Abs,[1,2,3,4,5,7,8]), (Abs=:=8 -> Delta>0 ; true)),
        (Target is V+Delta, PC is Target mod 12, Oct is Target div 12,
         canonical_pitch_class(PC,Name,Acc), Third=[Name,Acc,Oct],
         expert_analyze([Cantus,Cantus,Cantus],[First,Second,Third],above,R),
         (species_transition(Cantus,Cantus,Second,Third,leap(5),_) ->
             \+ finding(R,leap_recovery,_)
         ; once((finding(R,leap_recovery,F),F.measures==[1,2,3],
                 F.leap_semitones=:=5,F.recovery_semitones=:=Delta))))).

test(leap_recovery_explanation_after_substitution) :-
    C=[[c,0,3],[c,0,3],[c,0,3]], P=[[g,0,4],[c,0,5],[b,0,4]],
    expert_evaluate_replacement(C,P,above,3,[d,0,5],R),
    \+ finding(R.before,leap_recovery,_),
    member(E,R.explanations), E.finding.rule==leap_recovery,
    E.finding.measures==[1,2,3],sub_atom(E.text,_,_,_,'not an opposite step'), !.

test(mostly_steps_requires_strict_majority) :-
    C=[[c,0,3],[c,0,3],[c,0,3],[c,0,3],[c,0,3]],
    P=[[c,0,4],[d,0,4],[f,0,4],[g,0,4],[b,0,4]],
    \+ mostly_steps(P), expert_analyze(C,P,above,R),
    finding(R,mostly_stepwise,F), F.step_count=:=2, F.interval_count=:=4,
    F.intervals_semitones==[2,3,2,4],
    expert_explain_finding(F,Text),sub_atom(Text,_,_,_,'more than half'), !.

test(mostly_steps_matches_existing_repetition_count) :-
    C=[[c,0,3],[c,0,3],[c,0,3],[c,0,3]],
    P=[[g,0,4],[g,0,4],[f,0,4],[e,0,4]],
    mostly_steps(P), expert_analyze(C,P,above,R),
    \+ finding(R,mostly_stepwise,_),
    once((finding(R,melodic_interval,F),F.reason==repetition)).

test(scale_unknown_is_explicit_and_backward_compatible) :-
    C=[[c,0,4],[d,0,4],[c,0,4]], P=[[e,0,4],[f,0,4],[e,0,4]],
    expert_analyze(C,P,above,R), R.scale==unknown,
    memberchk(scale_membership,R.not_evaluated),
    \+ memberchk(scale_membership,R.evaluated_rules),
    \+ finding(R,scale_membership,_).

test(scale_membership_enharmonic_pitch_and_minor_penultimate_exception) :-
    C=[[c,0,4],[d,0,4],[c,0,4]], P=[[c,0,5],[b,0,4],[c,0,5]],
    expert_analyze(minor,C,P,above,R),
    \+ (finding(R,scale_membership,F),F.voice==counterpoint),
    expert_analyze(minor,[[c,0,4],[b,0,3],[d,0,4],[c,0,4]],
                   [[c,0,5],[g,0,4],[b,0,4],[c,0,5]],above,R2),
    once((finding(R2,scale_membership,F),F.voice==cantus,F.measures==[2])).

test(scale_membership_uses_sound_not_spelling) :-
    C=[[c,0,4],[d,0,4],[c,0,4]], P=[[e,-1,4],[f,0,4],[d,1,4]],
    expert_analyze(minor,C,P,above,R), \+ finding(R,scale_membership,_).

test(scale_direction_checks_both_voices_and_explains) :-
    C=[[c,0,4],[g,0,4],[a,-1,4],[c,0,4]],
    P=[[c,0,5],[b,0,4],[a,-1,4],[c,0,5]],
    expert_analyze(melodic_minor,C,P,above,R),
    once((finding(R,scale_direction,F),F.voice==cantus,F.measures==[2,3],
          expert_explain_finding(F,Text),sub_atom(Text,_,_,_,'directional rule'))),
    once((finding(R,scale_direction,G),G.voice==counterpoint,G.measures==[1,2])).

test(scale_aware_replacement_reports_new_violation) :-
    C=[[c,0,4],[d,0,4],[c,0,4]], P=[[c,0,5],[b,0,4],[c,0,5]],
    expert_evaluate_replacement(major,C,P,above,2,[b,-1,4],R),
    \+ finding(R.before,scale_membership,_),
    once((finding(R.after,scale_membership,F),F.voice==counterpoint,F.measures==[2])),
    member(E,R.explanations), E.finding.rule==scale_membership,
    sub_atom(E.text,_,_,_,'Bb4'), !.

test(voice_spacing_tenth_limit) :-
    C=[[c,0,4],[c,0,4],[c,0,4]], P=[[e,0,5],[f,0,5],[e,0,5]],
    expert_analyze(C,P,above,R),
    findall(I,(finding(R,voice_spacing,F),F.measures=[I]),[2]),
    once((finding(R,voice_spacing,F),F.interval_semitones=:=17)).

test(melodic_range_uses_sounding_pitch) :-
    C=[[c,0,4],[c,0,4],[c,0,4]], P=[[c,0,4],[f,0,5],[c,0,4]],
    expert_analyze(C,P,above,R), finding(R,melodic_range,F),
    F.interval_semitones=:=17, F.limit=:=16, !.

test(extremes_allow_equal_endpoints_but_not_interior) :-
    C=[[c,0,3],[d,0,3],[e,0,3],[f,0,3]],
    expert_analyze(C,[[g,0,4],[a,0,4],[b,0,4],[g,0,4]],above,Good),
    \+ (finding(Good,melodic_extreme,F),F.kind==low),
    expert_analyze(C,[[g,0,4],[g,0,4],[b,0,4],[g,0,4]],above,Bad),
    once((finding(Bad,melodic_extreme,F),F.kind==low,F.measures==[1,2,4])).

test(shared_voice_high_detected_at_different_measures) :-
    C=[[c,0,4],[g,0,4],[d,0,4]], P=[[g,0,4],[e,0,4],[f,0,4]],
    expert_analyze(C,P,above,R),
    once((finding(R,shared_voice_extreme,F),F.kind==high,
          F.cantus_measures==[2],F.counterpoint_measures==[1],
          expert_explain_finding(F,Text),sub_atom(Text,_,_,_,'G4'))).

test(shared_voice_extreme_uses_enharmonic_sounding_pitch) :-
    C=[[d,-1,4],[d,0,4],[e,0,4]], P=[[g,0,4],[c,1,4],[f,0,4]],
    expert_analyze(C,P,above,R),
    once((finding(R,shared_voice_extreme,F),F.kind==low,
          F.cantus_measures==[1],F.counterpoint_measures==[2],
          expert_explain_finding(F,Text),sub_atom(Text,_,_,_,'Db4'),
          sub_atom(Text,_,_,_,'C#4'))).

test(leading_tone_doubling_follows_tonic_semitone) :-
    C=[[c,0,4],[b,0,3],[c,0,4]], P=[[g,0,4],[b,0,4],[c,0,5]],
    expert_analyze(minor,C,P,above,R),
    once((finding(R,leading_tone_doubling,F),F.measures==[2],
          expert_explain_finding(F,Text),sub_atom(Text,_,_,_,'semitone below'))).

test(scale_unknown_replacement_and_invalid_scale) :-
    C=[[c,0,4],[d,0,4],[c,0,4]], P=[[c,0,5],[b,0,4],[c,0,5]],
    expert_evaluate_replacement(C,P,above,2,[b,-1,4],R),
    memberchk(scale_membership,R.after.not_evaluated),
    \+ finding(R.after,scale_membership,_).

test(invalid_explicit_scale, [throws(error(type_error(oneof(_),dorian),_))]) :-
    expert_analyze(dorian,[[c,0,4],[d,0,4],[c,0,4]],
                   [[e,0,4],[f,0,4],[e,0,4]],above,_).

test(range_matches_existing_engine_at_boundary) :-
    C=[[c,0,3],[c,0,3],[c,0,3]],
    Good=[[c,0,4],[e,0,5],[c,0,4]], Bad=[[c,0,4],[f,0,5],[c,0,4]],
    range_within(Good), \+ range_within(Bad),
    expert_analyze(C,Good,above,R1), \+ finding(R1,melodic_range,_),
    expert_analyze(C,Bad,above,R2), once(finding(R2,melodic_range,_)).

test(unique_extreme_matches_engine_on_endpoints_and_interior) :-
    C=[[c,0,3],[c,0,3],[c,0,3],[c,0,3]],
    Good=[[g,0,4],[a,0,4],[b,0,4],[g,0,4]],
    Bad=[[g,0,4],[g,0,4],[b,0,4],[g,0,4]],
    unique_extremes(Good), \+ unique_extremes(Bad),
    expert_analyze(C,Good,above,R1), \+ finding(R1,melodic_extreme,_),
    expert_analyze(C,Bad,above,R2), once(finding(R2,melodic_extreme,_)).

test(spacing_agrees_with_engine) :-
    C=[c,0,4], Good=[e,0,5], Bad=[f,0,5],
    counterpoint_static_bar_span(C,[Good]), \+ counterpoint_static_bar_span(C,[Bad]),
    expert_analyze([C,C,C],[Good,Bad,Good],above,R),
    findall(I,(finding(R,voice_spacing,F),F.measures=[I]),[2]).

test(leading_tone_check_agrees_with_engine) :-
    Root=[c,0,4], Cantus=[b,0,3], Doubled=[b,0,4], Other=[d,0,4],
    \+ counterpoint_leading_tone_bar(Root,Cantus,[Doubled]),
    counterpoint_leading_tone_bar(Root,Cantus,[Other]),
    expert_analyze([Root,Cantus,Root],[Other,Doubled,Other],above,R),
    once((finding(R,leading_tone_doubling,F),F.measures==[2])).

test(shared_extreme_measure_matches_engine_preference) :-
    C=[[c,0,4],[d,0,4],[e,0,4],[f,0,4]],
    P=[[g,0,4],[b,0,4],[c,0,5],[d,0,5]],
    counterpoint_extreme_relation(C,first,P,shared_measure),
    expert_analyze(major,C,P,above,R),
    once((finding(R,shared_extreme_measure,Low),Low.kind==low,Low.measures==[1])),
    once((finding(R,shared_extreme_measure,High),High.kind==high,High.measures==[4],
          expert_explain_finding(High,Text),sub_atom(Text,_,_,_,'permits this alternative'))).

test(separate_extreme_measures_have_no_preference_finding) :-
    C=[[c,0,4],[d,0,4],[e,0,4],[f,0,4]],
    P=[[a,0,4],[c,0,5],[g,0,4],[b,0,4]],
    counterpoint_extreme_relation(C,first,P,separate),
    expert_analyze(major,C,P,above,R), \+ finding(R,shared_extreme_measure,_).

test(shared_extreme_pitch_is_hard_not_measure_preference) :-
    C=[[c,0,4],[d,0,4],[c,0,4]], P=[[c,0,4],[g,0,4],[c,0,4]],
    \+ counterpoint_extreme_relation(C,first,P,_),
    expert_analyze(major,C,P,above,R), finding(R,shared_voice_extreme,_),
    \+ finding(R,shared_extreme_measure,_), !.

test(invalid_position, [throws(error(type_error(oneof([above,below]),sideways),_))]) :-
    expert_analyze([[c,0,4],[d,0,4],[c,0,4]],
                   [[g,0,4],[f,0,4],[g,0,4]],sideways,_).
test(mismatched_lengths, [throws(error(domain_error(equal_length_first_species_lines,_),_))]) :-
    expert_analyze([[c,0,4],[d,0,4],[c,0,4]],[[g,0,4]],above,_).
test(uninstantiated_note, [throws(error(instantiation_error,_))]) :-
    expert_analyze([[c,0,4],[d,0,4],[c,0,4]],[[g,0,4],_,[g,0,4]],above,_).
test(invalid_note, [throws(error(domain_error(piano_note,_),_))]) :-
    expert_analyze([[c,0,4],[d,0,4],[c,0,4]],
                   [[g,0,4],[z,0,4],[g,0,4]],above,_).
test(generated_line_has_no_catalogued_hard_violations, [nondet]) :-
    C=[[c,0,4],[d,0,4],[c,0,4],[f,0,3],[g,0,3],[e,-1,4],[d,0,4],[c,0,4]],
    once(first_species_base(melodic_minor,C,above,P)), expert_analyze(C,P,above,R),
    \+ (member(F,R.findings), F.severity == hard, F.status == violation),
    R.coverage == partial.

test(imperfect_penalties_agree_across_small_exhaustive_fixture) :-
    C=[[c,0,4],[d,0,4],[d,0,4],[e,0,4],[f,0,4]],
    Choices=[[e,0,4],[f,0,4],[g,0,4]],
    forall((length(P,5),maplist(expert_test_choice(Choices),P)),
        (voice_preference_penalty(parallel_imperfects,C,first,P,Expected),
         expert_analyze(C,P,above,R),
         findall(F,finding(R,parallel_imperfect_run,F),Fs),
         length(Fs,Expected))).
expert_test_choice(Choices,Choice) :- member(Choice,Choices).

test(repeated_sonority_does_not_break_existing_run) :-
    C=[[c,0,4],[d,0,4],[d,0,4],[e,0,4],[f,0,4]],
    P=[[e,0,4],[f,0,4],[f,0,4],[g,0,4],[a,0,4]],
    voice_preference_penalty(parallel_imperfects,C,first,P,Penalty), Penalty=:=1,
    expert_analyze(C,P,above,R),
    findall(F,finding(R,parallel_imperfect_run,F),[Run]),
    Run.measures == [1,2,4,5], Run.penalty =:= Penalty,
    Run.cantus == [[c,0,4],[d,0,4],[e,0,4],[f,0,4]].

test(substitution_reports_both_adjacent_transitions) :-
    C=[[c,0,4],[d,0,4],[c,0,4]], P=[[g,0,4],[f,0,4],[g,0,4]],
    expert_evaluate_replacement(C,P,above,2,[a,0,4],R),
    R.coverage==partial, R.original==[f,0,4], R.replacement==[a,0,4],
    R.counterpoint==[[g,0,4],[a,0,4],[g,0,4]],
    findall(M,(finding(R.after,parallel_perfect,F),M=F.measures),[[1,2],[2,3]]),
    \+ finding(R.before,parallel_perfect,_),
    R.after.not_evaluated=[_|_],
    member(Explanation,R.explanations), Explanation.finding.rule==parallel_perfect,
    sub_atom(Explanation.text,_,_,_,'C4–G4 followed by D4–A4'), !.

test(substitution_detects_global_run_change) :-
    C=[[c,0,4],[d,0,4],[e,0,4],[f,0,4],[g,0,4]],
    P=[[e,0,4],[f,0,4],[g,0,4],[a,0,4],[c,0,5]],
    expert_evaluate_replacement(C,P,above,5,[b,0,4],R),
    findall(F,finding(R.before,parallel_imperfect_run,F),Before), length(Before,1),
    findall(F,finding(R.after,parallel_imperfect_run,F),After), length(After,2).

test(explanation_uses_actual_flat_spelling) :-
    C=[[c,0,4],[d,-1,4],[c,0,4]], P=[[g,0,4],[c,1,4],[g,0,4]],
    expert_analyze(C,P,above,R), finding(R,interior_unison,F),
    expert_explain_finding(F,Text), sub_atom(Text,_,_,_,'Db4'),
    sub_atom(Text,_,_,_,'C#4'), !.

test(substitution_bad_measure, [throws(error(domain_error(counterpoint_measure,4),_))]) :-
    C=[[c,0,4],[d,0,4],[c,0,4]], P=[[g,0,4],[f,0,4],[g,0,4]],
    expert_evaluate_replacement(C,P,above,4,[a,0,4],_).
test(substitution_bad_note, [throws(error(domain_error(piano_note,_),_))]) :-
    C=[[c,0,4],[d,0,4],[c,0,4]], P=[[g,0,4],[f,0,4],[g,0,4]],
    expert_evaluate_replacement(C,P,above,2,[z,0,4],_).

test(no_findings_is_not_complete_validity) :-
    C=[[c,0,4],[d,0,4],[c,0,4]], P=[[e,0,4],[f,0,4],[e,0,4]],
    expert_analyze(C,P,above,R), R.coverage==partial,
    memberchk(contour_preference,R.not_evaluated), memberchk(scale_membership,R.not_evaluated).

:- end_tests(expert_analyzer).
