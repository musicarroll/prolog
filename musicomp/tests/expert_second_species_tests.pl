:- begin_tests(expert_second_species).
:- ensure_loaded('../expert/second_species.pl').

cantus([[c,0,4],[d,0,4],[c,0,4]]).
valid([[c,0,5],[b,0,4],[a,0,4],[b,0,4],[c,0,5]]).
request(request{scale:major,position:above,cantus:[[c,0,4],[d,0,4],[c,0,4]],
    seed:42,candidate_limit:1,inference_limit:10000000,time_limit_seconds:5,
    weights:weights{contrary_motion:1,parallel_imperfect_run:10}}).

test(valid_passing_dissonance_and_complete_profile_check) :-
    cantus(C),valid(P),expert_second_validate(major,C,P,above,R,V),
    R.coverage==partial,R.findings==[],V.sounding_pitch_result==accepted,
    V.exact_generator_result==accepted.

test(rejects_nonpassing_weak_dissonance) :-
    cantus(C),P=[[c,0,5],[d,0,5],[a,0,4],[b,0,4],[c,0,5]],
    expert_second_analyze(major,C,P,above,R),
    once((member(F,R.findings),F.rule==weak_dissonance,F.measures==[1],F.beat==2)),
    expert_second_explanation(F,E),string(E.text).

test(reports_parallel_downbeat_octaves) :-
    cantus(C),P=[[c,0,5],[b,0,4],[d,0,5],[b,0,4],[c,0,5]],
    expert_second_analyze(major,C,P,above,R),
    once((member(F,R.findings),F.rule==downbeat_perfect,F.measures==[1,2])).

test(similar_downbeats_with_contrary_actual_approach_are_allowed) :-
    C=[[c,0,4],[b,0,3],[c,0,4],[d,0,4],[c,0,4],[e,0,4],[d,0,4],[c,0,4]],
    P=[[c,0,4],[e,0,4],[d,0,4],[d,0,5],[c,0,5],[a,0,4],[f,0,4],[g,0,4],
       [a,0,4],[b,0,4],[c,0,5],[g,0,4],[a,0,4],[b,0,4],[c,0,5]],
    \+ second_downbeat_rule([b,0,3],[c,0,4],[d,0,4],[c,0,5]),
    second_species_downbeat_rule([b,0,3],[c,0,4],[d,0,4],[c,0,5]),
    species_transition([b,0,3],[c,0,4],[d,0,5],[c,0,5],leap(12),_),
    expert_second_validate(major,C,P,above,R,V),
    V.sounding_pitch_result==accepted,R.findings==[],
    once(counterpoint_extreme_relation(C,second,P,_)).

test(consecutive_downbeat_octaves_remain_forbidden, [fail]) :-
    second_species_downbeat_rule([c,0,4],[d,0,4],[c,0,5],[d,0,5]).

test(direct_perfect_at_barline_remains_forbidden, [fail]) :-
    species_transition([c,0,4],[d,0,4],[f,0,4],[a,0,4],none,_).

test(default_cantus_generates_upper_counterpoint) :-
    C=[[c,0,4],[b,0,3],[c,0,4],[d,0,4],[c,0,4],[e,0,4],[d,0,4],[c,0,4]],
    request(Base),put_dict(_{cantus:C,candidate_limit:1,inference_limit:100000000,
                             time_limit_seconds:10},Base,Q),
    expert_second_generate(Q,R),R.candidates=[Candidate],
    once(second_species_base(major,C,above,Candidate.counterpoint)),
    once(counterpoint_extreme_relation(C,second,Candidate.counterpoint,_)).

test(reports_crossing_on_weak_beat) :-
    cantus(C),P=[[c,0,5],[b,0,3],[a,0,4],[b,0,4],[c,0,5]],
    expert_second_analyze(major,C,P,above,R),
    once((member(F,R.findings),F.rule==voice_crossing,F.measures==[1],F.beat==2)).

test(rejects_wrong_length, [throws(error(domain_error(second_species_line_lengths,_),_))]) :-
    cantus(C),expert_second_analyze(major,C,C,above,_).

test(generated_candidate_retains_engine_rules_and_timing) :-
    request(Q),expert_second_generate(Q,R),R.candidates=[Candidate],
    length(Candidate.counterpoint,5),
    once(second_species_base(major,Q.cantus,above,Candidate.counterpoint)),
    once(counterpoint_extreme_relation(Q.cantus,second,Candidate.counterpoint,_)),
    Candidate.analysis.findings==[].

test(lower_voice_supported) :-
    C=[[c,0,4],[b,0,3],[c,0,4],[d,0,4],[c,0,4],[e,0,4],[d,0,4],[c,0,4]],
    P=[[f,0,3],[e,0,3],[d,0,3],[b,0,2],[a,0,2],[c,0,3],[b,0,2],[b,0,3],
       [a,0,3],[f,0,3],[e,0,3],[f,0,3],[g,0,3],[b,0,3],[c,0,4]],
    expert_second_validate(major,C,P,below,R,V),R.findings==[],
    V.sounding_pitch_result==accepted.

test(seeded_lower_generation_is_reproducible_and_valid) :-
    C=[[c,0,4],[b,0,3],[c,0,4],[d,0,4],[c,0,4],[e,0,4],[d,0,4],[c,0,4]],
    request(Base),put_dict(_{cantus:C,position:below,candidate_limit:2,
                             inference_limit:100000000,time_limit_seconds:10},Base,Q),
    expert_second_generate(Q,A),expert_second_generate(Q,B),
    A.stop==candidate_limit,A.candidates==B.candidates,
    A.unscored_preferences==[shared_extreme_measure],
    forall(member(Candidate,A.candidates),
        (once(second_species_base(major,C,below,Candidate.counterpoint)),
         Candidate.analysis.findings==[])).

test(inference_limit_and_state_restoration) :-
    request(Q),put_dict(inference_limit,Q,1,Limited),getrand(Before),
    setup_call_cleanup(nb_setval(musicomp_contour,caller_state),
        (expert_second_generate(Limited,R),R.stop==inference_limit,R.candidates==[],
         nb_getval(musicomp_contour,caller_state),getrand(After),Before==After),
        nb_delete(musicomp_contour)).

test(unsupported_exception_request_is_not_ignored,
     [throws(error(domain_error(unsupported_second_species_option,exceptions),_))]) :-
    request(Q),put_dict(exceptions,Q,[example],Bad),expert_second_generate(Bad,_).

test(unsupported_template_is_not_ignored,
     [throws(error(domain_error(unsupported_second_species_option,template),_))]) :-
    request(Q),put_dict(template,Q,[_,_,_,_,_],Bad),expert_second_generate(Bad,_).

test(cantus_alternatives_keep_counterpoint_and_tonic) :-
    C=[[c,0,4],[b,0,3],[c,0,4],[d,0,4],[c,0,4],[e,0,4],[d,0,4],[c,0,4]],
    P=[[f,0,3],[e,0,3],[d,0,3],[b,0,2],[a,0,2],[c,0,3],[b,0,2],[b,0,3],
       [a,0,3],[f,0,3],[e,0,3],[f,0,3],[g,0,3],[b,0,3],[c,0,4]],
    request(Base),put_dict(_{cantus:C,counterpoint:P,position:below,candidate_limit:2,
                             inference_limit:100000000,time_limit_seconds:10},Base,Q),
    expert_second_generate_cantus(Q,R),memberchk(R.stop,[candidate_limit,exhausted]),
    R.candidates=[A,B], A.cantus\==B.cantus,A.score>=B.score,
    R.candidates_examined>=2,R.candidate_pool_limit=:=10,
    forall(member(X,R.candidates),
        (X.counterpoint==P,X.cantus\==C, X.cantus=[[c,0,4]|_],last(X.cantus,[c,0,4]),
         once(second_species_base(major,X.cantus,below,P)),
         once(counterpoint_extreme_relation(X.cantus,second,P,_)),
         X.cantus_melody.coverage==partial,
         last(X.contributions,Melody),Melody.rule==cantus_melody,
         length(X.cantus_melody.findings,Melody.count),Melody.score=:= -3*Melody.count)).

test(cantus_melody_observes_recovery_and_does_not_ban) :-
    C=[[c,0,4],[b,0,3],[c,0,4],[d,0,4],[c,0,4],[g,0,4],[d,0,4],[c,0,4]],
    expert_cantus_melody_assessment(major,C,R),
    once((member(F,R.findings),F.rule==leap_recovery,F.measures==[6,7,8])),
    memberchk(notated_interval_quality,R.not_evaluated).

test(cantus_leap_recovery_threshold_and_direction) :-
    forall(member(Notes-Expected,
        [[[c,0,4],[e,0,4],[f,0,4]]-false,
         [[c,0,4],[f,0,4],[e,0,4]]-false,
         [[c,0,4],[f,0,4],[g,0,4]]-true,
         [[c,0,4],[f,0,4],[d,0,4]]-true,
         [[g,0,4],[c,0,4],[d,0,4]]-false,
         [[c,0,4],[g,0,4],[f,0,4]]-false]),
        (expert_cantus_melody_assessment(major,Notes,R),
         (member(F,R.findings),F.rule==leap_recovery -> Actual=true ; Actual=false),
         assertion(Actual==Expected))).

test(cantus_melody_repeated_notes_and_extreme_are_location_aware) :-
    C=[[c,0,4],[e,0,4],[e,0,4],[d,0,4],[c,0,4]],
    expert_cantus_melody_assessment(major,C,R),
    once((member(F,R.findings),F.rule==repeated_note,F.measures==[2,3])),
    once((member(G,R.findings),G.rule==repeated_highest,G.measures==[2,3])).

test(second_analysis_includes_cantus_melody_observations) :-
    C=[[c,0,4],[e,0,4],[e,0,4],[d,0,4],[c,0,4]],
    P=[[c,0,5],[b,0,4],[a,0,4],[g,0,4],[f,0,4],[e,0,4],[d,0,4],[b,0,4],[c,0,5]],
    expert_second_analyze(major,C,P,above,R),
    once((member(F,R.cantus_melody.findings),F.rule==repeated_note,F.measures==[2,3])).

test(cantus_search_budget_preserves_context) :-
    request(Q),valid(P),put_dict(_{counterpoint:P,inference_limit:1},Q,Limited),
    getrand(Before),setup_call_cleanup(nb_setval(musicomp_contour,caller_state),
      (expert_second_generate_cantus(Limited,R),R.stop==inference_limit,R.candidates==[],
       nb_getval(musicomp_contour,caller_state),getrand(After),Before==After),
      nb_delete(musicomp_contour)).

test(cantus_search_rejects_mismatched_lengths,
     [throws(error(domain_error(second_species_line_lengths,_),_))]) :-
    request(Q),put_dict(counterpoint,Q,[[c,0,4],[d,0,4],[c,0,4]],Bad),
    expert_second_generate_cantus(Bad,_).

:- end_tests(expert_second_species).
