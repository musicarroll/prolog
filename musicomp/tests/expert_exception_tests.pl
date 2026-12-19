:- begin_tests(expert_exceptions).
:- ensure_loaded('../expert/search.pl').
:- ensure_loaded('../expert/explain.pl').

% The high fourth cantus note crosses above a counterpoint marked "above".
% This is a technical fixture, not an endorsement of the cantus melody.
fixture(cantus,[[c,0,4],[b,0,3],[c,0,4],[a,0,4],
                [c,0,4],[e,0,4],[d,0,4],[c,0,4]]).
fixture(counterpoint,[[c,0,4],[d,0,4],[e,0,4],[f,0,4],
                      [e,0,4],[g,0,4],[b,0,4],[c,0,5]]).
request(C,P,E,request{profile:existing_first_species,scale:major,position:above,
    cantus:C,template:P,seed:42,candidate_limit:2,inference_limit:10000000,
    time_limit_seconds:5,weights:weights{contrary_motion:1,parallel_imperfect_run:2},
    exceptions:[E],allow_exceptions:true}).
annotation(E) :- fixture(cantus,C),fixture(counterpoint,P),
    expert_annotate_crossing(major,above,C,P,4,"Documented musical reason",E).

test(parallel_exception_predicates_are_not_available) :-
    \+ current_predicate(expert_annotate_parallel/7),
    \+ current_predicate(expert_parallel_transition/6).

test(explicit_scoped_crossing_preserves_related_findings) :-
    fixture(cantus,C),fixture(counterpoint,P),annotation(E),
    \+ first_species_base(major,C,above,P),
    E.rule==voice_crossing,E.measures==[4],
    maplist(get_dict(measures),E.related_overlaps,[[3,4],[4,5]]),
    request(C,P,E,Q),expert_generate(Q,R),R.stop==exhausted,
    R.candidates=[Only],Only.counterpoint==P,Only.applied_exceptions==[E],
    Only.provenance.source==scoped_exception_search,
    expert_explain_provenance(Only.provenance,_),
    once((member(F,Only.analysis.findings),F.rule==voice_crossing,F.status==violation)),
    forall((member(F,Only.analysis.findings),F.severity==hard,F.status==violation),
           expert_finding_is_allowed(F,[E])).

test(scoped_crossing_below) :-
    C=[[c,0,4],[e,0,3],[c,0,4],[d,0,4],[c,0,4],[e,0,4],[d,0,4],[c,0,4]],
    P=[[f,0,3],[g,0,3],[a,0,3],[b,0,3],[a,0,3],[g,0,3],[b,0,3],[c,0,4]],
    expert_annotate_crossing(major,below,C,P,2,"Crossing in lower part",E),
    request(C,P,E,Q0),put_dict(position,Q0,below,Q),expert_generate(Q,R),
    R.candidates=[Candidate],Candidate.counterpoint==P,Candidate.applied_exceptions==[E].

test(explicit_opt_in_required,
     [throws(error(domain_error(explicit_exception_opt_in,_),_))]) :-
    fixture(cantus,C),fixture(counterpoint,P),annotation(E),request(C,P,E,Q),
    put_dict(allow_exceptions,Q,false,Bad),expert_generate(Bad,_).

test(scope_tampering_rejected,
     [throws(error(domain_error(crossing_exception,_),_))]) :-
    fixture(cantus,C),fixture(counterpoint,P),annotation(E),
    put_dict(counterpoint,E,[g,0,4],Changed),request(C,P,Changed,Q),expert_generate(Q,_).

test(removing_overlap_evidence_is_rejected,
     [throws(error(domain_error(crossing_exception,_),_))]) :-
    fixture(cantus,C),fixture(counterpoint,P),annotation(E),
    put_dict(related_overlaps,E,[],Changed),request(C,P,Changed,Q),expert_generate(Q,_).

test(parallel_octaves_remain_prohibited) :-
    fixture(cantus,C),annotation(E),
    P=[[c,0,5],[b,0,4],[e,0,4],[f,0,4],[e,0,4],[g,0,4],[b,0,4],[c,0,5]],
    expert_analyze(major,C,P,above,Report),
    once((member(F,Report.findings),F.rule==parallel_perfect,F.measures==[1,2])),
    request(C,P,E,Q),expert_generate(Q,R),R.stop==exhausted,R.candidates==[].

test(parallel_fifths_remain_prohibited) :-
    fixture(cantus,C),
    P=[[c,0,4],[d,0,4],[e,0,4],[f,0,4],[g,0,4],[b,0,4],[a,0,4],[c,0,5]],
    expert_analyze(major,C,P,above,Report),
    once((member(F,Report.findings),F.rule==parallel_perfect,F.measures==[5,6],F.interval_class=:=7)),
    expert_annotate_crossing(major,above,C,P,4,"Crossing only",E),
    request(C,P,E,Q),expert_generate(Q,R),R.stop==exhausted,R.candidates==[].

test(parallel_fifths_are_not_waived_on_the_crossing_transition) :-
    C=[[c,0,4],[b,0,3],[c,0,4],[e,0,5],[c,0,4],[e,0,4],[d,0,4],[c,0,4]],
    P=[[c,0,4],[d,0,4],[g,0,4],[a,0,4],[e,0,4],[g,0,4],[b,0,4],[c,0,5]],
    expert_annotate_crossing(major,above,C,P,4,"Crossing only",E),
    expert_analyze(major,C,P,above,Report),
    once((member(F,Report.findings),F.rule==parallel_perfect,F.measures==[3,4])),
    request(C,P,E,Q),expert_generate(Q,R),R.stop==exhausted,R.candidates==[].

test(other_hard_violation_is_not_relaxed) :-
    fixture(cantus,C),fixture(counterpoint,P),annotation(E),
    nth1(6,P,_,Rest),nth1(6,Bad,[c,0,4],Rest),request(C,Bad,E,Q),
    expert_generate(Q,R),R.stop==exhausted,R.candidates==[].

test(only_actual_crossing_can_be_annotated,
     [throws(error(domain_error(voice_crossing_finding,3),_))]) :-
    fixture(cantus,C),fixture(counterpoint,P),
    expert_annotate_crossing(major,above,C,P,3,"reason",_).

test(rationale_required,
     [throws(error(domain_error(nonempty_exception_rationale,_),_))]) :-
    fixture(cantus,C),fixture(counterpoint,P),
    expert_annotate_crossing(major,above,C,P,4,"   ",_).

test(out_of_range_crossing_measure,
     [throws(error(domain_error(crossing_measure,9),_))]) :-
    fixture(cantus,C),fixture(counterpoint,P),
    expert_annotate_crossing(major,above,C,P,9,"reason",_).

test(scoped_opening_crossing_retains_boundary_and_overlap_checks) :-
    C=[[c,0,4],[a,0,3],[c,0,4],[d,0,4],[c,0,4],[e,0,4],[d,0,4],[c,0,4]],
    P=[[f,0,3],[f,0,4],[e,0,4],[f,0,4],[a,0,4],[g,0,4],[f,0,4],[g,0,4]],
    expert_annotate_crossing(major,above,C,P,1,"Opening crossing",E),
    maplist(get_dict(measures),E.related_overlaps,[[1,2]]),
    request(C,P,E,Q),expert_generate(Q,R),R.candidates=[Candidate],
    Candidate.applied_exceptions==[E].

test(exception_search_restores_context_and_random) :-
    fixture(cantus,C),fixture(counterpoint,P),annotation(E),request(C,P,E,Q),
    getrand(Before),setup_call_cleanup(nb_setval(musicomp_forced_opening,7),
      (expert_generate(Q,_),getrand(After),Before==After,nb_getval(musicomp_forced_opening,7)),
      nb_delete(musicomp_forced_opening)).

test(overlap_permission_matches_exact_adjacent_transition) :-
    annotation(E),E.related_overlaps=[F|_],F.cantus=[A,B],F.counterpoint=[N1,N2],
    expert_scope_overlap([E],3,A,B,N1,N2),
    \+ expert_scope_overlap([E],2,A,B,N1,N2),
    \+ expert_scope_overlap([E],3,A,B,[g,0,4],N2).

test(changed_adjacent_overlap_is_not_authorized) :-
    fixture(cantus,C),fixture(counterpoint,P),annotation(E),
    nth1(5,P,_,Rest),nth1(5,Changed,[g,0,4],Rest),
    request(C,Changed,E,Q),expert_generate(Q,R),R.stop==exhausted,R.candidates==[].

test(one_permission_does_not_allow_another_crossing) :-
    fixture(cantus,C),fixture(counterpoint,P),annotation(E),
    nth1(6,C,_,Rest),nth1(6,Changed,[b,0,4],Rest),
    expert_analyze(major,Changed,P,above,Report),
    once((member(F,Report.findings),F.rule==voice_crossing,F.measures==[6])),
    request(Changed,P,E,Q),expert_generate(Q,R),R.stop==exhausted,R.candidates==[].

test(partial_cantus_and_counterpoint_preserve_crossing) :-
    fixture(cantus,C),fixture(counterpoint,P),annotation(E),
    nth1(6,C,_,CRest),nth1(6,OpenCantus,X,CRest),
    nth1(6,P,_,PRest),nth1(6,OpenCounterpoint,Y,PRest),
    request(OpenCantus,OpenCounterpoint,E,Q),
    put_dict(_{candidate_limit:1,inference_limit:100000000,time_limit_seconds:10},Q,Bounded),
    expert_generate(Bounded,R),R.candidates=[Candidate],var(X),var(Y),
    Candidate.applied_exceptions==[E],nth1(4,Candidate.cantus,[a,0,4]),
    nth1(4,Candidate.counterpoint,[f,0,4]).

test(exception_inference_stop_restores_context) :-
    fixture(cantus,C),fixture(counterpoint,P),annotation(E),request(C,P,E,Q),
    put_dict(inference_limit,Q,1,Limited),getrand(Before),
    setup_call_cleanup(nb_setval(musicomp_contour,caller_state),
       (expert_generate(Limited,R),R.stop==inference_limit,R.candidates==[],
        nb_getval(musicomp_contour,caller_state),getrand(After),Before==After),
       nb_delete(musicomp_contour)).

test(exception_engine_with_no_permissions_matches_existing_profile_on_short_lines,
     [forall((member(Scale,[major,minor,harmonic_minor,melodic_minor]),
              member(Position,[above,below])))]) :-
    C=[[c,0,4],[d,0,4],[c,0,4]],
    ( Position==above ->
        Choices=[[c,0,4],[d,0,4],[e,0,4],[f,0,4],[g,0,4],[a,0,4],[b,0,4],[c,0,5]]
    ; Choices=[[c,0,3],[e,0,3],[f,0,3],[g,0,3],[a,0,3],[b,0,3],[c,0,4],[d,0,4]] ),
    forall((member(A,Choices),member(B,Choices),member(D,Choices),P=[A,B,D]),
        ( (once((first_species_base(Scale,C,Position,P),
                 counterpoint_extreme_relation(C,first,P,_))) -> Expected=accept ; Expected=reject),
          (once(expert_exception_first_base(Scale,C,Position,[],P)) -> Actual=accept ; Actual=reject),
          assertion(Expected==Actual) )).

:- end_tests(expert_exceptions).
