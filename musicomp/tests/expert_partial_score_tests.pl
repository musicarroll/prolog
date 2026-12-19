:- begin_tests(expert_partial_score).
:- ensure_loaded('../expert/search.pl').

request(request{profile:existing_first_species,scale:major,position:above,
    cantus:[[c,0,4],[b,0,3],[c,0,4],[d,0,4],
            [c,0,4],[e,0,4],[d,0,4],[c,0,4]],
    seed:42,candidate_limit:3,inference_limit:10000000,time_limit_seconds:5,
    weights:weights{contrary_motion:1,parallel_imperfect_run:2}}).

test(independent_holes_preserve_locked_notes_and_unbound_request) :-
    request(Q), T=[[c,0,4],[d,0,4],A,B,D,[g,0,4],[b,0,4],[c,0,5]],
    put_dict(template,Q,T,Request), expert_generate(Request,R),
    R.stop==candidate_limit, R.candidates_examined=:=3,
    var(A),var(B),var(D), A\==B, B\==D, A\==D,
    R.template.mode==constrained,
    R.template.fixed_notes==[fixed{measure:1,note:[c,0,4]},fixed{measure:2,note:[d,0,4]},
                             fixed{measure:6,note:[g,0,4]},fixed{measure:7,note:[b,0,4]},
                             fixed{measure:8,note:[c,0,5]}],
    R.template.open_groups==[group{id:1,measures:[3]},group{id:2,measures:[4]},
                             group{id:3,measures:[5]}],
    forall(member(C,R.candidates),
        (C.counterpoint=[[c,0,4],[d,0,4],_,_,_,[g,0,4],[b,0,4],[c,0,5]],
         once(first_species_base(major,Q.cantus,above,C.counterpoint)),
         once(counterpoint_extreme_relation(Q.cantus,first,C.counterpoint,_)),
         \+ (member(F,C.analysis.findings),F.severity==hard,F.status==violation),
         C.provenance.source\==unavailable)),
    findall(P,(member(C,R.candidates),P=C.counterpoint),Ps), sort(Ps,Distinct), length(Distinct,3).

test(shared_variables_link_nonadjacent_notes) :-
    request(Q), T=[[c,0,4],[d,0,4],Same,_,Same,[g,0,4],[b,0,4],[c,0,5]],
    put_dict(template,Q,T,Request), expert_generate(Request,R),
    R.candidates_examined>0, var(Same),
    memberchk(group{id:1,measures:[3,5]},R.template.open_groups),
    forall(member(C,R.candidates),
        (nth1(3,C.counterpoint,N),nth1(5,C.counterpoint,N))).

test(lower_counterpoint_template_preserves_unchanged_positions) :-
    request(Q), put_dict(_{position:below,candidate_limit:1},Q,Lower),
    expert_generate(Lower,OriginalResult), OriginalResult.candidates=[Original],
    P=Original.counterpoint,
    nth1(2,P,_,Rest1), nth1(2,T1,A,Rest1),
    nth1(5,T1,_,Rest2), nth1(5,Template,B,Rest2),
    put_dict(template,Lower,Template,Constrained), expert_generate(Constrained,R),
    R.candidates=[Candidate], var(A),var(B),
    forall((nth1(I,P,Note),I=\=2,I=\=5),nth1(I,Candidate.counterpoint,Note)).

test(melodic_minor_template) :-
    request(Q),
    C=[[c,0,4],[d,0,4],[c,0,4],[f,0,3],[g,0,3],[e,-1,4],[d,0,4],[c,0,4]],
    once((first_species_base(melodic_minor,C,above,P),
          counterpoint_extreme_relation(C,first,P,_))),
    nth1(4,P,_,Rest), nth1(4,Template,Open,Rest),
    put_dict(_{scale:melodic_minor,cantus:C,candidate_limit:1,template:Template,
               inference_limit:100000000,time_limit_seconds:10},Q,Minor),
    expert_generate(Minor,R), R.candidates=[Candidate], var(Open),
    Candidate.analysis.scale==melodic_minor,
    forall((nth1(I,P,Note),I=\=4),nth1(I,Candidate.counterpoint,Note)).

test(shared_adjacent_notes_conflict_with_no_repetition) :-
    request(Q),T=[_,X,X,_,_,_,_,_],
    put_dict(template,Q,T,Request), expert_generate(Request,R),
    R.stop==exhausted,R.candidates==[],var(X).

test(fully_fixed_valid_solution_is_returned_once) :-
    request(Q), T=[[c,0,4],[d,0,4],[e,0,4],[f,0,4],
                   [e,0,4],[g,0,4],[b,0,4],[c,0,5]],
    put_dict(_{template:T,candidate_limit:2},Q,Request), expert_generate(Request,R),
    R.stop==exhausted, R.candidates_examined=:=1, R.template.open_groups==[],
    R.candidates=[Only], Only.counterpoint==T.

test(conflicting_fixed_note_exhausts_without_relaxing_rules) :-
    request(Q), T=[_,_,[c,0,4],_,_,_,_,_],
    put_dict(template,Q,T,Request), expert_generate(Request,R),
    R.stop==exhausted, R.candidates==[].

test(noncanonical_fixed_spelling_is_not_silently_changed) :-
    request(Q), T=[[c,0,4],[d,0,4],[f,-1,4],[f,0,4],
                   [e,0,4],[g,0,4],[b,0,4],[c,0,5]],
    put_dict(template,Q,T,Request), expert_generate(Request,R),
    R.stop==exhausted, R.candidates==[].

test(constrained_seed_reproducible_and_weights_only_rerank) :-
    request(Q), T=[[c,0,4],[d,0,4],_,_,_,[g,0,4],[b,0,4],[c,0,5]],
    put_dict(template,Q,T,Request), expert_generate(Request,A), expert_generate(Request,B),
    A.candidates==B.candidates,
    put_dict(weights,Request,weights{contrary_motion:0,parallel_imperfect_run:0},Flat),
    expert_generate(Flat,C),
    findall(P,(member(X,A.candidates),P=X.counterpoint),PA), sort(PA,SA),
    findall(P,(member(X,C.candidates),P=X.counterpoint),PC), sort(PC,SC), SA==SC.

test(inference_stop_preserves_request_variables_and_state) :-
    request(Q), getrand(Before), T=[[c,0,4],[d,0,4],X,_,X,[g,0,4],[b,0,4],[c,0,5]],
    put_dict(_{template:T,inference_limit:1},Q,Request), expert_generate(Request,R),
    R.stop==inference_limit, R.candidates==[], var(X), getrand(After), Before==After.

test(partial_results_survive_budget_with_fixed_note, [nondet]) :-
    request(Q), T=[[c,0,4],A,_,_,_,_,_,_],
    member(Limit,[500000,1000000,2000000,4000000,8000000]),
    put_dict(_{template:T,inference_limit:Limit,candidate_limit:100,time_limit_seconds:10},Q,Bounded),
    expert_generate(Bounded,R), R.stop==inference_limit, R.candidates_examined>0,
    var(A), length(R.candidates,R.candidates_examined),
    forall(member(C,R.candidates),C.counterpoint=[[c,0,4]|_]), !.

test(time_stop_preserves_template_variables_and_context) :-
    request(Q), getrand(RandomBefore), T=[_,_,X,_,X,_,_,_],
    put_dict(_{template:T,time_limit_seconds:0.000000001},Q,Timed),
    setup_call_cleanup(nb_setval(musicomp_contour,caller_state),
        (expert_generate(Timed,R), R.stop==time_limit, var(X),
         getrand(RandomAfter), RandomBefore==RandomAfter,
         nb_getval(musicomp_contour,caller_state)),
        nb_delete(musicomp_contour)).

test(invalid_template_length, [throws(error(domain_error(template_length,_),_))]) :-
    request(Q),put_dict(template,Q,[_,_],Bad),expert_generate(Bad,_).
test(invalid_template_note, [throws(error(domain_error(piano_note,_),_))]) :-
    request(Q),put_dict(template,Q,[_,_,[z,0,4],_,_,_,_,_],Bad),expert_generate(Bad,_).
test(partially_instantiated_note_is_rejected,
     [throws(error(domain_error(plain_note_template_slot,_),_))]) :-
    request(Q),put_dict(template,Q,[_,_,[c,_,4],_,_,_,_,_],Bad),expert_generate(Bad,_).
test(attributed_variables_are_rejected,
     [throws(error(domain_error(plain_note_template,_),_))]) :-
    request(Q),dif(X,[c,0,4]),put_dict(template,Q,[_,_,X,_,_,_,_,_],Bad),expert_generate(Bad,_).
test(unconstrained_request_reports_mode) :-
    request(Q),expert_generate(Q,R), R.template.mode==unconstrained.

fixed_counterpoint([[c,0,4],[d,0,4],[e,0,4],[f,0,4],
                    [e,0,4],[g,0,4],[b,0,4],[c,0,5]]).

test(open_cantus_preserves_notes_and_checks_complete_pairs) :-
    request(Q), fixed_counterpoint(P),
    C=[[c,0,4],[b,0,3],[c,0,4],X,[c,0,4],[e,0,4],[d,0,4],[c,0,4]],
    put_dict(_{cantus:C,template:P,candidate_limit:1},Q,Request),
    expert_generate(Request,R), R.stop==candidate_limit, var(X),
    R.cantus_template.open_groups==[group{id:1,measures:[4]}],
    R.candidates=[Candidate], Candidate.counterpoint==P,
    Candidate.cantus=[[c,0,4],[b,0,3],[c,0,4],_,[c,0,4],[e,0,4],[d,0,4],[c,0,4]],
    once(first_species_base(major,Candidate.cantus,above,P)),
    once(counterpoint_extreme_relation(Candidate.cantus,first,P,_)),
    \+ (member(F,Candidate.analysis.findings),F.severity==hard,F.status==violation).

test(open_tonic_and_final_use_matching_sounding_pitch) :-
    request(Q), fixed_counterpoint(P),
    C=[X,[b,0,3],[c,0,4],[d,0,4],[c,0,4],[e,0,4],[d,0,4],Y],
    put_dict(_{cantus:C,template:P,candidate_limit:1},Q,Request),
    expert_generate(Request,R), R.candidates=[Candidate], var(X), var(Y),
    Candidate.cantus=[[c,0,4]|_], last(Candidate.cantus,[c,0,4]).

test(independent_open_positions_in_both_voices) :-
    request(Q),
    C=[[c,0,4],[b,0,3],[c,0,4],X,[c,0,4],[e,0,4],[d,0,4],[c,0,4]],
    T=[[c,0,4],[d,0,4],Y,[f,0,4],[e,0,4],[g,0,4],[b,0,4],[c,0,5]],
    put_dict(_{cantus:C,template:T,candidate_limit:1},Q,Request),
    expert_generate(Request,R), R.candidates=[Candidate], var(X), var(Y), X\==Y,
    once(first_species_base(major,Candidate.cantus,above,Candidate.counterpoint)),
    nth1(4,Candidate.counterpoint,[f,0,4]), nth1(3,Candidate.cantus,[c,0,4]).

test(shared_cantus_variable_and_cross_voice_variable) :-
    request(Q),
    C=[[c,0,4],[b,0,3],X,[d,0,4],X,[e,0,4],[d,0,4],[c,0,4]],
    T=[X,[d,0,4],[e,0,4],[f,0,4],[e,0,4],[g,0,4],[b,0,4],[c,0,5]],
    % The opening counterpoint is linked to the two open cantus slots.
    put_dict(_{cantus:C,template:T,candidate_limit:1},Q,Request),
    expert_generate(Request,R), R.candidates=[Candidate], var(X),
    nth1(3,Candidate.cantus,N), nth1(5,Candidate.cantus,N),
    Candidate.counterpoint=[N|_],
    memberchk(group{id:1,measures:[3,5]},R.cantus_template.open_groups).

test(open_cantus_inference_limit_and_random_state) :-
    request(Q), getrand(Before),
    C=[[c,0,4],_,_,_,_,_,_,[c,0,4]],
    put_dict(_{cantus:C,inference_limit:1},Q,Request), expert_generate(Request,R),
    R.stop==inference_limit, R.candidates==[], getrand(After), Before==After.

test(open_cantus_time_limit_preserves_context) :-
    request(Q), C=[[c,0,4],X,_,_,_,_,_,[c,0,4]],
    put_dict(_{cantus:C,time_limit_seconds:0.000000001},Q,Request),
    setup_call_cleanup(nb_setval(musicomp_contour,caller_state),
        (expert_generate(Request,R), R.stop==time_limit, var(X),
         nb_getval(musicomp_contour,caller_state)),
        nb_delete(musicomp_contour)).

test(open_cantus_below) :-
    request(Q), put_dict(_{position:below,candidate_limit:1},Q,Lower),
    expert_generate(Lower,First), First.candidates=[Original],
    C=[[c,0,4],[b,0,3],[c,0,4],_,[c,0,4],[e,0,4],[d,0,4],[c,0,4]],
    put_dict(_{cantus:C,template:Original.counterpoint},Lower,Partial),
    expert_generate(Partial,R), R.candidates=[Candidate],
    once(first_species_base(major,Candidate.cantus,below,Candidate.counterpoint)).

test(open_cantus_melodic_minor) :-
    request(Q),
    C0=[[c,0,4],[d,0,4],[c,0,4],[f,0,3],[g,0,3],[e,-1,4],[d,0,4],[c,0,4]],
    once((first_species_base(melodic_minor,C0,above,P),
          counterpoint_extreme_relation(C0,first,P,_))),
    C=[[c,0,4],[d,0,4],[c,0,4],_,[g,0,3],[e,-1,4],[d,0,4],[c,0,4]],
    put_dict(_{scale:melodic_minor,cantus:C,template:P,candidate_limit:1,
               inference_limit:100000000,time_limit_seconds:10},Q,Request),
    expert_generate(Request,R), R.candidates=[Candidate],
    once(first_species_base(melodic_minor,Candidate.cantus,above,P)).

test(open_cantus_conflicting_fixed_scale_exhausts) :-
    request(Q), C=[[c,0,4],[f,1,4],_,[c,0,4]],
    put_dict(cantus,Q,C,Request), expert_generate(Request,R),
    R.stop==exhausted, R.candidates==[].

test(attributed_cantus_variable_is_rejected,
     [throws(error(domain_error(plain_note_cantus,_),_))]) :-
    request(Q), dif(X,[c,0,4]),
    put_dict(cantus,Q,[[c,0,4],X,_,[c,0,4]],Request), expert_generate(Request,_).

test(open_cantus_seed_and_partial_results_reproducible) :-
    request(Q), fixed_counterpoint(P),
    C=[[c,0,4],[b,0,3],[c,0,4],_,[c,0,4],[e,0,4],[d,0,4],[c,0,4]],
    put_dict(_{cantus:C,template:P,candidate_limit:2,inference_limit:10000000},Q,Request),
    expert_generate(Request,A), expert_generate(Request,B),
    A.stop==B.stop, A.candidates==B.candidates, A.candidates_examined>0.

test(partial_cantus_rejects_partial_note,
     [throws(error(domain_error(plain_note_template_slot,_),_))]) :-
    request(Q),put_dict(cantus,Q,[[c,0,4],[d,_,4],_,[c,0,4]],Bad),expert_generate(Bad,_).

:- end_tests(expert_partial_score).
