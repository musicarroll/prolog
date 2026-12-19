:- begin_tests(expert_search).
:- ensure_loaded('../expert/search.pl').
:- use_module(library(sgml)).

sample_request(request{profile:existing_first_species,scale:major,position:above,
    cantus:[[c,0,4],[b,0,3],[c,0,4],[d,0,4],
            [c,0,4],[e,0,4],[d,0,4],[c,0,4]],
    seed:42,candidate_limit:3,inference_limit:10000000,time_limit_seconds:5,
    weights:weights{contrary_motion:1,parallel_imperfect_run:2}}).

test(sample_reproducible_distinct_and_generator_valid) :-
    sample_request(Q), expert_generate(Q,A), expert_generate(Q,B),
    A.stop==candidate_limit, A.candidates_examined=:=3,
    A.ranking_scope==sample_only, A.unscored_preferences==[shared_extreme_measure],
    A.candidates==B.candidates,
    findall(P,(member(C,A.candidates),P=C.counterpoint),Ps), sort(Ps,Distinct), length(Distinct,3),
    forall(member(C,A.candidates),
        (once(first_species_base(major,Q.cantus,above,C.counterpoint)),
         C.analysis.scale==major, memberchk(scale_membership,C.analysis.evaluated_rules),
         once(counterpoint_extreme_relation(Q.cantus,first,C.counterpoint,_)),
         \+ (member(F,C.analysis.findings),F.severity==hard,F.status==violation),
         C.contributions=[X,Y], C.score =:= X.score+Y.score,
         C.provenance.source\==unavailable)),
    A.candidates=[One,Two,Three], One.score>=Two.score, Two.score>=Three.score.

test(below_position_generates_existing_profile_solutions) :-
    sample_request(Q), put_dict(position,Q,below,Lower), expert_generate(Lower,R),
    R.stop==candidate_limit,
    forall(member(C,R.candidates),
        (once(first_species_base(major,Q.cantus,below,C.counterpoint)),
         \+ (member(F,C.analysis.findings),F.severity==hard,F.status==violation))).

test(harmonic_and_melodic_minor_supported,
     [forall(member(Scale,[harmonic_minor,melodic_minor]))]) :-
    sample_request(Q),
    C=[[c,0,4],[d,0,4],[c,0,4],[f,0,3],[g,0,3],[e,-1,4],[d,0,4],[c,0,4]],
    put_dict(_{scale:Scale,cantus:C,candidate_limit:2},Q,Minor),
    expert_generate(Minor,R), R.stop==candidate_limit, R.candidates_examined=:=2,
    forall(member(Candidate,R.candidates),
        (once(first_species_base(Scale,C,above,Candidate.counterpoint)),
         Candidate.analysis.scale==Scale,
         \+ (member(F,Candidate.analysis.findings),F.severity==hard,F.status==violation))).

test(weighted_contributions_change_score) :-
    Cantus=[[c,0,4],[d,0,4],[e,0,4],[f,0,4]],
    P=[[e,0,4],[f,0,4],[g,0,4],[a,0,4]],
    expert_rank_candidate(Cantus,above,0,3,P,A),
    A.score =:= -3,
    A.contributions=[_,Penalty], Penalty.count=:=1, Penalty.weight=:=3.

test(weight_changes_ranking_not_candidate_sampling) :-
    sample_request(Q), expert_generate(Q,A),
    put_dict(weights,Q,weights{contrary_motion:0,parallel_imperfect_run:0},Flat),
    expert_generate(Flat,B),
    findall(P,(member(C,A.candidates),P=C.counterpoint),PA), sort(PA,SA),
    findall(P,(member(C,B.candidates),P=C.counterpoint),PB), sort(PB,SB),
    SA==SB, forall(member(C,B.candidates),C.score=:=0),
    member(Nonzero,A.candidates), Nonzero.score=\=0, !.

test(ranked_solutions_export_to_musicxml) :-
    sample_request(Q), expert_generate(Q,R),
    findall(P,(member(C,R.candidates),P=C.counterpoint),Solutions),
    tmp_file_stream(text,File,Stream), close(Stream),
    setup_call_cleanup(true,
        (write_solutions_musicxml(Q.cantus,first,above,Solutions,File,piano),
         load_structure(File,Document,[dialect(xml),space(remove)]),
         once(sub_term(element('score-partwise',_,_),Document))),
        delete_file(File)).

test(inference_budget_preserves_honest_status) :-
    sample_request(Q), put_dict(inference_limit,Q,1,Limited),
    expert_generate(Limited,R), R.stop==inference_limit,
    R.candidates_examined=:=0, R.candidates==[].

test(partial_candidates_survive_inference_stop, [nondet]) :-
    sample_request(Q),
    member(Limit,[500000,1000000,2000000,4000000]),
    put_dict(_{inference_limit:Limit,candidate_limit:100},Q,Bounded),
    expert_generate(Bounded,R),
    R.stop==inference_limit, R.candidates_examined>0,
    length(R.candidates,R.candidates_examined), !.

test(exhausted_input_is_not_a_timeout) :-
    sample_request(Q), put_dict(cantus,Q,[[c,0,4],[e,0,4],[d,0,4],[c,0,4]],Impossible),
    expert_generate(Impossible,R), R.stop==exhausted, R.candidates_examined=:=0.

test(state_and_random_restored_on_success_and_limit) :-
    sample_request(Q), getrand(RandomBefore),
    setup_call_cleanup(
        (nb_setval(musicomp_forced_opening,7), nb_setval(musicomp_contour,sentinel),
         nb_setval(musicomp_expert_pool,caller_value),
         nb_setval(musicomp_trace_enabled,caller_trace),
         nb_setval(musicomp_candidate_trace,caller_provenance),
         nb_setval(musicomp_trace_trial_stage,caller_stage)),
        (expert_generate(Q,_), getrand(RandomAfter), RandomBefore==RandomAfter,
         nb_getval(musicomp_forced_opening,7), nb_getval(musicomp_contour,sentinel),
         nb_getval(musicomp_expert_pool,caller_value),
         nb_getval(musicomp_trace_enabled,caller_trace),
         nb_getval(musicomp_candidate_trace,caller_provenance),
         nb_getval(musicomp_trace_trial_stage,caller_stage),
         put_dict(inference_limit,Q,1,Limited), expert_generate(Limited,R),
         R.stop==inference_limit, getrand(RandomAfterLimit), RandomBefore==RandomAfterLimit,
         nb_getval(musicomp_forced_opening,7), nb_getval(musicomp_contour,sentinel),
         nb_getval(musicomp_expert_pool,caller_value),
         nb_getval(musicomp_trace_enabled,caller_trace),
         nb_getval(musicomp_candidate_trace,caller_provenance),
         nb_getval(musicomp_trace_trial_stage,caller_stage)),
        (nb_delete(musicomp_forced_opening),nb_delete(musicomp_contour),nb_delete(musicomp_expert_pool),
         nb_delete(musicomp_trace_enabled),nb_delete(musicomp_candidate_trace),
         nb_delete(musicomp_trace_trial_stage))).

test(time_budget_restores_caller_state) :-
    sample_request(Q), getrand(Before),
    setup_call_cleanup(nb_setval(musicomp_forced_opening,7),
        (put_dict(time_limit_seconds,Q,0.000000001,Timed), expert_generate(Timed,R),
         R.stop==time_limit, getrand(After), Before==After,
         nb_getval(musicomp_forced_opening,7)),
        nb_delete(musicomp_forced_opening)).

test(state_restored_when_internal_search_throws) :-
    sample_request(Q), getrand(Before),
    setup_call_cleanup(nb_setval(musicomp_contour,sentinel),
        (catch(expert_isolated_search(major,Q.cantus,above,42,3,1000000,invalid,_,_),
               error(_,_),Caught=true),
         Caught==true, nb_getval(musicomp_contour,sentinel),
         getrand(After), Before==After),
        nb_delete(musicomp_contour)).

test(equal_scores_keep_all_candidates) :-
    sample_request(Q), put_dict(weights,Q,weights{contrary_motion:0,parallel_imperfect_run:0},Flat),
    expert_generate(Flat,R), length(R.candidates,3),
    forall(member(C,R.candidates),C.score=:=0).

test(musically_unsupported_cantus_is_invalid,
     [throws(error(domain_error(first_species_cantus,_),_))]) :-
    sample_request(Q), put_dict(cantus,Q,[[c,0,4],[d,0,4],[e,0,4]],Bad),
    expert_generate(Bad,_).

test(invalid_scale, [throws(error(type_error(oneof(_),dorian),_))]) :-
    sample_request(Q), put_dict(scale,Q,dorian,Bad), expert_generate(Bad,_).
test(invalid_weight, [throws(error(domain_error(nonnegative_weight,-1),_))]) :-
    sample_request(Q), put_dict(weights,Q,weights{contrary_motion: -1,parallel_imperfect_run:1},Bad),
    expert_generate(Bad,_).
test(missing_seed, [throws(error(existence_error(key,seed),_))]) :-
    sample_request(Q), del_dict(seed,Q,_,Bad), expert_generate(Bad,_).

:- end_tests(expert_search).
