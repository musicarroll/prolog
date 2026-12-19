:- begin_tests(expert_provenance).
:- ensure_loaded('../expert/search.pl').
:- ensure_loaded('../expert/explain.pl').
:- use_module(library(solution_sequences)).

fixture([[c,0,4],[b,0,3],[c,0,4],[d,0,4],
         [c,0,4],[e,0,4],[d,0,4],[c,0,4]]).
request(C,request{profile:existing_first_species,scale:major,position:above,
    cantus:C,seed:42,candidate_limit:4,inference_limit:10000000,time_limit_seconds:5,
    weights:weights{contrary_motion:1,parallel_imperfect_run:2}}).

% Check the recorded target and realized opening directly against the music;
% the drawn opening is not assumed to equal the one ultimately used.
test(sampled_traces_match_actual_candidates) :-
    fixture(C), request(C,Q), expert_generate(Q,R), R.stop==candidate_limit,
    forall(member(Candidate,R.candidates),
        (T=Candidate.provenance, T.source==sampled_contour,
         between(1,40,T.sample_attempt), memberchk(T.opening_drawn,[0,7,12]),
         C=[First|_], Candidate.counterpoint=[VoiceFirst|_],
         interval(First,VoiceFirst,T.opening_realized),
         nth1(T.target_measure,Candidate.counterpoint,Target),
         maplist(note_value,Candidate.counterpoint,Values), note_value(Target,TargetValue),
         (T.curve==up -> max_list(Values,TargetValue) ; min_list(Values,TargetValue)),
         T.target_verified==true,
         memberchk(T.trial_stage,[zero_parallel_penalty,target_only]),
         (T.trial_stage==zero_parallel_penalty ->
             voice_preference_penalty(parallel_imperfects,C,first,Candidate.counterpoint,0)
         ; true),
         once(counterpoint_extreme_relation(C,first,Candidate.counterpoint,Relation)),
         T.extreme_measure_relation==Relation,
         expert_explain_provenance(T,Text), sub_atom(Text,_,_,_,'Randomized attempt'))).

test(recording_does_not_change_seeded_candidate_set) :-
    fixture(C), request(C,Q), getrand(Saved),
    setup_call_cleanup(true,
        (set_random(seed(42)), once(findnsols(4,P,first_species(major,C,above,P),Original)),
         expert_generate(Q,R), findall(P,(member(X,R.candidates),P=X.counterpoint),Traced),
         length(Original,4), sort(Original,A), sort(Traced,B), A==B),
        setrand(Saved)).

test(ordered_stream_trace_records_real_phase_and_opening) :-
    fixture(C), expert_search_keys(Keys), maplist(expert_save_key,Keys,Saved), getrand(Random),
    setup_call_cleanup(true,
        (maplist(expert_clear_key,Keys), nb_setval(musicomp_trace_enabled,true),
         set_random(seed(42)),
         once(weighted_opening_phase(separate,first,major,C,above,P)),
         nb_getval(musicomp_candidate_trace,T), T.source==ordered_search,
         T.extreme_measure_phase==separate, T.target_status==not_recorded,
         C=[First|_], P=[VoiceFirst|_], interval(First,VoiceFirst,T.opening_stream),
         once(counterpoint_extreme_relation(C,first,P,separate)),
         expert_explain_provenance(T,Text),once(sub_atom(Text,_,_,_,'not recorded'))),
        (maplist(expert_clear_key,Keys),maplist(expert_restore_key,Saved),setrand(Random))).

test(ordered_fallback_is_recorded_in_expert_generation) :-
    fixture(C), request(C,Q),
    put_dict(_{candidate_limit:50,inference_limit:100000000,time_limit_seconds:10},Q,Wide),
    expert_generate(Wide,R),
    include(expert_ordered_candidate,R.candidates,Ordered), Ordered=[_|_],
    forall(member(Candidate,Ordered),
        (T=Candidate.provenance, T.target_status==not_recorded,
         C=[First|_], Candidate.counterpoint=[VoiceFirst|_],
         interval(First,VoiceFirst,T.opening_stream),
         once(counterpoint_extreme_relation(C,first,Candidate.counterpoint,Relation)),
         T.extreme_measure_phase==Relation)).
expert_ordered_candidate(Candidate) :- Candidate.provenance.source==ordered_search.

test(ordinary_generation_does_not_overwrite_trace_when_disabled) :-
    fixture(C), expert_search_keys(Keys), maplist(expert_save_key,Keys,Saved), getrand(Random),
    setup_call_cleanup(true,
        (maplist(expert_clear_key,Keys), nb_setval(musicomp_candidate_trace,sentinel),
         set_random(seed(42)),once(first_species(major,C,above,_)),
         nb_getval(musicomp_candidate_trace,sentinel)),
        (maplist(expert_clear_key,Keys),maplist(expert_restore_key,Saved),setrand(Random))).

:- end_tests(expert_provenance).
