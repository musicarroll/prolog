:- ensure_loaded('analyze.pl').
:- ensure_loaded('exceptions.pl').
:- use_module(library(time)).
:- use_module(library(random)).

% expert_generate(+Request,-Result)
% Returns a bounded, deterministically ranked sample of distinct complete
% first-species solutions. Scores are preferences, not probabilities.
expert_generate(Request,Result) :-
    must_be(dict,Request),
    expert_required(Request,profile,Profile), must_be(oneof([existing_first_species]),Profile),
    expert_required(Request,scale,Scale),
    must_be(oneof([major,minor,harmonic_minor,melodic_minor]),Scale),
    expert_required(Request,position,Position), must_be(oneof([above,below]),Position),
    expert_required(Request,cantus,Cantus), must_be(list,Cantus),
    ( length(Cantus,L), L>=3 -> true ; domain_error(first_species_cantus,Cantus) ),
    expert_cantus_request(Scale,Cantus,CantusMode,CantusSummary),
    expert_required(Request,seed,Seed), must_be(nonneg,Seed),
    expert_required(Request,candidate_limit,Limit), must_be(positive_integer,Limit),
    expert_required(Request,inference_limit,InferenceLimit), must_be(positive_integer,InferenceLimit),
    expert_required(Request,time_limit_seconds,TimeLimit), expert_finite_number(TimeLimit),
    ( TimeLimit>0 -> true ; domain_error(positive_time_limit,TimeLimit) ),
    expert_required(Request,weights,Weights), must_be(dict,Weights),
    expert_request_template(Request,L,TemplateSpec,TemplateSummary),
    expert_exception_request(Request,Scale,Position,L,Scopes),
    expert_weight(Weights,contrary_motion,ContraryWeight),
    expert_weight(Weights,parallel_imperfect_run,ParallelWeight),
    ( Scopes\=[] -> SearchSpec=exception(Cantus,TemplateSpec,Scopes,CantusMode)
    ; CantusMode == partial -> SearchSpec=partial(Cantus,TemplateSpec)
    ; SearchSpec=TemplateSpec ),
    expert_isolated_search(Scale,Cantus,Position,Seed,Limit,InferenceLimit,TimeLimit,
                           SearchSpec,Stop,Solutions),
    maplist(expert_rank_search_solution(Scale,Cantus,Position,ContraryWeight,ParallelWeight),Solutions,Scored0),
    ( Scopes\=[] -> maplist(expert_add_applied_exceptions(Scopes),Scored0,Scored)
    ; Scored=Scored0 ),
    expert_sort_candidates(Scored,Ranked), length(Solutions,Count),
    Result0 = search_result{profile:Profile,seed:Seed,stop:Stop,
                           candidate_limit:Limit,inference_limit:InferenceLimit,
                           time_limit_seconds:TimeLimit,candidates_examined:Count,
                           template:TemplateSummary,ranking_scope:sample_only,unscored_preferences:[shared_extreme_measure],
                           candidates:Ranked},
    ( CantusMode == partial -> put_dict(cantus_template,Result0,CantusSummary,Result1)
    ; Result1=Result0 ),
    ( Scopes\=[] -> put_dict(exception_scopes,Result1,Scopes,Result)
    ; Result=Result1 ).

% Fixed cantus requests retain their original validation and result shape.
expert_cantus_request(Scale,Cantus,Mode,Summary) :-
    ( ground(Cantus) ->
        maplist(expert_valid_note,Cantus), expert_valid_cantus(Scale,Cantus),
        Mode=fixed, Summary=none
    ; ( acyclic_term(Cantus), term_attvars(Cantus,[]) -> true
      ; domain_error(plain_note_cantus,Cantus) ),
      maplist(expert_template_slot,Cantus),
      expert_template_summary(Cantus,Summary), Mode=partial ).

% A template contains either fully specified notes or plain note variables.
% Repeated occurrences of the same variable require exactly the same note.
% The search copies the template, so it never binds variables in the request.
expert_request_template(Request,Length,Spec,Summary) :-
    ( get_dict(template,Request,Template) ->
        must_be(list,Template),
        ( length(Template,Length) -> true
        ; domain_error(template_length,Template) ),
        ( acyclic_term(Template), term_attvars(Template,[]) -> true
        ; domain_error(plain_note_template,Template) ),
        maplist(expert_template_slot,Template),
        expert_template_summary(Template,Summary),
        Spec=template(Template)
    ; Spec=none, Summary=template{mode:unconstrained,fixed_notes:[],open_groups:[]} ).
expert_template_summary(Template,Summary) :-
        term_variables(Template,Variables),
        findall(fixed{measure:I,note:Note},
                (nth1(I,Template,Note),nonvar(Note)),Fixed),
        findall(group{id:Index,measures:Measures},
                (nth1(Index,Variables,Variable),
                 findall(M,(nth1(M,Template,Slot),Slot==Variable),Measures)),Groups),
        Summary=template{mode:constrained,fixed_notes:Fixed,open_groups:Groups}.
expert_template_slot(Slot) :-
    ( var(Slot) -> true
    ; ground(Slot) -> expert_valid_note(Slot)
    ; domain_error(plain_note_template_slot,Slot) ).

% The same cantus preconditions used by first_species_base/4, checked before
% search so malformed or unsupported cantus lines are not called exhausted.
expert_valid_cantus(Scale,Cantus) :-
    Cantus=[Root|_], last(Cantus,Final),
    ( note_value(Root,V), note_value(Final,V),
      once(cantus_scale_notes(Cantus,Root,Scale)),
      check_scale_direction(Scale,Root,Cantus),
      append(_,[Penultimate,Final],Cantus),
      interval(Penultimate,Final,Step), memberchk(Step,[1,2]) -> true
    ; domain_error(first_species_cantus,Cantus) ).

expert_required(Dict,Key,Value) :-
    ( get_dict(Key,Dict,Value) -> true ; existence_error(key,Key) ).
expert_weight(Weights,Key,Weight) :-
    expert_required(Weights,Key,Weight), expert_finite_number(Weight),
    ( Weight>=0 -> true ; domain_error(nonnegative_weight,Weight) ).

expert_finite_number(Number) :-
    must_be(number,Number),
    ( float(Number), float_class(Number,Class), memberchk(Class,[infinite,nan]) ->
        domain_error(finite_number,Number)
    ; true ).

% Save and clear all current first-species search context, and restore it and
% the calling thread's random state on success, failure, or exception.
expert_search_keys([musicomp_forced_opening,musicomp_opening,musicomp_contour,
                    musicomp_sampling,musicomp_cooperative,musicomp_rhythmic_cantus,
                    musicomp_expert_pool,musicomp_trace_enabled,musicomp_candidate_trace,
                    musicomp_trace_trial_stage]).
expert_isolated_search(Scale,Cantus,Position,Seed,Limit,InferenceLimit,TimeLimit,Stop,Solutions) :-
    expert_isolated_search(Scale,Cantus,Position,Seed,Limit,InferenceLimit,TimeLimit,none,Stop,Solutions).
expert_isolated_search(Scale,Cantus,Position,Seed,Limit,InferenceLimit,TimeLimit,Template,Stop,Solutions) :-
    expert_search_keys(Keys), maplist(expert_save_key,Keys,Saved), getrand(RandomState),
    setup_call_cleanup(true,
        (maplist(expert_clear_key,Keys), nb_setval(musicomp_expert_pool,[]),
         nb_setval(musicomp_trace_enabled,true), set_random(seed(Seed)),
         expert_collect_with_limits(Scale,Cantus,Position,Limit,InferenceLimit,TimeLimit,Template,Stop),
         nb_getval(musicomp_expert_pool,Reversed), reverse(Reversed,Solutions)),
        (maplist(expert_clear_key,Keys), maplist(expert_restore_key,Saved), setrand(RandomState))).
expert_save_key(Key,Key-State) :-
    ( nb_current(Key,Value) -> State=present(Value) ; State=absent ).
expert_clear_key(Key) :- ( nb_current(Key,_) -> nb_delete(Key) ; true ).
expert_restore_key(Key-present(Value)) :- nb_setval(Key,Value).
expert_restore_key(_-absent).

expert_collect_with_limits(Scale,Cantus,Position,Limit,InferenceLimit,TimeLimit,Template,Stop) :-
    catch(catch(
        call_with_time_limit(TimeLimit,
            call_with_inference_limit(
                expert_collect(Scale,Cantus,Position,Limit,Template),InferenceLimit,InferenceStatus)),
        time_limit_exceeded,Stop=time_limit),
        expert_candidate_limit,Stop=candidate_limit),
    ( nonvar(Stop) -> true
    ; InferenceStatus==inference_limit_exceeded -> Stop=inference_limit
    ; Stop=exhausted ).

expert_collect(Scale,Cantus,Position,Limit,Template) :-
    ( expert_candidate_pair(Scale,Cantus,Position,Template,CompletedCantus,Candidate),
      ( nb_current(musicomp_candidate_trace,Trace) -> true
      ; Trace=provenance{source:unavailable} ),
      expert_clear_key(musicomp_candidate_trace),
      nb_getval(musicomp_expert_pool,Before),
      ( (Template=partial(_,_);Template=exception(_,_,_,partial)) -> Solution=solution(CompletedCantus,Candidate,Trace),
                                  Duplicate=solution(CompletedCantus,Candidate,_)
      ; Solution=solution(Candidate,Trace), Duplicate=solution(Candidate,_) ),
      ( memberchk(Duplicate,Before) -> true
      ; nb_setval(musicomp_expert_pool,[Solution|Before]),
        length(Before,PreviousCount),
        ( PreviousCount+1>=Limit -> throw(expert_candidate_limit) ; true ) ),
      fail
    ; true ).

expert_candidate_pair(Scale,_,Position,exception(Cantus,Template,Scopes,Mode),Completed,Candidate) :- !,
    copy_term(Cantus-Template,Completed-TemplateCopy),
    ( Mode==partial -> expert_complete_cantus(Scale,Completed) ; true ),
    expert_candidate_template_copied(TemplateCopy,Candidate),
    expert_exception_first_base(Scale,Completed,Position,Scopes,Candidate),
    nb_setval(musicomp_candidate_trace,provenance{source:scoped_exception_search}).

expert_candidate_pair(Scale,_,Position,partial(Cantus,Template),Completed,Candidate) :- !,
    copy_term(Cantus-Template,Completed-TemplateCopy),
    expert_complete_cantus(Scale,Completed),
    expert_candidate_template_copied(TemplateCopy,Candidate),
    ( nonvar(Candidate) -> expert_fixed_verticals(Completed,Scale,Position,Candidate)
    ; true ),
    % A fixed counterpoint can reject an incompatible cantus cheaply before
    % the sampled generator spends its budget on that impossible pair.
    ( ground(Candidate) -> once(first_species_base(Scale,Completed,Position,Candidate)),
                           once(counterpoint_extreme_relation(Completed,first,Candidate,_))
    ; true ),
    first_species(Scale,Completed,Position,Candidate).
expert_candidate_pair(Scale,Cantus,Position,Template,Cantus,Candidate) :-
    expert_candidate_template(Template,Candidate),
    first_species(Scale,Cantus,Position,Candidate).

% Copy both voices together above; do not copy the template again here, as
% variables may deliberately link positions in different voices.
expert_candidate_template_copied(none,_).
expert_candidate_template_copied(template(Template),Template).

% Check fixed notes against the same per-measure candidates as the generator.
% This avoids starting a full contour search for an impossible cantus/lock pair.
expert_fixed_verticals(Cantus,Scale,Position,Counterpoint) :-
    Cantus=[Root|_], length(Cantus,Length),
    expert_fixed_verticals(Cantus,Counterpoint,Root,Scale,Position,1,Length).
expert_fixed_verticals([],[],_,_,_,_,_).
expert_fixed_verticals([C|Cs],[P|Ps],Root,Scale,Position,Index,Length) :-
    ( nonvar(P) ->
        ( Index=:=1 -> Place=start
        ; Index=:=Length -> Place=end
        ; Index=:=Length-1 -> Place=penultimate
        ; Place=middle ),
        once(species_candidate(C,Root,Scale,Position,Place,P))
    ; true ),
    Next is Index+1,
    expert_fixed_verticals(Cs,Ps,Root,Scale,Position,Next,Length).

expert_complete_cantus(Scale,Cantus) :-
    Cantus=[Root|_], last(Cantus,Final),
    ( var(Root), nonvar(Final) -> note_value(Final,V), expert_value_note(V,Root)
    ; expert_cantus_note(Root) ),
    note_value(Root,RootValue),
    ( var(Final) -> expert_value_note(RootValue,Final)
    ; note_value(Final,RootValue) ),
    append(Middle,[Penultimate,Final],Cantus),
    maplist(expert_cantus_scale_slot(Root,Scale,middle),Middle),
    expert_cantus_scale_slot(Root,Scale,penultimate,Penultimate),
    interval(Penultimate,Final,Step), memberchk(Step,[1,2]),
    check_scale_direction(Scale,Root,Cantus).
expert_cantus_note(Note) :-
    ( var(Note) -> between(9,96,V), expert_value_note(V,Note)
    ; expert_valid_note(Note) ).
expert_value_note(Value,[Name,Acc,Oct]) :-
    Oct is Value div 12, PC is Value mod 12, canonical_pitch_class(PC,Name,Acc).
expert_cantus_scale_slot(Root,Scale,Place,Note) :-
    ( var(Note) -> note_value(Root,RootValue),
      between(0,87,Distance),
      ( Distance=:=0 -> Value=RootValue
      ; (Value is RootValue+Distance ; Value is RootValue-Distance) ),
      between(9,96,Value), expert_value_note(Value,Note)
    ; expert_valid_note(Note) ),
    once(species_scale_note(Note,Root,Scale,Place)).

expert_candidate_template(none,_).
expert_candidate_template(template(Template),Candidate) :- copy_term(Template,Candidate).

expert_rank_traced_candidate(Scale,Cantus,Position,CW,PW,solution(P,Trace),Candidate) :-
    expert_rank_candidate(Scale,Cantus,Position,CW,PW,P,Ranked),
    put_dict(provenance,Ranked,Trace,Candidate).
expert_rank_search_solution(Scale,_,Position,CW,PW,solution(C,P,Trace),Candidate) :- !,
    expert_rank_traced_candidate(Scale,C,Position,CW,PW,solution(P,Trace),Ranked),
    put_dict(cantus,Ranked,C,Candidate).
expert_rank_search_solution(Scale,Cantus,Position,CW,PW,Solution,Candidate) :-
    expert_rank_traced_candidate(Scale,Cantus,Position,CW,PW,Solution,Candidate).
expert_add_applied_exceptions(Scopes,Candidate,Updated) :-
    findall(E,(member(E,Scopes),member(F,Candidate.analysis.findings),
               F.rule==voice_crossing,expert_equal_data(F,E.finding)),Applied),
    put_dict(applied_exceptions,Candidate,Applied,Updated).

% The /6 form remains available to existing callers without scale context.
expert_rank_candidate(Cantus,Position,CW,PW,Counterpoint,Candidate) :-
    expert_analyze(Cantus,Counterpoint,Position,Report),
    expert_candidate_from_report(CW,PW,Counterpoint,Report,Candidate).
expert_rank_candidate(Scale,Cantus,Position,CW,PW,Counterpoint,Candidate) :-
    expert_analyze(Scale,Cantus,Counterpoint,Position,Report),
    expert_candidate_from_report(CW,PW,Counterpoint,Report,Candidate).
expert_candidate_from_report(CW,PW,Counterpoint,Report,Candidate) :-
    include(expert_rule_is(contrary_motion),Report.findings,Contrary), length(Contrary,NC),
    include(expert_rule_is(parallel_imperfect_run),Report.findings,Parallel), length(Parallel,NP),
    CScore is CW*NC, PScore is -PW*NP, Score is CScore+PScore,
    Candidate = candidate{counterpoint:Counterpoint,score:Score,
        contributions:[contribution{rule:contrary_motion,count:NC,weight:CW,score:CScore},
                       contribution{rule:parallel_imperfect_run,count:NP,weight:PW,score:PScore}],
        analysis:Report}.
expert_rule_is(Rule,Finding) :- get_dict(rule,Finding,Rule).
expert_sort_candidates(Candidates,Ranked) :-
    findall(Key-Candidate,(nth1(Index,Candidates,Candidate),Neg is -Candidate.score,
                           Key=Neg-Index),Pairs),
    keysort(Pairs,Sorted), pairs_values(Sorted,Ranked).
