:- use_module(library(http/json)).
:- use_module(library(readutil)).
:- ensure_loaded('search.pl').
:- ensure_loaded('explain.pl').
:- ensure_loaded('validate.pl').
:- ensure_loaded('second_species.pl').
:- ensure_loaded('third_species.pl').
:- ensure_loaded('fourth_species.pl').
:- initialization(ui_main,main).

% One JSON request per process; never interpret user input as Prolog source.
ui_main :-
    catch((json_read_dict(current_input,Request,[value_string_as(atom)]),
           (ui_dispatch(Request,Response) -> true ; throw(error(ui_request_failed,_)))),
          Error,(message_to_string(Error,Message),Response=_{ok:false,error:Message})),
    json_write_dict(current_output,Response,[width(0)]), nl.

ui_dispatch(Request,Response) :-
    get_dict(operation,Request,fifth_generate), !,
    get_dict(scale,Request,Scale), get_dict(cantus,Request,C), get_dict(position,Request,Position),
    get_dict(seed,Request,Seed), get_dict(candidate_limit,Request,Limit),
    must_be(oneof([major,minor,harmonic_minor,melodic_minor]),Scale),
    must_be(oneof([above,below]),Position), must_be(nonneg,Seed),
    must_be(integer,Limit), between(1,8,Limit), must_be(list,C),
    length(C,N), between(3,32,N), maplist(expert_valid_note,C), expert_valid_cantus(Scale,C),
    forall((member(Key,[template,locked,cantus_locked,allow_exceptions,exceptions]),get_dict(Key,Request,_)),
           domain_error(unsupported_fifth_species_option,Key)),
    set_random(seed(Seed)),
    ui_fifth_search(ui_fifth_collect(Scale,C,Position,Limit),Ranked,Stop),
    maplist(ui_fifth_candidate,Ranked,Candidates), nb_getval(fifth_ui_examined,Count),
    Response=_{ok:true,result:_{stop:Stop,candidates_examined:Count,candidates:Candidates}}.
ui_dispatch(Request,Response) :-
    get_dict(operation,Request,fifth_complete), !,
    get_dict(scale,Request,Scale), get_dict(cantus,Request,C), get_dict(position,Request,Position),
    get_dict(candidate_limit,Request,Limit), get_dict(measures,Request,JSON),
    get_dict(locked,Request,Locks), get_dict(cantus_locked,Request,CantusLocks),
    must_be(oneof([major,minor,harmonic_minor,melodic_minor]),Scale),
    must_be(oneof([above,below]),Position), must_be(integer,Limit), between(1,8,Limit),
    must_be(list,C), length(C,N), between(3,32,N), maplist(expert_valid_note,C),
    must_be(list,JSON), same_length(C,JSON), maplist(ui_fifth_read_measure,JSON,Measures),
    ( fifth_score_attacks(C,Measures,Attacks) -> true ; domain_error(fifth_species_rhythm_or_tie,JSON) ),
    ui_fifth_validate_locks(Attacks,Locks), ui_fifth_validate_locks(C,CantusLocks),
    ( (memberchk(false,Locks) ; memberchk(false,CantusLocks)) -> true
    ; domain_error(fifth_species_open_note,none) ),
    maplist(ui_template_slot,C,CantusLocks,CantusTemplate),
    (ground(CantusTemplate) -> expert_valid_cantus(Scale,CantusTemplate) ; true),
    ui_fifth_templates(Measures,Locks,none,Template,Written),
    Templates=completion(CantusTemplate,Template,Written),
    ui_fifth_search(ui_fifth_complete_collect(Scale,Position,Templates,C-Measures,Limit),Ranked,Stop),
    maplist(ui_fifth_completion_candidate,Ranked,Candidates), nb_getval(fifth_ui_examined,Count),
    Response=_{ok:true,result:_{stop:Stop,candidates_examined:Count,candidates:Candidates}}.
ui_dispatch(Request,Response) :-
    get_dict(operation,Request,fifth_export), !,
    get_dict(cantus,Request,C), get_dict(position,Request,Position), get_dict(measures,Request,JSON),
    must_be(oneof([above,below]),Position), must_be(list,C), length(C,N), between(3,32,N),
    maplist(expert_valid_note,C), must_be(list,JSON), same_length(C,JSON),
    maplist(ui_fifth_read_measure,JSON,Measures),
    (fifth_score_attacks(C,Measures,_) -> true ; domain_error(fifth_species_rhythm_or_tie,JSON)),
    setup_call_cleanup(tmp_file_stream(text,File,Stream),
        (close(Stream),write_fifth_species_xml(C,Measures,Position,File,piano),read_file_to_string(File,XML,[])),
        (catch(close(Stream),_,true),catch(delete_file(File),_,true))),
    Response=_{ok:true,musicxml:XML}.

ui_dispatch(Request,Response) :-
    get_dict(operation,Request,fourth_generate_cantus), !,
    (get_dict(template,Request,_) -> domain_error(unsupported_fourth_species_option,template) ; true),
    get_dict(scale,Request,Scale),get_dict(cantus,Request,C),get_dict(position,Request,Position),
    get_dict(measures,Request,JSON),get_dict(seed,Request,Seed),get_dict(candidate_limit,Request,Limit),
    must_be(oneof([major,minor,harmonic_minor,melodic_minor]),Scale),
    must_be(oneof([above,below]),Position),must_be(nonneg,Seed),must_be(integer,Limit),between(1,8,Limit),
    must_be(list,C),length(C,N),between(3,32,N),maplist(expert_valid_note,C),
    expert_fourth_exception_request(Request,Scale,Position,N,Scopes),
    must_be(list,JSON),same_length(C,JSON),maplist(ui_fourth_read_measure,JSON,P),
    (fourth_score_attacks(C,P,_) -> true ; domain_error(fourth_species_tie_structure,JSON)),
    PoolLimit is min(40,5*Limit),nb_setval(fourth_ui_pool,[]),
    catch(catch(call_with_time_limit(10,call_with_inference_limit(
        ui_fourth_cantus_collect(Scale,C,P,Position,Scopes,PoolLimit),100000000,Status)),
        time_limit_exceeded,Stop0=time_limit),fourth_ui_limit,Stop0=candidate_limit),
    (nonvar(Stop0) -> Stop=Stop0 ; Status==inference_limit_exceeded -> Stop=inference_limit ; Stop=exhausted),
    nb_getval(fourth_ui_pool,Reverse),reverse(Reverse,Lines),
    maplist(ui_fourth_cantus_candidate(Scale,Position,Scopes,P),Lines,Scored),expert_sort_candidates(Scored,Sorted),
    length(Sorted,Available),Take is min(Limit,Available),length(Candidates,Take),append(Candidates,_,Sorted),
    Response=_{ok:true,result:_{stop:Stop,candidates_examined:Available,candidate_pool_limit:PoolLimit,
        candidates:Candidates,ranking_scope:sample_only}}.
ui_dispatch(Request,Response) :-
    get_dict(operation,Request,fourth_complete), !,
    (get_dict(template,Request,_) -> domain_error(unsupported_fourth_species_option,template) ; true),
    get_dict(scale,Request,Scale),get_dict(cantus,Request,C),get_dict(position,Request,Position),
    get_dict(measures,Request,JSON),get_dict(locked,Request,Locks),get_dict(cantus_locked,Request,CLocks),
    get_dict(seed,Request,Seed),get_dict(candidate_limit,Request,Limit),
    must_be(oneof([major,minor,harmonic_minor,melodic_minor]),Scale),
    must_be(oneof([above,below]),Position),must_be(nonneg,Seed),must_be(integer,Limit),between(1,8,Limit),
    must_be(list,C),length(C,N),between(3,32,N),maplist(expert_valid_note,C),
    expert_fourth_exception_request(Request,Scale,Position,N,Scopes),
    must_be(list,JSON),same_length(C,JSON),maplist(ui_fourth_read_measure,JSON,P),
    (fourth_score_attacks(C,P,Attacks) -> true ; domain_error(fourth_species_tie_structure,JSON)),
    must_be(list,Locks),same_length(Attacks,Locks),must_be(list,CLocks),same_length(C,CLocks),
    maplist(ui_template_slot,C,CLocks,CT),ui_fourth_template(P,Locks,PT),
    (ground(CT) -> expert_valid_cantus(Scale,CT) ; true),
    set_random(seed(Seed)),nb_setval(fourth_ui_pool,[]),
    catch(catch(call_with_time_limit(10,call_with_inference_limit(
        ui_fourth_complete_collect(Scale,Position,CT,PT,Scopes,Limit),100000000,Status)),
        time_limit_exceeded,Stop0=time_limit),fourth_ui_limit,Stop0=candidate_limit),
    (nonvar(Stop0) -> Stop=Stop0 ; Status==inference_limit_exceeded -> Stop=inference_limit ; Stop=exhausted),
    nb_getval(fourth_ui_pool,Reverse),reverse(Reverse,Pairs),
    maplist(ui_fourth_pair(Scale,Position,Scopes),Pairs,Candidates),length(Candidates,Count),
    Response=_{ok:true,result:_{stop:Stop,candidates_examined:Count,candidates:Candidates}}.
ui_dispatch(Request,Response) :-
    get_dict(operation,Request,fourth_generate), !,
    get_dict(scale,Request,Scale),get_dict(cantus,Request,C),get_dict(position,Request,Position),
    get_dict(seed,Request,Seed),get_dict(candidate_limit,Request,Limit),
    must_be(oneof([major,minor,harmonic_minor,melodic_minor]),Scale),
    must_be(oneof([above,below]),Position),must_be(nonneg,Seed),
    must_be(integer,Limit),between(1,8,Limit),must_be(list,C),maplist(expert_valid_note,C),
    (length(C,N),N>=3 -> true ; domain_error(fourth_species_cantus,C)),
    expert_valid_cantus(Scale,C),
    forall((member(Key,[template]),get_dict(Key,Request,_)),
           domain_error(unsupported_fourth_species_option,Key)),
    expert_fourth_exception_request(Request,Scale,Position,N,Scopes),
    set_random(seed(Seed)),nb_setval(fourth_ui_pool,[]),
    catch(catch(call_with_time_limit(10,call_with_inference_limit(
        ui_fourth_collect(Scale,C,Position,Scopes,Limit),100000000,Status)),
        time_limit_exceeded,Stop0=time_limit),fourth_ui_limit,Stop0=candidate_limit),
    (nonvar(Stop0) -> Stop=Stop0 ; Status==inference_limit_exceeded -> Stop=inference_limit ; Stop=exhausted),
    nb_getval(fourth_ui_pool,Reverse),reverse(Reverse,Lines),
    maplist(ui_fourth_candidate(Scale,C,Position,Scopes),Lines,Candidates),length(Candidates,Count),
    Response=_{ok:true,result:_{stop:Stop,candidates_examined:Count,candidates:Candidates}}.
ui_dispatch(Request,Response) :-
    get_dict(operation,Request,fourth_annotate_crossing), !,
    get_dict(scale,Request,Scale),get_dict(cantus,Request,C),get_dict(measures,Request,JSON),
    get_dict(position,Request,Position),get_dict(measure,Request,Measure),get_dict(beat,Request,Beat),
    get_dict(rationale,Request,Reason),must_be(list,JSON),length(JSON,N),between(3,32,N),
    maplist(ui_fourth_read_measure,JSON,P),
    expert_fourth_annotate_crossing(Scale,Position,C,P,Measure,Beat,Reason,Exception),
    Response=_{ok:true,annotation:Exception}.
ui_dispatch(Request,Response) :-
    get_dict(operation,Request,fourth_validate_exceptions), !,
    get_dict(exceptions,Request,Items),must_be(list,Items),length(Items,Count),
    (Count=<32 -> true ; domain_error(exception_record_count,Count)),
    maplist(ui_validate_fourth_exception,Items,Verified),Response=_{ok:true,exceptions:Verified}.
ui_dispatch(Request,Response) :-
    get_dict(operation,Request,fourth_analyze), !,
    get_dict(scale,Request,Scale),get_dict(cantus,Request,C),get_dict(measures,Request,JSON),
    get_dict(position,Request,Position),must_be(list,JSON),length(JSON,N),between(3,32,N),
    maplist(ui_fourth_read_measure,JSON,P),expert_fourth_analyze(Scale,C,P,Position,Report),
    maplist(expert_fourth_explanation,Report.findings,Explanations),
    Response=_{ok:true,report:Report,explanations:Explanations}.
ui_dispatch(Request,Response) :-
    get_dict(operation,Request,fourth_export), !,
    get_dict(scale,Request,Scale),get_dict(cantus,Request,C),get_dict(measures,Request,JSON),
    get_dict(position,Request,Position),must_be(oneof([major,minor,harmonic_minor,melodic_minor]),Scale),
    must_be(oneof([above,below]),Position),must_be(list,C),maplist(expert_valid_note,C),
    must_be(list,JSON),length(JSON,N),(between(3,32,N) -> true ; domain_error(fourth_species_length,N)),
    maplist(ui_fourth_read_measure,JSON,Measures),
    (fourth_score_attacks(C,Measures,_) -> true ; domain_error(fourth_species_tie_structure,JSON)),
    setup_call_cleanup(tmp_file_stream(text,File,Stream),
        (close(Stream),write_fourth_species_xml(C,Measures,Position,File,piano),read_file_to_string(File,XML,[])),
        (catch(close(Stream),_,true),catch(delete_file(File),_,true))),
    Response=_{ok:true,musicxml:XML}.
ui_dispatch(Request,Response) :-
    get_dict(operation,Request,Operation),memberchk(Operation,[second_complete,third_complete]), !,
    (Operation==second_complete -> Species=second,Factor=2 ; Species=third,Factor=4),
    (Species==second -> Forbidden=[template,exceptions,allow_exceptions] ; Forbidden=[template]),
    forall((member(Key,Forbidden),get_dict(Key,Request,_)),
           domain_error(unsupported_completion_option,Key)),
    get_dict(scale,Request,Scale),get_dict(cantus,Request,C),get_dict(counterpoint,Request,P),
    get_dict(position,Request,Position),get_dict(seed,Request,Seed),get_dict(candidate_limit,Request,Limit),
    get_dict(locked,Request,Locks),
    (get_dict(cantus_locked,Request,CantusLocks) -> true
    ; same_length(C,CantusLocks),maplist(=(true),CantusLocks)),
    must_be(oneof([major,minor,harmonic_minor,melodic_minor]),Scale),
    must_be(oneof([above,below]),Position),must_be(nonneg,Seed),
    must_be(integer,Limit),between(1,8,Limit),
    must_be(list,C),must_be(list,P),must_be(list,Locks),must_be(list,CantusLocks),
    length(C,N),length(P,M),N>=3,M=:=Factor*(N-1)+1,
    (Species==third -> expert_third_exception_request(Request,Scale,Position,N,Scopes) ; Scopes=[]),
    same_length(P,Locks),same_length(C,CantusLocks),
    maplist(expert_valid_note,C),maplist(expert_valid_note,P),
    maplist(ui_template_slot,C,CantusLocks,CT),maplist(ui_template_slot,P,Locks,PT),
    (ground(CT) -> expert_valid_cantus(Scale,CT),CantusMode=fixed ; CantusMode=partial),
    (Species==second -> get_dict(weights,Request,Weights),
        expert_weight(Weights,contrary_motion,CW),expert_weight(Weights,parallel_imperfect_run,PW)
    ; CW=0,PW=0),
    set_random(seed(Seed)),nb_setval(ui_completion_pool,[]),
    catch(catch(call_with_time_limit(10,call_with_inference_limit(
        ui_completion_collect(Species,Scale,Position,CT,PT,Scopes,Limit),100000000,Status)),
        time_limit_exceeded,Stop0=time_limit),ui_completion_limit,Stop0=candidate_limit),
    (nonvar(Stop0) -> Stop=Stop0 ; Status==inference_limit_exceeded -> Stop=inference_limit ; Stop=exhausted),
    nb_getval(ui_completion_pool,Reverse),reverse(Reverse,Pairs),
    maplist(ui_completion_candidate(Species,CantusMode,Scale,Position,CW,PW,Scopes),Pairs,Candidates0),
    (Species==second -> expert_sort_candidates(Candidates0,Candidates) ; Candidates=Candidates0),
    length(Candidates,Count),Response=_{ok:true,result:_{stop:Stop,candidates_examined:Count,candidates:Candidates}}.
ui_dispatch(Request,Response) :-
    get_dict(operation,Request,third_generate), !,
    get_dict(scale,Request,Scale),get_dict(cantus,Request,C),get_dict(position,Request,Position),
    get_dict(seed,Request,Seed),get_dict(candidate_limit,Request,Limit),
    must_be(oneof([major,minor,harmonic_minor,melodic_minor]),Scale),
    must_be(oneof([above,below]),Position),must_be(nonneg,Seed),
    must_be(integer,Limit),between(1,8,Limit),
    must_be(list,C),maplist(expert_valid_note,C),expert_valid_cantus(Scale,C),
    forall((member(Key,[template]),get_dict(Key,Request,_)),
           domain_error(unsupported_third_species_option,Key)),
    length(C,N),expert_third_exception_request(Request,Scale,Position,N,Scopes),
    set_random(seed(Seed)),nb_setval(third_ui_pool,[]),
    catch(catch(call_with_time_limit(10,call_with_inference_limit(
        ui_third_collect(Scale,C,Position,Scopes,Limit),100000000,Status)),
        time_limit_exceeded,Stop0=time_limit),third_ui_limit,Stop0=candidate_limit),
    (nonvar(Stop0) -> Stop=Stop0 ; Status==inference_limit_exceeded -> Stop=inference_limit ; Stop=exhausted),
    nb_getval(third_ui_pool,Reverse),reverse(Reverse,Lines),
    maplist(ui_third_candidate(Scale,C,Position,Scopes),Lines,Candidates),length(Candidates,Count),
    Response=_{ok:true,result:_{stop:Stop,candidates_examined:Count,candidates:Candidates}}.
ui_dispatch(Request,Response) :-
    get_dict(operation,Request,third_analyze), !,
    get_dict(scale,Request,Scale),get_dict(cantus,Request,C),get_dict(counterpoint,Request,P),
    get_dict(position,Request,Position),expert_third_analyze(Scale,C,P,Position,Report),
    maplist(expert_third_explanation,Report.findings,Explanations),
    Response=_{ok:true,report:Report,explanations:Explanations}.
ui_dispatch(Request,Response) :-
    get_dict(operation,Request,third_annotate_crossing), !,
    get_dict(scale,Request,Scale),get_dict(cantus,Request,C),get_dict(counterpoint,Request,P),
    get_dict(position,Request,Position),get_dict(measure,Request,Measure),get_dict(beat,Request,Beat),
    get_dict(rationale,Request,Reason),
    expert_third_annotate_crossing(Scale,Position,C,P,Measure,Beat,Reason,Exception),
    Response=_{ok:true,annotation:Exception}.
ui_dispatch(Request,Response) :-
    get_dict(operation,Request,third_validate_exceptions), !,
    get_dict(exceptions,Request,Items),must_be(list,Items),length(Items,Count),
    (Count=<32 -> true ; domain_error(exception_record_count,Count)),
    maplist(ui_validate_third_exception,Items,Verified),Response=_{ok:true,exceptions:Verified}.
ui_dispatch(Request,Response) :-
    get_dict(operation,Request,third_export), !,
    get_dict(scale,Request,Scale),get_dict(cantus,Request,C),
    get_dict(counterpoint,Request,P),get_dict(position,Request,Position),
    must_be(oneof([major,minor,harmonic_minor,melodic_minor]),Scale),
    must_be(oneof([above,below]),Position),must_be(list,C),must_be(list,P),
    maplist(expert_valid_note,C),maplist(expert_valid_note,P),
    length(C,N),length(P,M),N>=3,M=:=4*N-3,
    setup_call_cleanup(tmp_file_stream(text,File,Stream),
        (close(Stream),write_third_species_xml(C,P,Position,File,piano),
         read_file_to_string(File,XML,[])),
        (catch(close(Stream),_,true),catch(delete_file(File),_,true))),
    Response=_{ok:true,musicxml:XML}.
ui_dispatch(Request,Response) :-
    get_dict(operation,Request,second_analyze), !,
    get_dict(scale,Request,Scale),get_dict(cantus,Request,C),
    get_dict(counterpoint,Request,P),get_dict(position,Request,Position),
    expert_second_validate(Scale,C,P,Position,Report,Validation),
    maplist(expert_second_explanation,Report.findings,Explanations),
    Response=_{ok:true,report:Report,validation:Validation,explanations:Explanations}.
ui_dispatch(Request,Response) :-
    get_dict(operation,Request,second_generate_cantus), !,
    ( get_dict(profile,Request,Profile) -> must_be(oneof([existing_second_species]),Profile) ; true ),
    forall((member(Key,[template,exceptions,allow_exceptions]),get_dict(Key,Request,_)),
           domain_error(unsupported_second_species_option,Key)),
    get_dict(scale,Request,Scale),get_dict(cantus,Request,C),
    get_dict(counterpoint,Request,P),get_dict(position,Request,Position),
    get_dict(seed,Request,Seed),get_dict(candidate_limit,Request,Limit),
    must_be(integer,Limit),between(1,8,Limit),get_dict(weights,Request,Weights),
    Query=request{scale:Scale,cantus:C,counterpoint:P,position:Position,seed:Seed,candidate_limit:Limit,
        inference_limit:100000000,time_limit_seconds:10,weights:Weights},
    expert_second_generate_cantus(Query,Result),Response=_{ok:true,result:Result}.
ui_dispatch(Request,Response) :-
    get_dict(operation,Request,second_generate), !,
    ( get_dict(profile,Request,Profile) -> must_be(oneof([existing_second_species]),Profile) ; true ),
    forall((member(Key,[template,exceptions,allow_exceptions]),get_dict(Key,Request,_)),
           domain_error(unsupported_second_species_option,Key)),
    get_dict(scale,Request,Scale),get_dict(cantus,Request,C),get_dict(position,Request,Position),
    get_dict(seed,Request,Seed),get_dict(candidate_limit,Request,Limit),
    must_be(integer,Limit),between(1,8,Limit),get_dict(weights,Request,Weights),
    Query=request{profile:existing_second_species,scale:Scale,cantus:C,position:Position,seed:Seed,candidate_limit:Limit,
        inference_limit:100000000,time_limit_seconds:10,weights:Weights},
    expert_second_generate(Query,Result),Response=_{ok:true,result:Result}.
ui_dispatch(Request,Response) :-
    get_dict(operation,Request,second_export), !,
    get_dict(scale,Request,Scale),get_dict(cantus,Request,C),
    get_dict(counterpoint,Request,P),get_dict(position,Request,Position),
    expert_second_analyze(Scale,C,P,Position,_),
    setup_call_cleanup(tmp_file_stream(text,File,Stream),
        (close(Stream),write_second_species_xml(C,P,Position,File,piano),
         read_file_to_string(File,XML,[])),
        (catch(close(Stream),_,true),catch(delete_file(File),_,true))),
    Response=_{ok:true,musicxml:XML}.
ui_dispatch(Request,Response) :-
    get_dict(operation,Request,analyze), !,
    get_dict(scale,Request,Scale), get_dict(cantus,Request,C),
    get_dict(counterpoint,Request,P), get_dict(position,Request,Position),
    expert_validate(Scale,C,P,Position,Validation), Report=Validation.analysis,
    maplist(expert_explained_finding,Report.findings,Explanations),
    Response=_{ok:true,report:Report,explanations:Explanations,validation:Validation}.
ui_dispatch(Request,Response) :-
    get_dict(operation,Request,replace), !,
    get_dict(scale,Request,Scale), get_dict(cantus,Request,C),
    get_dict(counterpoint,Request,P), get_dict(position,Request,Position),
    get_dict(measure,Request,Measure), get_dict(note,Request,Note),
    expert_evaluate_replacement(Scale,C,P,Position,Measure,Note,Evaluation),
    expert_validate(Scale,C,Evaluation.counterpoint,Position,Validation),
    Response=_{ok:true,evaluation:Evaluation,validation:Validation}.
ui_dispatch(Request,Response) :-
    get_dict(operation,Request,annotate_crossing), !,
    get_dict(scale,Request,Scale), get_dict(cantus,Request,C),
    get_dict(counterpoint,Request,P), get_dict(position,Request,Position),
    get_dict(measure,Request,Measure), get_dict(rationale,Request,Rationale),
    ( get_dict(origin,Request,Origin) ->
        expert_annotate_crossing(Scale,Position,C,P,Measure,Rationale,Origin,Annotation)
    ; expert_annotate_crossing(Scale,Position,C,P,Measure,Rationale,Annotation) ),
    Response=_{ok:true,annotation:Annotation}.
ui_dispatch(Request,Response) :-
    get_dict(operation,Request,validate_exceptions), !,
    get_dict(exceptions,Request,Items), must_be(list,Items),
    length(Items,Count), ( Count=<32 -> true ; domain_error(exception_record_count,Count) ),
    maplist(ui_validate_exception,Items,Verified),
    Response=_{ok:true,exceptions:Verified}.
ui_dispatch(Request,Response) :-
    get_dict(operation,Request,generate), !,
    ui_generate(Request,none,Response).
ui_dispatch(Request,Response) :-
    get_dict(operation,Request,complete), !,
    get_dict(cantus,Request,C), get_dict(counterpoint,Request,P), get_dict(locked,Request,Locks),
    must_be(list,C), must_be(list,P), must_be(list,Locks),
    ( same_length(C,P), same_length(P,Locks) -> true
    ; domain_error(ui_lock_lengths,Locks) ),
    ( get_dict(cantus_locked,Request,CantusLocks) -> true
    ; same_length(C,CantusLocks), maplist(=(true),CantusLocks) ),
    must_be(list,CantusLocks),
    ( same_length(C,CantusLocks) -> true ; domain_error(ui_lock_lengths,CantusLocks) ),
    maplist(expert_valid_note,C), maplist(expert_valid_note,P),
    maplist(ui_template_slot,C,CantusLocks,CantusTemplate),
    maplist(ui_template_slot,P,Locks,Template),
    put_dict(cantus,Request,CantusTemplate,OpenRequest),
    ui_generate(OpenRequest,template(Template),Response).
ui_dispatch(Request,Response) :-
    get_dict(operation,Request,export), !,
    get_dict(scale,Request,Scale), get_dict(cantus,Request,C),
    get_dict(counterpoint,Request,P), get_dict(position,Request,Position),
    % Validate the note representation and equal lengths; this is not a claim
    % of complete contrapuntal validity for user-supplied material.
    expert_analyze(Scale,C,P,Position,_),
    maplist(ui_whole_bar,C,CantusBars), maplist(ui_whole_bar,P,CounterBars),
    ( Position==above -> Upper=CounterBars, Lower=CantusBars
    ; Upper=CantusBars, Lower=CounterBars ),
    setup_call_cleanup(tmp_file_stream(text,File,Stream),
        (close(Stream),write_event_counterpoint_xml(Upper,Lower,File,piano),
         read_file_to_string(File,XML,[])),
        (catch(close(Stream),_,true),catch(delete_file(File),_,true))),
    Response=_{ok:true,musicxml:XML}.
ui_dispatch(_,_) :- domain_error(ui_operation,unknown).

ui_fifth_search(Collect,Ranked,Stop) :-
    nb_setval(fifth_ui_pool,[]),
    nb_setval(fifth_ui_examined,0),
    catch(catch(call_with_time_limit(10,call_with_inference_limit(
        Collect,100000000,Status)),time_limit_exceeded,Stop0=time_limit),
        fifth_ui_limit(Stop0),true),
    (nonvar(Stop0) -> Stop=Stop0 ; Status==inference_limit_exceeded -> Stop=inference_limit ; Stop=exhausted),
    nb_getval(fifth_ui_pool,Ranked).

ui_fifth_validate_locks(Notes,Locks) :-
    must_be(list,Locks), maplist(must_be(oneof([true,false])),Locks),
    (same_length(Notes,Locks) -> true ; domain_error(fifth_species_lock_count,Locks)).

% A tie stop reuses the preceding attack in both templates. The search uses
% canonical pitch names, and the result retains the spelling of locked notes.
ui_fifth_templates([],[],none,[],[]).
ui_fifth_templates([Bar|Bars],Locks,Pending,[Template|Templates],[Written|Writtens]) :-
    ui_fifth_bar_template(Bar,Locks,Pending,Template,Written,Remaining,Next),
    ui_fifth_templates(Bars,Remaining,Next,Templates,Writtens).

ui_fifth_bar_template([],Locks,Pending,[],[],Locks,Pending).
ui_fifth_bar_template([rest(Duration)|Events],Locks,none,
        [rest(Duration)|Template],[rest(Duration)|Written],Remaining,Next) :-
    ui_fifth_bar_template(Events,Locks,none,Template,Written,Remaining,Next).
ui_fifth_bar_template([note(_,Duration,stop)|Events],Locks,Pitch-Spelling,
        [note(Pitch,Duration,stop)|Template],[note(Spelling,Duration,stop)|Written],Remaining,Next) :-
    ui_fifth_bar_template(Events,Locks,none,Template,Written,Remaining,Next).
ui_fifth_bar_template([note(Note,Duration,Tie)|Events],[Lock|Locks],none,
        [note(Pitch,Duration,Tie)|Template],[note(Spelling,Duration,Tie)|Written],Remaining,Next) :-
    memberchk(Tie,[none,start]),
    (Lock==true -> Spelling=Note, note_value(Note,Value), expert_value_note(Value,Pitch)
    ; Spelling=Pitch),
    (Tie==start -> Pending=Pitch-Spelling ; Pending=none),
    ui_fifth_bar_template(Events,Locks,Pending,Template,Written,Remaining,Next).

% A quarter-rest cambiata spans two bars. The remaining bar types take their
% structural pitches from the first and last sounding events.
ui_fifth_skeleton_template([],[]).
ui_fifth_skeleton_template(
        [[rest(quarter),note(A,_,_),note(B,_,_),note(C,_,_)],
         [note(D,quarter,none),note(E,quarter,none),note(F,quarter,none),note(G,quarter,none)]|Bars],
        [[cross_cambiata(A,B,C)],[cross_cambiata_resolution(D,E,F,G)]|Skeleton]) :- !,
    ui_fifth_skeleton_template(Bars,Skeleton).
ui_fifth_skeleton_template([Bar|Bars],[SkeletonBar|Skeleton]) :-
    ui_fifth_skeleton_bar(Bar,SkeletonBar),
    ui_fifth_skeleton_template(Bars,Skeleton).

ui_fifth_skeleton_bar([note(Final,whole,none)],[Final]) :- !.
ui_fifth_skeleton_bar([rest(half),note(Weak,half,_)],[rest,Weak]) :- !.
ui_fifth_skeleton_bar([note(First,_,Tie)|Rest],[Strong,Weak]) :-
    last(Rest,note(Weak,_,_)),
    (Tie==stop -> Strong=tie(First) ; Strong=First).

ui_fifth_complete_collect(Scale,Position,Templates,Original,Limit) :-
    (call_nth(distinct(C-Written,
         (copy_term(Templates,completion(C,P,Written)),
          (ground(C) -> true ; expert_complete_cantus(Scale,C)),
          ui_fifth_skeleton_template(P,Skeleton),
          fifth_species_with_skeleton(Scale,C,Position,Skeleton,P),
          counterpoint_extreme_relation(C,fifth,P,_),
          C-Written \== Original)),Examined),
     ui_fifth_rank(C,P,Rank),
     ui_fifth_consider(Rank-(C-Written),Limit,Examined,Kept),
     % Completion keeps the rhythm, so every rhythmic return is the upper
     % bound on how many transposed returns any of its candidates can have.
     (length(Kept,Limit), last(Kept,rank(0,Count,Count)-_) -> throw(fifth_ui_limit(candidate_limit)) ; fail)
    ; true).

ui_fifth_completion_candidate(Rank-(Cantus-Measures),Candidate) :-
    ui_fifth_candidate(Rank-Measures,Base),
    put_dict(cantus,Base,Cantus,Candidate).

ui_fifth_collect(Scale,C,Position,Limit) :-
    (call_nth(fifth_species(Scale,C,Position,P),Examined),
     ui_fifth_rank(C,P,Rank),
     ui_fifth_consider(Rank-P,Limit,Examined,_),
     fail
    ; true).

% Rank unisons first, then rhythmic reuse, then exact melodic transposition.
ui_fifth_rank(Cantus,Measures,rank(Unisons,RhythmRank,TransposedRank)) :-
    voice_preference_penalty(interior_unison,Cantus,fifth,Measures,Unisons),
    fifth_motif_reuse_measures(Measures,Rhythmic,Transposed),
    length(Rhythmic,RhythmicCount), RhythmRank is -RhythmicCount,
    length(Transposed,TransposedCount), TransposedRank is -TransposedCount.

ui_fifth_consider(Candidate,Limit,Examined,Kept) :-
    nb_getval(fifth_ui_pool,Pool),
    append(Pool,[Candidate],WithCandidate), keysort(WithCandidate,Ranked),
    length(Ranked,Found), Count is min(Limit,Found),
    length(Kept,Count), append(Kept,_,Ranked),
    nb_setval(fifth_ui_pool,Kept),
    nb_setval(fifth_ui_examined,Examined),
    SampleLimit is max(12,4*Limit),
    (Examined =:= SampleLimit -> throw(fifth_ui_limit(sample_limit)) ; true).

ui_fifth_candidate(rank(Unisons,_,_)-Measures,
        _{measures:JSON,interior_unisons:Unisons,rhythmic_reuse_measures:Rhythmic,
          transposed_reuse_measures:Transposed}) :-
    fifth_motif_reuse_measures(Measures,Rhythmic,Transposed),
    maplist(ui_fifth_write_measure,Measures,JSON).
ui_fifth_write_measure(Measure,JSON) :- maplist(ui_fifth_write_event,Measure,JSON).
ui_fifth_write_event(rest(Duration),_{rest:Duration}).
ui_fifth_write_event(note(Pitch,Duration,Tie),_{pitch:Pitch,duration:Duration,tie:Tie}).
ui_fifth_read_measure(JSON,Measure) :- must_be(list,JSON), length(JSON,N), between(1,4,N),
    maplist(ui_fifth_read_event,JSON,Measure).
ui_fifth_read_event(Event,rest(Duration)) :-
    is_dict(Event), dict_pairs(Event,_,[rest-Duration]), !,
    must_be(oneof([quarter,half]),Duration).
ui_fifth_read_event(Event,note(Pitch,Duration,Tie)) :-
    must_be(dict,Event), dict_pairs(Event,_,[duration-Duration,pitch-Pitch,tie-Tie]),
    expert_valid_note(Pitch), must_be(oneof([eighth,quarter,half,whole]),Duration),
    must_be(oneof([none,start,stop]),Tie).

% A tied continuation shares the preparation's variable, so keeping or opening
% one attack always affects the full sounding note on both sides of the barline.
ui_fourth_template([[rest,First]|Bars],[Lock|Locks],[[rest,NewFirst]|NewBars]) :-
    ui_template_slot(First,Lock,NewFirst),ui_fourth_template_tail(Bars,NewFirst,Locks,NewBars).
ui_fourth_template_tail([[Last]],_,[Lock],[[NewLast]]) :- !,
    ui_template_slot(Last,Lock,NewLast).
ui_fourth_template_tail([[Strong,Weak],[Last]],_,[LS,LW,LL],[[NewStrong,NewWeak],[NewLast]]) :-
    Strong\=tie(_), !,ui_template_slot(Strong,LS,NewStrong),freeze(NewStrong,is_list(NewStrong)),
    ui_template_slot(Weak,LW,NewWeak),ui_template_slot(Last,LL,NewLast).
ui_fourth_template_tail([[tie(_),Weak]|Bars],Previous,[Lock|Locks],[[tie(Previous),NewWeak]|NewBars]) :-
    ui_template_slot(Weak,Lock,NewWeak),ui_fourth_template_tail(Bars,NewWeak,Locks,NewBars).
ui_fourth_complete_collect(Scale,Position,CT,PT,Scopes,Limit) :-
    (copy_term(CT-PT,C-P),(ground(C) -> true ; expert_complete_cantus(Scale,C)),
     ui_fourth_base(Scale,C,Position,Scopes,P),counterpoint_extreme_relation(C,fourth,P,_),
     nb_getval(fourth_ui_pool,Pool),
     (memberchk(C-P,Pool) -> true
     ; nb_setval(fourth_ui_pool,[C-P|Pool]),length(Pool,N),
       (N+1>=Limit -> throw(fourth_ui_limit) ; true)),fail
    ; true).
ui_fourth_base(Scale,C,Position,[],P) :- fourth_species_base(Scale,C,Position,P).
ui_fourth_base(Scale,C,Position,Scopes,P) :- Scopes\=[],expert_fourth_exception_base(Scale,C,Position,Scopes,P).
ui_fourth_pair(Scale,Position,Scopes,C-P,Candidate) :-
    ui_fourth_candidate(Scale,C,Position,Scopes,P,Base),put_dict(cantus,Base,C,Candidate).
ui_fourth_cantus_collect(Scale,C,P,Position,Scopes,Limit) :-
    (expert_fourth_cantus_candidate(Scale,C,P,Position,Scopes,Alternative),nb_getval(fourth_ui_pool,Pool),
     (memberchk(Alternative,Pool) -> true
     ; nb_setval(fourth_ui_pool,[Alternative|Pool]),length(Pool,N),
       (N+1>=Limit -> throw(fourth_ui_limit) ; true)),fail
    ; true).
ui_fourth_cantus_candidate(Scale,Position,Scopes,P,C,Candidate) :-
    ui_fourth_candidate(Scale,C,Position,Scopes,P,Base),length(Base.analysis.cantus_melody.findings,MelodyCount),
    Score is -3*(MelodyCount+Base.interior_unisons),
    put_dict(_{cantus:C,score:Score,melody_observations:MelodyCount},Base,Candidate).

% Collect distinct candidates incrementally and stop when the requested pool is full.
ui_fourth_collect(Scale,C,Position,Scopes,Limit) :-
    ( (Scopes=[] -> (between(1,40,_),sampled_contour(fourth,Scale,C,Position,P)
                    ; weighted_ordered_solutions(fourth,Scale,C,Position,P))
      ; expert_fourth_exception_base(Scale,C,Position,Scopes,P)),
      nb_getval(fourth_ui_pool,Pool),
      (memberchk(P,Pool) -> true
      ; nb_setval(fourth_ui_pool,[P|Pool]),length(Pool,N),
        (N+1>=Limit -> throw(fourth_ui_limit) ; true)),fail
    ; true ).
ui_fourth_candidate(Scale,C,Position,Scopes,P,_{measures:JSON,interior_unisons:Count,analysis:Report,explanations:Explanations,applied_exceptions:Applied}) :-
    maplist(ui_fourth_write_measure,P,JSON),
    voice_preference_penalty(interior_unison,C,fourth,P,Count),
    expert_fourth_analyze(Scale,C,P,Position,Report),
    maplist(expert_fourth_explanation,Report.findings,Explanations),
    findall(E,(member(E,Scopes),member(F,Report.findings),F.rule==voice_crossing,
      F.measures==[E.measure],F.beat=:=E.beat,F.cantus==E.cantus,F.counterpoint==E.counterpoint),Applied).

ui_validate_fourth_exception(E,Verified) :-
    must_be(dict,E),expert_required(E,scale,Scale),expert_required(E,position,Position),
    expert_required(E,source,Source),must_be(dict,Source),expert_required(Source,cantus,C),
    must_be(list,C),length(C,N),(N>=3,N=<32 -> true ; domain_error(exception_source_length,N)),
    expert_fourth_valid_exception(Scale,Position,N,E,Verified).
ui_fourth_write_measure(Measure,JSON) :- maplist(ui_fourth_write_event,Measure,JSON).
ui_fourth_write_event(rest,rest) :- !.
ui_fourth_write_event(tie(Note),_{tie:Note}) :- !.
ui_fourth_write_event(Note,Note).
ui_fourth_read_measure(JSON,Measure) :- must_be(list,JSON),maplist(ui_fourth_read_event,JSON,Measure).
ui_fourth_read_event(rest,rest) :- !.
ui_fourth_read_event(Event,tie(Note)) :-
    is_dict(Event), !,dict_pairs(Event,_,[tie-Note]),expert_valid_note(Note).
ui_fourth_read_event(Note,Note) :- expert_valid_note(Note).

ui_completion_collect(Species,Scale,Position,CT,PT,Scopes,Limit) :-
    ( copy_term(CT-PT,C-P),
      (ground(C) -> true ; expert_complete_cantus(Scale,C)),
      ui_completion_base(Species,Scale,C,Position,Scopes,P),
      counterpoint_extreme_relation(C,Species,P,_),
      nb_getval(ui_completion_pool,Pool),
      (memberchk(C-P,Pool) -> true
      ; nb_setval(ui_completion_pool,[C-P|Pool]),length(Pool,N),
        (N+1>=Limit -> throw(ui_completion_limit) ; true)),fail
    ; true ).
ui_completion_base(second,Scale,C,Position,_,P) :- second_species_base(Scale,C,Position,P).
ui_completion_base(third,Scale,C,Position,[],P) :- third_species_base(ordered,Scale,C,Position,P).
ui_completion_base(third,Scale,C,Position,Scopes,P) :- Scopes\=[],expert_third_exception_base(Scale,C,Position,Scopes,P).
ui_completion_candidate(second,partial,Scale,Position,CW,PW,_,C-P,Candidate) :- !,
    expert_second_rank_cantus(Scale,P,Position,CW,PW,C,Candidate).
ui_completion_candidate(second,fixed,Scale,Position,CW,PW,_,C-P,Candidate) :-
    expert_second_rank(Scale,C,Position,CW,PW,P,Base),put_dict(cantus,Base,C,Candidate).
ui_completion_candidate(third,_,Scale,Position,_,_,Scopes,C-P,Candidate) :-
    ui_third_candidate(Scale,C,Position,Scopes,P,Base),put_dict(cantus,Base,C,Candidate).

ui_third_collect(Scale,C,Position,Scopes,Limit) :-
    ( (Scopes=[] -> third_species(Scale,C,Position,P)
      ; expert_third_exception_base(Scale,C,Position,Scopes,P)),nb_getval(third_ui_pool,Pool),
      (memberchk(P,Pool) -> true
      ; nb_setval(third_ui_pool,[P|Pool]),length(Pool,N),
        (N+1>=Limit -> throw(third_ui_limit) ; true)),fail
    ; true ).
ui_third_candidate(Scale,C,Position,Scopes,P,Candidate) :-
    expert_third_analyze(Scale,C,P,Position,Report),
    maplist(expert_third_explanation,Report.findings,Explanations),
    findall(E,(member(E,Scopes),member(F,Report.findings),F.rule==voice_crossing,
               F.measures==[E.measure],F.beat=:=E.beat,F.cantus==E.cantus,F.counterpoint==E.counterpoint),Applied),
    Candidate=_{counterpoint:P,analysis:Report,explanations:Explanations,applied_exceptions:Applied}.

ui_validate_third_exception(E,Verified) :-
    must_be(dict,E),expert_required(E,scale,Scale),expert_required(E,position,Position),
    expert_required(E,source,Source),must_be(dict,Source),expert_required(Source,cantus,C),
    must_be(list,C),length(C,N),(N>=3,N=<32 -> true ; domain_error(exception_source_length,N)),
    expert_third_valid_exception(Scale,Position,N,E,Verified).

% Each false lock creates a fresh independent variable, never executable text.
ui_template_slot(Note,true,Note) :- !.
ui_template_slot(_,false,_) :- !.
ui_template_slot(_,Other,_) :- domain_error(ui_lock_flag,Other).

ui_validate_exception(Item,Verified) :-
    must_be(dict,Item), expert_required(Item,scale,Scale),
    must_be(oneof([major,minor,harmonic_minor,melodic_minor]),Scale),
    expert_required(Item,position,Position), must_be(oneof([above,below]),Position),
    expert_required(Item,source,Source), must_be(dict,Source),
    expert_required(Source,cantus,Cantus), must_be(list,Cantus), length(Cantus,Length),
    ( Length>=3, Length=<32 -> true ; domain_error(exception_source_length,Length) ),
    expert_valid_crossing_exception(Scale,Position,Length,Item,Verified).

ui_generate(Request,TemplateSpec,Response) :-
    get_dict(scale,Request,Scale), get_dict(cantus,Request,C),
    get_dict(position,Request,Position), get_dict(seed,Request,Seed),
    get_dict(candidate_limit,Request,Limit), must_be(integer,Limit), between(1,8,Limit),
    get_dict(weights,Request,Weights),
    ( TemplateSpec=template(Template) -> Inferences=100000000, Time=10
    ; Inferences=10000000, Time=5 ),
    Query0=request{profile:existing_first_species,scale:Scale,cantus:C,position:Position,
                   seed:Seed,candidate_limit:Limit,inference_limit:Inferences,
                   time_limit_seconds:Time,weights:Weights},
    ( TemplateSpec=template(Template) -> put_dict(template,Query0,Template,Query1)
    ; Query1=Query0 ),
    ( get_dict(allow_exceptions,Request,true) ->
        get_dict(exceptions,Request,Scopes),
        put_dict(_{allow_exceptions:true,exceptions:Scopes},Query1,Query)
    ; Query=Query1 ),
    expert_generate(Query,Result),
    maplist(ui_candidate,Result.candidates,Candidates),
    put_dict(candidates,Result,Candidates,Presented),
    Response=_{ok:true,result:Presented}.

ui_candidate(Candidate,Presented) :-
    maplist(expert_explained_finding,Candidate.analysis.findings,Explanations),
    expert_explain_provenance(Candidate.provenance,SearchExplanation),
    put_dict(_{explanations:Explanations,provenance_explanation:SearchExplanation},
             Candidate,Presented).

ui_whole_bar(Pitch,[note(Pitch,whole,none)]).
