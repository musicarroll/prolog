:- ensure_loaded('search.pl').

% Initial second-species analysis: one cantus whole note against two
% counterpoint half notes, followed by one whole note in each voice.
expert_second_analyze(Scale,Cantus,Counterpoint,Position,Report) :-
    must_be(oneof([major,minor,harmonic_minor,melodic_minor]),Scale),
    must_be(oneof([above,below]),Position),
    must_be(list,Cantus), must_be(list,Counterpoint),
    ( ground(Cantus-Counterpoint) -> true ; instantiation_error(Cantus-Counterpoint) ),
    length(Cantus,Length), length(Counterpoint,CounterLength),
    ( Length>=3, CounterLength=:=2*Length-1 -> true
    ; domain_error(second_species_line_lengths,Cantus-Counterpoint) ),
    maplist(expert_valid_note,Cantus), maplist(expert_valid_note,Counterpoint),
    findall(F,expert_second_finding(Cantus,Counterpoint,Position,F),Findings),
    expert_cantus_melody_assessment(Scale,Cantus,Melody),
    Report=report{profile:existing_second_species,scale:Scale,coverage:partial,
        evaluated_rules:[weak_dissonance,downbeat_perfect,voice_crossing],
        not_evaluated:[other_second_species_rules,other_preferences],findings:Findings,
        cantus_melody:Melody}.

expert_second_finding(C,P,_,Finding) :-
    length(C,Length), Last is Length-1, between(1,Last,I),
    DownIndex is 2*I-1, WeakIndex is 2*I, NextIndex is 2*I+1,
    nth1(I,C,CNote), nth1(DownIndex,P,Down),nth1(WeakIndex,P,Weak),nth1(NextIndex,P,Next),
    \+ second_passing_rule(CNote,Down,Weak,Next),
    Finding=finding{rule:weak_dissonance,severity:hard,status:violation,measures:[I],
        cantus:CNote,counterpoint:[Down,Weak,Next],beat:2}.
expert_second_finding(C,P,_,Finding) :-
    length(C,Length), Last is Length-1, between(1,Last,I), J is I+1,
    A is 2*I-1, B is 2*J-1, nth1(I,C,C1),nth1(J,C,C2),nth1(A,P,P1),nth1(B,P,P2),
    \+ second_species_downbeat_rule(C1,C2,P1,P2),
    Finding=finding{rule:downbeat_perfect,severity:hard,status:violation,measures:[I,J],
        cantus:[C1,C2],counterpoint:[P1,P2]}.
expert_second_finding(C,P,Position,Finding) :-
    length(C,Length),between(1,Length,I),nth1(I,C,CNote),
    ( I=:=Length -> Index is 2*I-1, Beat=1
    ; member(Beat,[1,2]), Index is 2*I-2+Beat ),
    nth1(Index,P,PNote),note_value(CNote,CV),note_value(PNote,PV),
    (Position==above -> PV<CV ; PV>CV),
    Finding=finding{rule:voice_crossing,severity:hard,status:violation,measures:[I],
        beat:Beat,cantus:CNote,counterpoint:PNote,position:Position}.

expert_second_explanation(F,_{finding:F,text:Text}) :-
    ( F.rule==weak_dissonance ->
        F.measures=[A],format(string(Text),'Measure ~d, beat 2: the dissonance is not a stepwise passing tone.',[A])
    ; F.rule==downbeat_perfect ->
        F.measures=[A,B],format(string(Text),'Measures ~d–~d: the downbeats violate the perfect-interval motion rule.',[A,B])
    ; F.measures=[A],format(string(Text),'Measure ~d, beat ~d: the counterpoint crosses the cantus.',[A,F.beat]) ).

% Exact existing engine checks are separate from the partial finding catalog.
expert_second_validate(Scale,C,P,Position,Report,Validation) :-
    expert_second_analyze(Scale,C,P,Position,Report),maplist(canonical_note,P,Canonical),
    expert_search_keys(Keys),maplist(expert_save_key,Keys,Saved),
    setup_call_cleanup(maplist(expert_clear_key,Keys),
        ( (once((second_species_base(Scale,C,Position,Canonical),
                 counterpoint_extreme_relation(C,second,Canonical,_))) -> Sounding=accepted ; Sounding=rejected),
          (P==Canonical -> Exact=Sounding ; Exact=rejected) ),
        (maplist(expert_clear_key,Keys),maplist(expert_restore_key,Saved))),
    Validation=validation{profile:existing_second_species,sounding_pitch_result:Sounding,
                          exact_generator_result:Exact}.

expert_second_generate(Request,Result) :-
    must_be(dict,Request),
    ( get_dict(profile,Request,Profile) -> must_be(oneof([existing_second_species]),Profile) ; true ),
    forall((member(Key,[template,exceptions,allow_exceptions]),get_dict(Key,Request,_)),
           domain_error(unsupported_second_species_option,Key)),
    expert_required(Request,scale,Scale),must_be(oneof([major,minor,harmonic_minor,melodic_minor]),Scale),
    expert_required(Request,position,Position),must_be(oneof([above,below]),Position),
    expert_required(Request,cantus,C),must_be(list,C),
    (ground(C) -> true ; instantiation_error(C)),
    (length(C,L),L>=3 -> true ; domain_error(second_species_cantus,C)),
    maplist(expert_valid_note,C),
    catch(expert_valid_cantus(Scale,C),error(domain_error(first_species_cantus,_),_),
          domain_error(second_species_cantus,C)),
    expert_required(Request,seed,Seed),must_be(nonneg,Seed),
    expert_required(Request,candidate_limit,Limit),must_be(positive_integer,Limit),
    expert_required(Request,inference_limit,InferenceLimit),must_be(positive_integer,InferenceLimit),
    expert_required(Request,time_limit_seconds,Time),expert_finite_number(Time),
    (Time>0 -> true ; domain_error(positive_time_limit,Time)),
    expert_required(Request,weights,Weights),must_be(dict,Weights),
    expert_weight(Weights,contrary_motion,CW),expert_weight(Weights,parallel_imperfect_run,PW),
    expert_search_keys(K0),Keys=[musicomp_second_pool|K0],maplist(expert_save_key,Keys,Saved),getrand(Random),
    setup_call_cleanup(true,
      (maplist(expert_clear_key,Keys),nb_setval(musicomp_second_pool,[]),set_random(seed(Seed)),
       expert_second_collect_limited(Scale,C,Position,Limit,InferenceLimit,Time,Stop),
       nb_getval(musicomp_second_pool,Reverse),reverse(Reverse,Solutions)),
      (maplist(expert_clear_key,Keys),maplist(expert_restore_key,Saved),setrand(Random))),
    maplist(expert_second_rank(Scale,C,Position,CW,PW),Solutions,Scored),
    expert_sort_candidates(Scored,Ranked),length(Solutions,Count),
    Result=search_result{profile:existing_second_species,seed:Seed,stop:Stop,
        candidate_limit:Limit,inference_limit:InferenceLimit,time_limit_seconds:Time,
        candidates_examined:Count,ranking_scope:sample_only,
        unscored_preferences:[shared_extreme_measure],candidates:Ranked}.
expert_second_collect_limited(Scale,C,Position,Limit,InferenceLimit,Time,Stop) :-
    catch(catch(call_with_time_limit(Time,call_with_inference_limit(
        expert_second_collect(Scale,C,Position,Limit),InferenceLimit,Status)),
        time_limit_exceeded,Stop=time_limit),expert_candidate_limit,Stop=candidate_limit),
    (nonvar(Stop) -> true ; Status==inference_limit_exceeded -> Stop=inference_limit ; Stop=exhausted).
expert_second_collect(Scale,C,Position,Limit) :-
    ( second_species(Scale,C,Position,P),nb_getval(musicomp_second_pool,Pool),
      (memberchk(P,Pool) -> true
      ; nb_setval(musicomp_second_pool,[P|Pool]),length(Pool,N),
        (N+1>=Limit -> throw(expert_candidate_limit) ; true)),fail
    ; true ).
expert_second_rank(Scale,C,Position,CW,PW,P,Candidate) :-
    expert_second_analyze(Scale,C,P,Position,Report),
    maplist(expert_second_explanation,Report.findings,Explanations),
    expert_second_downbeats(P,Downbeats),
    findall(1,(expert_transition(C,Downbeats,_,_,_,_,_,DC,DP,_,_),DC*DP<0),Contraries),
    length(Contraries,NC),voice_preference_penalty(parallel_imperfects,C,second,P,NP),
    CS is CW*NC,PS is -PW*NP,Score is CS+PS,
    Candidate=candidate{counterpoint:P,score:Score,analysis:Report,explanations:Explanations,
      contributions:[contribution{rule:contrary_motion,count:NC,weight:CW,score:CS},
                     contribution{rule:parallel_imperfect_run,count:NP,weight:PW,score:PS}],
      provenance:provenance{source:unavailable},
      provenance_explanation:'Detailed second-species search provenance is not recorded.'}.
expert_second_downbeats([Final],[Final]) :- !.
expert_second_downbeats([Down,_|Rest],[Down|Downbeats]) :- expert_second_downbeats(Rest,Downbeats).

% Generate cantus alternatives for a fixed second-species counterpoint. The
% source cantus supplies the tonic, length, and the line to omit from results.
expert_second_generate_cantus(Request,Result) :-
    must_be(dict,Request),
    ( get_dict(profile,Request,Profile) -> must_be(oneof([existing_second_species]),Profile) ; true ),
    forall((member(Key,[template,exceptions,allow_exceptions]),get_dict(Key,Request,_)),
           domain_error(unsupported_second_species_option,Key)),
    expert_required(Request,scale,Scale),must_be(oneof([major,minor,harmonic_minor,melodic_minor]),Scale),
    expert_required(Request,position,Position),must_be(oneof([above,below]),Position),
    expert_required(Request,cantus,Source),must_be(list,Source),
    expert_required(Request,counterpoint,P),must_be(list,P),
    (ground(Source-P) -> true ; instantiation_error(Source-P)),
    length(Source,Length),length(P,PLength),
    (Length>=3, PLength=:=2*Length-1 -> true ; domain_error(second_species_line_lengths,Source-P)),
    maplist(expert_valid_note,Source),maplist(expert_valid_note,P),
    expert_required(Request,seed,Seed),must_be(nonneg,Seed),
    expert_required(Request,candidate_limit,Limit),must_be(positive_integer,Limit),
    expert_required(Request,inference_limit,InferenceLimit),must_be(positive_integer,InferenceLimit),
    expert_required(Request,time_limit_seconds,Time),expert_finite_number(Time),
    (Time>0 -> true ; domain_error(positive_time_limit,Time)),
    expert_required(Request,weights,Weights),must_be(dict,Weights),
    expert_weight(Weights,contrary_motion,CW),expert_weight(Weights,parallel_imperfect_run,PW),
    PoolLimit is min(40,Limit*5),
    expert_search_keys(K0),Keys=[musicomp_second_pool|K0],maplist(expert_save_key,Keys,Saved),getrand(Random),
    setup_call_cleanup(true,
      (maplist(expert_clear_key,Keys),nb_setval(musicomp_second_pool,[]),set_random(seed(Seed)),
       catch(catch(call_with_time_limit(Time,call_with_inference_limit(
          expert_second_cantus_collect(Scale,Source,P,Position,PoolLimit),InferenceLimit,Status)),
          time_limit_exceeded,Stop0=time_limit),expert_candidate_limit,Stop0=candidate_limit),
       (nonvar(Stop0) -> Stop=Stop0 ; Status==inference_limit_exceeded -> Stop=inference_limit ; Stop=exhausted),
       nb_getval(musicomp_second_pool,Reverse),reverse(Reverse,Solutions)),
      (maplist(expert_clear_key,Keys),maplist(expert_restore_key,Saved),setrand(Random))),
    maplist(expert_second_rank_cantus(Scale,P,Position,CW,PW),Solutions,Scored),
    expert_sort_candidates(Scored,Sorted),length(Solutions,Count),
    length(Sorted,Available),Take is min(Limit,Available),length(Ranked,Take),append(Ranked,_,Sorted),
    Result=search_result{profile:existing_second_species,seed:Seed,stop:Stop,
        candidate_limit:Limit,inference_limit:InferenceLimit,time_limit_seconds:Time,
        candidates_examined:Count,candidate_pool_limit:PoolLimit,ranking_scope:sample_only,
        unscored_preferences:[shared_extreme_measure],candidates:Ranked}.
expert_second_cantus_collect(Scale,Source,P,Position,Limit) :-
    ( expert_second_cantus_candidate(Scale,Source,P,Position,C),
      nb_getval(musicomp_second_pool,Pool),
      (memberchk(C,Pool) -> true
      ; nb_setval(musicomp_second_pool,[C|Pool]),length(Pool,N),
        (N+1>=Limit -> throw(expert_candidate_limit) ; true)),fail
    ; true ).
expert_second_cantus_candidate(Scale,Source,P,Position,C) :-
    Source=[Root|_],length(Source,Length),length(C,Length),C=[Root|_],last(C,Final),
    canonical_note(Root,CanonicalRoot),
    (var(Final) -> Final=CanonicalRoot ; note_value(Final,V),note_value(Root,V)),
    expert_second_cantus_bars(C,P,Root,Scale,Position,none,none),
    check_scale_direction(Scale,Root,C),
    \+ maplist(expert_same_pitch,C,Source),
    once((second_species_base(Scale,C,Position,P),counterpoint_extreme_relation(C,second,P,_))).
expert_same_pitch(A,B) :- note_value(A,V),note_value(B,V).
expert_second_cantus_bars([Final],[Last],Root,Scale,Position,previous(PC,PD,PW),PreviousLeap) :-
    species_candidate(Final,Root,Scale,Position,end,Last),
    interval(PC,Final,Step),memberchk(Step,[1,2]),
    species_transition(PC,Final,PW,Last,PreviousLeap,_),
    second_species_downbeat_rule(PC,Final,PD,Last),second_cadence(PC,Final,PW,Last,Root).
expert_second_cantus_bars([C,Next|Cs],[Down,Weak,NextDown|Ps],Root,Scale,Position,Previous,PreviousLeap) :-
    (Previous==none -> Place=start ; Place=middle),
    (Cs=[] -> WeakPlace=penultimate ; WeakPlace=middle),
    expert_second_cantus_downbeat(C,Down,Root,Scale,Position,Place),
    once(species_scale_note(C,Root,Scale,WeakPlace)),
    ( Previous=previous(PC,PD,PW) ->
        species_transition(PC,C,PW,Down,PreviousLeap,DownLeap),
        second_species_downbeat_rule(PC,C,PD,Down)
    ; DownLeap=none ),
    second_weak_candidate(C,Root,Scale,Position,WeakPlace,Weak),
    species_transition(C,C,Down,Weak,DownLeap,WeakLeap),
    second_passing_rule(C,Down,Weak,NextDown),
    expert_second_cantus_bars([Next|Cs],[NextDown|Ps],Root,Scale,Position,
                              previous(C,Down,Weak),WeakLeap).
expert_second_cantus_downbeat(C,Down,Root,Scale,Position,Place) :-
    ( nonvar(C) -> species_candidate(C,Root,Scale,Position,Place,Down)
    ; note_value(Down,Value),species_distance(Place,Position,Distance),Distance=<16,
      (Position==above -> CV is Value-Distance ; CV is Value+Distance),
      between(9,96,CV),expert_value_note(CV,C),
      species_candidate(C,Root,Scale,Position,Place,Down) ).
expert_second_rank_cantus(Scale,P,Position,CW,PW,C,Candidate) :-
    expert_second_rank(Scale,C,Position,CW,PW,P,Base),
    Assessment=Base.analysis.cantus_melody,
    length(Assessment.findings,Count),Penalty is -3*Count,Score is Base.score+Penalty,
    append(Base.contributions,[contribution{rule:cantus_melody,count:Count,weight:3,score:Penalty}],Contributions),
    put_dict(_{cantus:C,score:Score,contributions:Contributions,cantus_melody:Assessment,provenance:provenance{source:ordered_cantus},
        provenance_explanation:'The cantus came from an ordered bounded search with the counterpoint fixed.'},Base,Candidate).

% These soft observations do not assert complete cantus validity or exclude
% candidates. Leap recovery requires an opposite step after a fourth or more.
expert_cantus_melody_assessment(Scale,C,Assessment) :-
    findall(F,expert_cantus_melody_finding(Scale,C,F),Findings),
    Assessment=cantus_melody{coverage:partial,findings:Findings,
        not_evaluated:[notated_interval_quality,complete_isometric_profile]}.
expert_cantus_melody_finding(_,C,F) :-
    \+ isometric_range_within(C),length(C,N),numlist(1,N,Measures),
    F=melody_finding{rule:range,measures:Measures,text:'The cantus spans more than an octave.'}.
expert_cantus_melody_finding(_,C,F) :-
    \+ single_highest(C),maplist(note_value,C,Values),max_list(Values,Max),
    findall(I,nth1(I,Values,Max),Measures),
    F=melody_finding{rule:repeated_highest,measures:Measures,text:'The highest pitch occurs more than once.'}.
expert_cantus_melody_finding(_,C,F) :-
    nth1(I,C,A),J is I+1,nth1(J,C,B),
    ( \+ no_consecutive_repeats([A,B]) -> Rule=repeated_note,Text='The cantus repeats a pitch.'
    ; \+ no_sevenths([A,B]) -> Rule=seventh,Text='The cantus moves by a seventh.'
    ; \+ no_interval_exceeds_octave([A,B]) -> Rule=large_interval,Text='The cantus moves by more than an octave.'
    ; \+ check_tritones([A,B]) -> Rule=tritone,Text='The cantus moves by a tritone.'
    ; \+ check_sixths([A,B]) -> Rule=sixth,Text='The cantus uses a sixth outside the isometric melody profile.' ),
    F=melody_finding{rule:Rule,measures:[I,J],notes:[A,B],text:Text}.
expert_cantus_melody_finding(_,C,F) :-
    nth1(I,C,A),J is I+1,K is I+2,nth1(J,C,B),nth1(K,C,D),
    note_value(A,VA),note_value(B,VB),note_value(D,VD),
    Leap is VB-VA,Recovery is VD-VB,abs(Leap)>=5,
    \+ (Leap*Recovery<0,abs(Recovery)=<2),
    F=melody_finding{rule:leap_recovery,measures:[I,J,K],notes:[A,B,D],
                     text:'A leap of a fourth or more is not followed by a step in the opposite direction.'}.
expert_cantus_melody_finding(_,C,F) :-
    nth1(I,C,A),J is I+1,K is I+2,nth1(J,C,B),nth1(K,C,D),
    \+ check_isometric_broken_triads([A,B,D]),
    F=melody_finding{rule:broken_triad,measures:[I,J,K],notes:[A,B,D],
                     text:'Three successive cantus notes outline a triad.'}.
expert_cantus_melody_finding(_,C,F) :-
    nth1(I,C,A),J is I+1,K is I+2,L is I+3,nth1(J,C,B),nth1(K,C,D),nth1(L,C,E),
    \+ check_repeated_two_note_patterns([A,B,D,E]),
    F=melody_finding{rule:repeated_pattern,measures:[I,J,K,L],notes:[A,B,D,E],
                     text:'A two-note cantus pattern repeats immediately.'}.
expert_cantus_melody_finding(Scale,C,F) :-
    C=[Root|_],nth1(I,C,A),J is I+1,K is I+2,nth1(J,C,B),nth1(K,C,D),
    \+ check_leading_tone_rule([A,B,D],Root,Scale),
    F=melody_finding{rule:leading_tone,measures:[I,J,K],notes:[A,B,D],
                     text:'The approach to the leading tone falls outside the isometric melody profile.'}.
