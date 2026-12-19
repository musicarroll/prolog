:- ensure_loaded('second_species.pl').

% Location-aware selected checks; this is not a complete fourth-species validator.
expert_fourth_analyze(Scale,C,P,Position,Report) :-
    must_be(oneof([major,minor,harmonic_minor,melodic_minor]),Scale),
    must_be(oneof([above,below]),Position),must_be(list,C),must_be(list,P),
    (ground(C-P) -> true ; instantiation_error(C-P)),
    maplist(expert_valid_note,C),
    (fourth_score_attacks(C,P,Attacks) -> true ; domain_error(fourth_species_tie_structure,P)),
    findall(F,expert_fourth_finding(C,P,Attacks,Position,F),Findings),
    expert_cantus_melody_assessment(Scale,C,Melody),
    Report=report{profile:existing_fourth_species,scale:Scale,coverage:partial,
      evaluated_rules:[voice_crossing,interior_unison,voice_spacing,bar_span,suspension_resolution,
                       cadential_suspension,weak_beat_perfect,delayed_perfect,barline_perfect,
                       melodic_interval,leap_recovery],
      not_evaluated:[other_fourth_species_rules,other_preferences],findings:Findings,cantus_melody:Melody}.

expert_fourth_event(C,P,I,Beat,CN,PN) :-
    length(C,N),between(1,N,I),nth1(I,C,CN),nth1(I,P,Bar),
    (I=:=N -> Beat=1,Bar=[PN]
    ; member(Beat,[1,3]),Index is (Beat+1)//2,nth1(Index,Bar,Event),
      (Event=rest -> fail ; Event=tie(PN) -> true ; PN=Event)).
expert_fourth_attack_positions(P,Positions) :-
    length(P,N),findall(attack(I,Beat,Note),
      (nth1(I,P,Bar),nth1(Slot,Bar,Note),is_list(Note),length(Note,3),
       (I=:=N -> Beat=1 ; Beat is 2*Slot-1)),Positions).
expert_fourth_finding(C,P,_,Position,F) :-
    expert_fourth_event(C,P,I,Beat,CN,PN),note_value(CN,CV),note_value(PN,PV),
    (Position==above -> PV<CV ; PV>CV),
    F=finding{rule:voice_crossing,severity:hard,status:violation,measures:[I],beat:Beat,cantus:CN,counterpoint:PN}.
expert_fourth_finding(C,P,_,_,F) :-
    length(C,N),expert_fourth_event(C,P,I,Beat,CN,PN),I>1,I<N,
    note_value(CN,V),note_value(PN,V),
    F=finding{rule:interior_unison,severity:preference,status:observation,measures:[I],beat:Beat,cantus:CN,counterpoint:PN}.
expert_fourth_finding(C,P,_,_,F) :-
    expert_fourth_event(C,P,I,Beat,CN,PN),interval(CN,PN,D),D>16,
    F=finding{rule:voice_spacing,severity:hard,status:violation,measures:[I],beat:Beat,cantus:CN,counterpoint:PN}.
expert_fourth_finding(C,P,_,_,F) :-
    nth1(I,C,CN),nth1(I,P,Bar),fourth_measure_notes(Bar,Notes),
    \+ counterpoint_bar_span([CN],Notes),
    F=finding{rule:bar_span,severity:hard,status:violation,measures:[I],cantus:CN,counterpoint:Notes}.
expert_fourth_finding(C,P,_,Position,F) :-
    length(C,N),Last is N-1,between(2,Last,I),nth1(I,C,CN),nth1(I,P,[tie(Held),Weak]),
    (\+ fourth_resolution(CN,Held,Weak,Position),Rule=suspension_resolution
    ; I=:=Last,\+ fourth_cadential_suspension(CN,Held,Weak,Position),Rule=cadential_suspension),
    F=finding{rule:Rule,severity:hard,status:violation,measures:[I],beat:1,cantus:CN,counterpoint:[Held,Weak]}.
expert_fourth_finding(C,P,_,_,F) :-
    length(C,N),Last is N-1,between(2,Last,I),J is I-1,
    nth1(J,C,PreviousC),nth1(I,C,CN),nth1(J,P,PreviousBar),last(PreviousBar,PreviousWeak),
    nth1(I,P,Bar),last(Bar,Weak),\+ fourth_weak_perfect_rule(PreviousC,CN,PreviousWeak,Weak),
    F=finding{rule:weak_beat_perfect,severity:hard,status:violation,measures:[J,I],beat:3,
      cantus:[PreviousC,CN],counterpoint:[PreviousWeak,Weak]}.
expert_fourth_finding(C,P,_,_,F) :-
    length(C,N),Last is N-1,between(2,Last,I),J is I-1,
    nth1(J,C,PreviousC),nth1(I,C,CN),nth1(I,P,[tie(Held),Weak]),
    \+ fourth_no_delayed_perfect(PreviousC,CN,Held,Weak),
    F=finding{rule:delayed_perfect,severity:hard,status:violation,measures:[J,I],beat:1,
      cantus:[PreviousC,CN],counterpoint:[Held,Weak]}.
expert_fourth_finding(C,P,_,_,F) :-
    length(C,N),between(2,N,I),J is I-1,nth1(J,C,C1),nth1(I,C,C2),
    nth1(J,P,PrevBar),last(PrevBar,Before),nth1(I,P,[First|_]),
    (First=tie(_) -> fail ; After=First),maplist(note_value,[C1,C2,Before,After],[A,B,X,Y]),
    Class is abs(Y-B) mod 12,memberchk(Class,[0,7]),(B-A)*(Y-X)>0,
    F=finding{rule:barline_perfect,severity:hard,status:violation,measures:[J,I],beat:1,
      cantus:[C1,C2],counterpoint:[Before,After]}.
expert_fourth_finding(_,P,_,_,F) :-
    expert_fourth_attack_positions(P,Positions),append(_,[attack(I,Beat,A),attack(J,_,B)|_],Positions),
    note_value(A,AV),note_value(B,BV),D is BV-AV,Abs is abs(D),
    (\+ memberchk(Abs,[1,2,3,4,5,7,8,12]);Abs=:=8,D<0),
    sort([I,J],Measures),
    F=finding{rule:melodic_interval,severity:hard,status:violation,measures:Measures,beat:Beat,counterpoint:[A,B]}.
expert_fourth_finding(_,P,_,_,F) :-
    expert_fourth_attack_positions(P,Positions),
    append(_,[attack(I,Beat,A),attack(J,_,B),attack(K,_,D)|_],Positions),
    maplist(note_value,[A,B,D],[AV,BV,DV]),Leap is BV-AV,Next is DV-BV,
    abs(Leap)>4,\+ (abs(Next)=<2,Leap*Next<0),sort([I,J,K],Measures),
    F=finding{rule:leap_recovery,severity:hard,status:violation,measures:Measures,beat:Beat,counterpoint:[A,B,D]}.

expert_fourth_explanation(F,_{finding:F,text:Text}) :-
    (F.rule==voice_crossing -> F.measures=[I],format(string(Text),'Measure ~d, beat ~d: the counterpoint crosses the cantus.',[I,F.beat])
    ;F.rule==interior_unison -> F.measures=[I],format(string(Text),'Measure ~d, beat ~d: the voices meet in an interior unison (preference).',[I,F.beat])
    ;F.rule==voice_spacing -> F.measures=[I],format(string(Text),'Measure ~d, beat ~d: the voices are more than sixteen semitones apart.',[I,F.beat])
    ;F.rule==bar_span -> F.measures=[I],format(string(Text),'Measure ~d: the full sounding pitch span exceeds sixteen semitones.',[I])
    ;F.rule==suspension_resolution -> F.measures=[I],format(string(Text),'Measure ~d: the held dissonance does not have an allowed downward resolution.',[I])
    ;F.rule==cadential_suspension -> F.measures=[I],format(string(Text),'Measure ~d: the tied penultimate cadence is not one of the supported suspensions.',[I])
    ;F.rule==weak_beat_perfect -> F.measures=[I,J],format(string(Text),'Measures ~d–~d: consecutive weak beats repeat a perfect fifth or octave.',[I,J])
    ;F.rule==delayed_perfect -> F.measures=[I,J],format(string(Text),'Measures ~d–~d: a dissonant suspension separates consecutive perfect intervals.',[I,J])
    ;F.rule==barline_perfect -> F.measures=[I,J],format(string(Text),'Measures ~d–~d: similar motion enters a perfect interval across the barline.',[I,J])
    ;F.rule==melodic_interval -> F.measures=[I|_],format(string(Text),'From measure ~d, beat ~d: the next melodic interval is outside the current profile.',[I,F.beat])
    ;F.measures=[I|_],format(string(Text),'From measure ~d, beat ~d: a leap larger than a major third does not recover by an opposite step.',[I,F.beat])).

% Construct a cantus against a fixed, fully notated fourth-species line.
% Consonant weak beats bound each cantus pitch before checking suspensions.
expert_fourth_cantus_candidate(Scale,Source,P,Position,C) :-
    expert_fourth_cantus_candidate(Scale,Source,P,Position,[],C).
expert_fourth_cantus_candidate(Scale,Source,P,Position,Scopes,C) :-
    Source=[Root|_],length(Source,N),length(C,N),C=[Root|Rest],last(C,Final),
    canonical_note(Root,CanonicalRoot),Final=CanonicalRoot,
    P=[[rest,Preparation]|Bars],expert_fourth_candidate(Root,Root,Scale,Position,start,1,3,Scopes,Preparation),
    expert_fourth_cantus_bars(Root,Rest,Root,Scale,Position,Preparation,none,none,2,Scopes,Bars),
    \+ maplist(expert_same_pitch,C,Source),check_scale_direction(Scale,Root,C),
    once((expert_fourth_profile_base(Scale,C,Position,Scopes,P),counterpoint_extreme_relation(C,fourth,P,_))).
expert_fourth_profile_base(Scale,C,Position,[],P) :- fourth_species_base(Scale,C,Position,P).
expert_fourth_profile_base(Scale,C,Position,Scopes,P) :- Scopes\=[],expert_fourth_exception_base(Scale,C,Position,Scopes,P).
expert_fourth_reverse_candidate(C,Note,Root,Scale,Position,Place,_,_,_) :-
    expert_second_cantus_downbeat(C,Note,Root,Scale,Position,Place).
expert_fourth_reverse_candidate(C,Note,Root,Scale,Position,Place,I,Beat,Scopes) :-
    member(E,Scopes),E.measure=:=I,E.beat=:=Beat,E.counterpoint==Note,C=E.cantus,
    expert_fourth_candidate(C,Root,Scale,Position,Place,I,Beat,Scopes,Note).
expert_fourth_cantus_bars(PC,[C,Next|Rest],Root,Scale,Position,Held,PreviousStrong,PreviousLeap,
                          I,Scopes,[[tie(Held),Weak]|Bars]) :-
    (Rest=[] -> Place=penultimate ; Place=middle),
    expert_fourth_reverse_candidate(C,Weak,Root,Scale,Position,Place,I,3,Scopes),
    once(species_scale_note(C,Root,Scale,Place)),counterpoint_bar_span([C],[Held]),
    expert_fourth_allowed_side(C,Held,Position,I,1,Scopes),
    expert_fourth_tie_transition(PC,C,Held,Position,I,Scopes),
    (PreviousStrong=none -> true ; second_downbeat_rule(PC,C,PreviousStrong,Held)),
    expert_fourth_transition(C,C,Held,Weak,PreviousLeap,Leap,[I,1],[I,3],Scopes),
    fourth_resolution(C,Held,Weak,Position),fourth_weak_perfect_rule(PC,C,Held,Weak),
    fourth_no_delayed_perfect(PC,C,Held,Weak),
    (Rest=[] -> fourth_cadential_suspension(C,Held,Weak,Position) ; true),
    J is I+1,expert_fourth_cantus_bars(C,[Next|Rest],Root,Scale,Position,Weak,Held,Leap,J,Scopes,Bars).
expert_fourth_cantus_bars(PC,[C,Final],Root,Scale,Position,PreviousWeak,PreviousStrong,PreviousLeap,
                          I,Scopes,[[Strong,Weak],[Last]]) :-
    expert_fourth_reverse_candidate(C,Strong,Root,Scale,Position,middle,I,1,Scopes),
    once(species_scale_note(C,Root,Scale,penultimate)),J is I-1,K is I+1,
    expert_fourth_transition(PC,C,PreviousWeak,Strong,PreviousLeap,StrongLeap,[J,3],[I,1],Scopes),
    (PreviousStrong=none -> true ; second_downbeat_rule(PC,C,PreviousStrong,Strong)),
    expert_fourth_candidate(C,Root,Scale,Position,penultimate,I,3,Scopes,Weak),
    expert_fourth_transition(C,C,Strong,Weak,StrongLeap,WeakLeap,[I,1],[I,3],Scopes),
    fourth_weak_perfect_rule(PC,C,PreviousWeak,Weak),
    expert_fourth_candidate(Final,Root,Scale,Position,end,K,1,Scopes,Last),
    expert_fourth_transition(C,Final,Weak,Last,WeakLeap,_,[I,3],[K,1],Scopes),
    second_cadence(C,Final,Weak,Last,Root),second_downbeat_rule(C,Final,Strong,Last).
expert_fourth_cantus_bars(PC,[Final],Root,Scale,Position,PreviousWeak,PreviousStrong,PreviousLeap,I,Scopes,[[Last]]) :-
    J is I-1,expert_fourth_candidate(Final,Root,Scale,Position,end,I,1,Scopes,Last),
    expert_fourth_transition(PC,Final,PreviousWeak,Last,PreviousLeap,_,[J,3],[I,1],Scopes),
    second_cadence(PC,Final,PreviousWeak,Last,Root),second_downbeat_rule(PC,Final,PreviousStrong,Last).

% A crossing record covers one sounding beat and exact adjacent overlaps.
expert_fourth_annotate_crossing(Scale,Position,C,P,Measure,Beat,Rationale,Exception) :-
    must_be(integer,Measure),must_be(integer,Beat),
    (atom(Rationale) -> atom_string(Rationale,Text) ; must_be(string,Rationale),Text=Rationale),
    normalize_space(string(Reason),Text),
    (Reason\=="" -> true ; domain_error(nonempty_exception_rationale,Rationale)),
    expert_fourth_analyze(Scale,C,P,Position,Report),
    (once((member(F,Report.findings),F.rule==voice_crossing,F.measures==[Measure],F.beat=:=Beat)) -> true
    ; domain_error(fourth_voice_crossing,Measure-Beat)),
    findall(event(I,B,CN,PN),expert_fourth_event(C,P,I,B,CN,PN),Events),
    nth1(Index,Events,event(Measure,Beat,_,_)),length(Events,Count),
    findall(T,(member(Start,[Index-1,Index]),K is Start,K>=1,K<Count,
               J is K+1,nth1(K,Events,A),nth1(J,Events,B),
               expert_fourth_transition_data(A,B,T),expert_fourth_overlap(T)),Related),
    maplist(expert_fourth_write_measure,P,Encoded),
    Exception=exception{profile:existing_fourth_species,scale:Scale,position:Position,
      rule:voice_crossing,measure:Measure,beat:Beat,cantus:F.cantus,counterpoint:F.counterpoint,
      rationale:Reason,related_overlaps:Related,source:source{cantus:C,measures:Encoded}}.
expert_fourth_write_measure(Measure,JSON) :- maplist(expert_fourth_write_event,Measure,JSON).
expert_fourth_write_event(rest,rest) :- !.
expert_fourth_write_event(tie(Note),_{tie:Note}) :- !.
expert_fourth_write_event(Note,Note).
expert_fourth_read_measure(JSON,Measure) :- must_be(list,JSON),maplist(expert_fourth_read_event,JSON,Measure).
expert_fourth_read_event(rest,rest) :- !.
expert_fourth_read_event(Event,tie(Note)) :- is_dict(Event),!,dict_pairs(Event,_,[tie-Note]),expert_valid_note(Note).
expert_fourth_read_event(Note,Note) :- expert_valid_note(Note).
expert_fourth_transition_data(event(I,B,C1,P1),event(J,D,C2,P2),
    transition{from:[I,B],to:[J,D],cantus:[C1,C2],counterpoint:[P1,P2]}).
expert_fourth_overlap(T) :-
    T.cantus=[C1,C2],T.counterpoint=[P1,P2],maplist(note_value,[C1,C2,P1,P2],[A,B,X,Y]),
    \+ (X>=A -> Y>=A,B=<X ; Y=<A,B>=X).
expert_fourth_valid_exception(Scale,Position,Length,E,Verified) :-
    must_be(dict,E),(acyclic_term(E),expert_data_ground(E) -> true ; instantiation_error(E)),
    expert_required(E,source,Source),must_be(dict,Source),
    expert_required(Source,cantus,C),expert_required(Source,measures,JSON),length(C,Length),
    must_be(list,JSON),same_length(C,JSON),maplist(expert_fourth_read_measure,JSON,P),
    expert_required(E,measure,Measure),expert_required(E,beat,Beat),expert_required(E,rationale,Reason),
    (catch(expert_fourth_annotate_crossing(Scale,Position,C,P,Measure,Beat,Reason,Verified),_,fail),
     put_dict(rationale,E,Verified.rationale,Normalized),expert_equal_data(Normalized,Verified) -> true
    ; domain_error(fourth_crossing_exception,E)).
expert_fourth_exception_request(Request,Scale,Position,Length,Scopes) :-
    (get_dict(exceptions,Request,Items) -> must_be(list,Items) ; Items=[]),
    (Items=[] -> (get_dict(allow_exceptions,Request,true) -> domain_error(nonempty_exceptions,Items) ; Scopes=[])
    ; (get_dict(allow_exceptions,Request,true) -> true ; domain_error(explicit_exception_opt_in,Items)),
      length(Items,Count),(Count=<32 -> true ; domain_error(exception_record_count,Count)),
      maplist(expert_fourth_valid_exception(Scale,Position,Length),Items,Scopes),
      findall(M-B,(member(E,Scopes),M=E.measure,B=E.beat),Keys),sort(Keys,Unique),
      (same_length(Keys,Unique) -> true ; domain_error(duplicate_exception_beats,Keys))).
expert_fourth_scoped_crossing(C,Position,I,Beat,Scopes,N) :-
    member(E,Scopes),E.position==Position,E.measure=:=I,E.beat=:=Beat,E.cantus==C,N=E.counterpoint,
    note_value(C,CV),note_value(N,NV),(Position==above -> NV<CV ; NV>CV).
expert_fourth_allowed_side(C,N,Position,I,Beat,Scopes) :-
    note_value(C,CV),note_value(N,NV),
    ( (Position==above,NV>=CV ; Position==below,NV=<CV) -> true
    ; expert_fourth_scoped_crossing(C,Position,I,Beat,Scopes,N) ).
expert_fourth_candidate(C,Root,Scale,Position,Place,_,_,_,N) :-
    species_candidate(C,Root,Scale,Position,Place,N).
expert_fourth_candidate(C,Root,Scale,Position,Place,I,Beat,Scopes,N) :-
    expert_fourth_scoped_crossing(C,Position,I,Beat,Scopes,N),
    note_value(C,CV),note_value(N,NV),Distance is abs(CV-NV),Distance=<16,
    once(species_distance(Place,Position,Distance)),canonical_note(N,N),
    once(species_scale_note(N,Root,Scale,Place)).
expert_fourth_transition(C1,C2,P1,P2,Prev,Leap,From,To,Scopes) :-
    (species_transition(C1,C2,P1,P2,Prev,Leap) -> true
    ; member(E,Scopes),member(T,E.related_overlaps),T.from==From,T.to==To,
      T.cantus==[C1,C2],T.counterpoint==[P1,P2],expert_crossing_transition(C1,C2,P1,P2,Prev,Leap)).
% A tie has no melodic attack, so species_transition/6 cannot be used here.
% Any overlap caused by the cantus moving across that held pitch still requires
% the exact adjacent transition documented for a crossing.
expert_fourth_tie_transition(C1,C2,Held,Position,I,Scopes) :-
    note_value(C1,A),note_value(C2,B),note_value(Held,X),
    ( (Position==above,X>=A,X>=B ; Position==below,X=<A,X=<B) -> true
    ; (X>=A,B=<X ; X<A,B>=X) -> true
    ; J is I-1,member(E,Scopes),member(T,E.related_overlaps),
      T.from==[J,3],T.to==[I,1],T.cantus==[C1,C2],T.counterpoint==[Held,Held] ).

% This ordered engine differs from fourth_species_base/4 only at documented
% crossing candidates and exact adjacent overlap transitions. All other musical
% checks, including weak-beat perfects, remain in force.
expert_fourth_exception_base(Scale,C,Position,Scopes,P) :-
    memberchk(Scale,[major,minor,harmonic_minor,melodic_minor]),memberchk(Position,[above,below]),
    is_list(C),length(C,N),N>=3,maplist(is_note,C),C=[Root,Next|Rest],last(C,Final),
    note_value(Root,RV),note_value(Final,RV),cantus_scale_notes(C,Root,Scale),check_scale_direction(Scale,Root,C),
    append(_,[Penultimate,Final],C),note_value(Penultimate,PV),Degree is (PV-RV) mod 12,
    memberchk(Degree,[2,11]),interval(Penultimate,Final,Step),memberchk(Step,[1,2]),
    P=[[rest,Preparation]|Tail],expert_fourth_candidate(Root,Root,Scale,Position,start,1,3,Scopes,Preparation),
    expert_fourth_exception_measures(Root,Next,Rest,Root,Scale,Position,Preparation,none,none,2,Scopes,Tail,Attacks),
    counterpoint_static_spacing(C,fourth,P),counterpoint_leading_tone_downbeats(C,fourth,P),
    AttackNotes=[Preparation|Attacks],check_scale_direction(Scale,Root,AttackNotes),
    mostly_steps(AttackNotes),range_within(AttackNotes),unique_extremes(AttackNotes),
    counterpoint_extreme_relation(C,fourth,P,_).
expert_fourth_exception_measures(PC,C,[Next|Rest],Root,Scale,Position,Held,PreviousStrong,PreviousLeap,
                                 I,Scopes,[[tie(Held),Weak]|Bars],[Weak|Attacks]) :-
    expert_fourth_allowed_side(C,Held,Position,I,1,Scopes),counterpoint_bar_span([C],[Held]),
    expert_fourth_tie_transition(PC,C,Held,Position,I,Scopes),
    (PreviousStrong=none -> true ; second_downbeat_rule(PC,C,PreviousStrong,Held)),
    (Rest=[] -> Place=penultimate ; Place=middle),
    expert_fourth_candidate(C,Root,Scale,Position,Place,I,3,Scopes,Weak),
    expert_fourth_transition(C,C,Held,Weak,PreviousLeap,Leap,[I,1],[I,3],Scopes),
    fourth_resolution(C,Held,Weak,Position),fourth_weak_perfect_rule(PC,C,Held,Weak),
    fourth_no_delayed_perfect(PC,C,Held,Weak),
    (Rest=[] -> fourth_cadential_suspension(C,Held,Weak,Position) ; true),
    J is I+1,expert_fourth_exception_measures(C,Next,Rest,Root,Scale,Position,Weak,Held,Leap,J,Scopes,Bars,Attacks).
expert_fourth_exception_measures(PC,C,[Final],Root,Scale,Position,PreviousWeak,PreviousStrong,PreviousLeap,
                                 I,Scopes,[[Strong,Weak],[Last]],[Strong,Weak,Last]) :-
    J is I-1,K is I+1,expert_fourth_candidate(C,Root,Scale,Position,middle,I,1,Scopes,Strong),
    expert_fourth_transition(PC,C,PreviousWeak,Strong,PreviousLeap,StrongLeap,[J,3],[I,1],Scopes),
    (PreviousStrong=none -> true ; second_downbeat_rule(PC,C,PreviousStrong,Strong)),
    expert_fourth_candidate(C,Root,Scale,Position,penultimate,I,3,Scopes,Weak),
    expert_fourth_transition(C,C,Strong,Weak,StrongLeap,WeakLeap,[I,1],[I,3],Scopes),
    fourth_weak_perfect_rule(PC,C,PreviousWeak,Weak),
    expert_fourth_candidate(Final,Root,Scale,Position,end,K,1,Scopes,Last),
    expert_fourth_transition(C,Final,Weak,Last,WeakLeap,_,[I,3],[K,1],Scopes),
    second_cadence(C,Final,Weak,Last,Root),second_downbeat_rule(C,Final,Strong,Last).
expert_fourth_exception_measures(PC,Final,[],Root,Scale,Position,PreviousWeak,PreviousStrong,PreviousLeap,
                                 I,Scopes,[[Last]],[Last]) :-
    J is I-1,expert_fourth_candidate(Final,Root,Scale,Position,end,I,1,Scopes,Last),
    expert_fourth_transition(PC,Final,PreviousWeak,Last,PreviousLeap,_,[J,3],[I,1],Scopes),
    second_cadence(PC,Final,PreviousWeak,Last,Root),second_downbeat_rule(PC,Final,PreviousStrong,Last).
