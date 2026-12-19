:- ensure_loaded('second_species.pl').

% Third-species explanations describe selected checks, not complete validity.
expert_third_analyze(Scale,C,P,Position,Report) :-
    must_be(oneof([major,minor,harmonic_minor,melodic_minor]),Scale),
    must_be(oneof([above,below]),Position),must_be(list,C),must_be(list,P),
    (ground(C-P) -> true ; instantiation_error(C-P)),
    length(C,N),length(P,M),
    (N>=3,M=:=4*N-3 -> true ; domain_error(third_species_line_lengths,C-P)),
    maplist(expert_valid_note,C),maplist(expert_valid_note,P),
    findall(F,expert_third_finding(C,P,Position,F),Findings),
    expert_cantus_melody_assessment(Scale,C,Melody),
    Report=report{profile:existing_third_species,scale:Scale,coverage:partial,
      evaluated_rules:[voice_crossing,interior_unison,voice_spacing,melodic_interval,leap_recovery,
                       downbeat_consonance,weak_dissonance,third_beat_accent,
                       repeated_motif,successive_pattern,accented_perfect,barline_perfect],
      not_evaluated:[other_third_species_rules,other_preferences],findings:Findings,cantus_melody:Melody}.

expert_third_finding(C,P,Position,F) :-
    length(C,N),between(1,N,I),nth1(I,C,CN),
    (I=:=N -> Beat=1 ; between(1,4,Beat)),Index is 4*(I-1)+Beat,nth1(Index,P,PN),
    note_value(CN,CV),note_value(PN,PV),(Position==above -> PV<CV ; PV>CV),
    F=finding{rule:voice_crossing,severity:hard,status:violation,measures:[I],beat:Beat,cantus:CN,counterpoint:PN}.
expert_third_finding(C,P,_,F) :-
    length(C,N),between(1,N,I),nth1(I,C,CN),
    (I=:=N -> Beat=1 ; between(1,4,Beat)),Index is 4*(I-1)+Beat,nth1(Index,P,PN),
    note_value(CN,CV),note_value(PN,PV),Distance is abs(CV-PV),
    (Distance=:=0,Index>1,I<N -> Rule=interior_unison
    ; Distance>16 -> Rule=voice_spacing),
    F=finding{rule:Rule,severity:hard,status:violation,measures:[I],beat:Beat,cantus:CN,counterpoint:PN}.
expert_third_finding(_,P,_,F) :-
    length(P,N),Last is N-1,between(1,Last,I),J is I+1,nth1(I,P,A),nth1(J,P,B),
    note_value(A,AV),note_value(B,BV),Delta is BV-AV,Distance is abs(Delta),
    (\+ memberchk(Distance,[1,2,3,4,5,7,8,12]) ; Distance=:=8,Delta<0),
    Measure is (I-1)//4+1,Beat is (I-1) mod 4+1,
    F=finding{rule:melodic_interval,severity:hard,status:violation,measures:[Measure],beat:Beat,counterpoint:[A,B]}.
expert_third_finding(_,P,_,F) :-
    length(P,N),Last is N-2,between(1,Last,I),J is I+1,K is I+2,
    nth1(I,P,A),nth1(J,P,B),nth1(K,P,D),maplist(note_value,[A,B,D],[AV,BV,DV]),
    Leap is BV-AV,Recovery is DV-BV,abs(Leap)>4,\+ (abs(Recovery)=<2,Leap*Recovery<0),
    Measure is (I-1)//4+1,Beat is (I-1) mod 4+1,
    F=finding{rule:leap_recovery,severity:hard,status:violation,measures:[Measure],beat:Beat,counterpoint:[A,B,D]}.
expert_third_finding(C,P,_,F) :-
    length(C,N),between(1,N,I),nth1(I,C,CN),Index is 4*(I-1)+1,nth1(Index,P,PN),
    \+ third_consonant(CN,PN),
    F=finding{rule:downbeat_consonance,severity:hard,status:violation,measures:[I],beat:1,cantus:CN,counterpoint:PN}.
expert_third_finding(C,P,_,F) :-
    length(C,N),Last is N-1,between(1,Last,I),nth1(I,C,CN),
    Start is 4*(I-1),nth0(Start,P,A),B0 is Start+1,nth0(B0,P,B),D0 is Start+2,nth0(D0,P,D),
    E0 is Start+3,nth0(E0,P,E),F0 is Start+4,nth0(F0,P,Next),
    ( member(Beat-Prev-Note-After,[2-A-B-D,3-B-D-E,4-D-E-Next]),
      \+ third_dissonance_rule(CN,Prev,Note,After),Rule=weak_dissonance,Details=[Prev,Note,After]
    ; \+ third_accent_rule(CN,B,D,E),Beat=3,Rule=third_beat_accent,Details=[B,D,E]
    ; \+ no_repeated_quarter_motif(A,B,D,E),Beat=0,Rule=repeated_motif,Details=[A,B,D,E] ),
    F=finding{rule:Rule,severity:hard,status:violation,measures:[I],beat:Beat,cantus:CN,counterpoint:Details}.
expert_third_finding(C,P,_,F) :-
    length(C,N),Last is N-2,between(1,Last,I),J is I+1,
    Start is 4*(I-1),NextStart is Start+4,length(First,4),length(Second,4),
    length(Prefix,Start),append(Prefix,Rest,P),append(First,Rest1,Rest),append(Second,_,Rest1),
    quarter_measure_pattern(First,Pattern),quarter_measure_pattern(Second,Pattern),
    NextStart>Start,F=finding{rule:successive_pattern,severity:hard,status:violation,measures:[I,J],counterpoint:[First,Second]}.
expert_third_finding(C,P,_,F) :-
    length(C,N),Last is N-1,between(1,Last,I),J is I+1,nth1(I,C,C1),nth1(J,C,C2),
    Start is 4*(I-1),Next is Start+4,nth0(Next,P,PN),member(Beat,[1,3]),Idx is Start+Beat-1,nth0(Idx,P,Prior),
    \+ second_species_downbeat_rule(C1,C2,Prior,PN),
    F=finding{rule:accented_perfect,severity:hard,status:violation,measures:[I,J],beat:Beat,cantus:[C1,C2],counterpoint:[Prior,PN]}.
expert_third_finding(C,P,_,F) :-
    length(C,N),Last is N-1,between(1,Last,I),J is I+1,nth1(I,C,C1),nth1(J,C,C2),
    Idx is 4*(I-1)+3,Next is Idx+1,nth0(Idx,P,Before),nth0(Next,P,After),
    maplist(note_value,[C1,C2,Before,After],[A,B,X,Y]),
    Interval is abs(Y-B) mod 12,memberchk(Interval,[0,7]),(B-A)*(Y-X)>0,
    F=finding{rule:barline_perfect,severity:hard,status:violation,measures:[I,J],beat:4,cantus:[C1,C2],counterpoint:[Before,After]}.
expert_third_explanation(F,_{finding:F,text:Text}) :-
    ( F.rule==voice_crossing -> F.measures=[I],format(string(Text),'Measure ~d, beat ~d: the counterpoint crosses the cantus.',[I,F.beat])
    ; F.rule==interior_unison -> F.measures=[I],format(string(Text),'Measure ~d, beat ~d: an interior unison is not allowed.',[I,F.beat])
    ; F.rule==voice_spacing -> F.measures=[I],format(string(Text),'Measure ~d, beat ~d: the voices are more than sixteen semitones apart.',[I,F.beat])
    ; F.rule==melodic_interval -> F.measures=[I],format(string(Text),'Measure ~d, beat ~d: the next melodic interval is not allowed by this profile.',[I,F.beat])
    ; F.rule==leap_recovery -> F.measures=[I],format(string(Text),'Measure ~d, beat ~d: a leap larger than a major third does not recover by an opposite step.',[I,F.beat])
    ; F.rule==downbeat_consonance -> F.measures=[I],format(string(Text),'Measure ~d: the downbeat is dissonant.',[I])
    ; F.rule==weak_dissonance -> F.measures=[I],format(string(Text),'Measure ~d, beat ~d: the dissonance is not an allowed passing or neighboring tone.',[I,F.beat])
    ; F.rule==third_beat_accent -> F.measures=[I],format(string(Text),'Measure ~d: beat 3 does not satisfy the accent rule.',[I])
    ; F.rule==repeated_motif -> F.measures=[I],format(string(Text),'Measure ~d: the first two quarter notes repeat on beats 3 and 4.',[I])
    ; F.rule==successive_pattern -> F.measures=[I,J],format(string(Text),'Measures ~d–~d: successive measures repeat the same melodic motion pattern.',[I,J])
    ; F.rule==accented_perfect -> F.measures=[I,J],format(string(Text),'Measures ~d–~d: a perfect interval repeats from beat ~d to the next downbeat.',[I,J,F.beat])
    ; F.measures=[I,J],format(string(Text),'Measures ~d–~d: similar motion approaches a perfect interval across the barline.',[I,J]) ).

% Record one exact crossed beat and only its actual adjacent overlap evidence.
expert_third_annotate_crossing(Scale,Position,C,P,Measure,Beat,Rationale,Exception) :-
    must_be(integer,Measure),must_be(integer,Beat),
    (atom(Rationale) -> atom_string(Rationale,Text) ; must_be(string,Rationale),Text=Rationale),
    normalize_space(string(Reason),Text),
    (Reason\=="" -> true ; domain_error(nonempty_exception_rationale,Rationale)),
    expert_third_analyze(Scale,C,P,Position,Report),
    (once((member(F,Report.findings),F.rule==voice_crossing,F.measures==[Measure],F.beat==Beat)) -> true
    ; domain_error(third_voice_crossing,Measure-Beat)),
    Index is 4*(Measure-1)+Beat,length(P,Count),
    findall(T,(member(Start,[Index-1,Index]),K is Start,K>=1,K<Count,
               expert_third_transition_data(C,P,K,T),expert_third_overlap(T)),Related),
    Exception=exception{profile:existing_third_species,scale:Scale,position:Position,
        rule:voice_crossing,measure:Measure,beat:Beat,cantus:F.cantus,counterpoint:F.counterpoint,
        rationale:Reason,related_overlaps:Related,source:source{cantus:C,counterpoint:P}}.
expert_third_transition_data(C,P,I,transition{index:I,cantus:[C1,C2],counterpoint:[P1,P2]}) :-
    J is I+1,M1 is (I-1)//4+1,M2 is (J-1)//4+1,
    nth1(M1,C,C1),nth1(M2,C,C2),nth1(I,P,P1),nth1(J,P,P2).
expert_third_overlap(T) :-
    T.cantus=[C1,C2],T.counterpoint=[P1,P2],
    maplist(note_value,[C1,C2,P1,P2],[A,B,X,Y]),
    \+ (X>=A -> Y>=A,B=<X ; Y=<A,B>=X).
expert_third_valid_exception(Scale,Position,Length,E,Verified) :-
    must_be(dict,E),(acyclic_term(E),expert_data_ground(E) -> true ; instantiation_error(E)),
    expert_required(E,source,Source),must_be(dict,Source),
    expert_required(Source,cantus,C),expert_required(Source,counterpoint,P),length(C,Length),
    expert_required(E,measure,Measure),expert_required(E,beat,Beat),expert_required(E,rationale,Reason),
    (catch(expert_third_annotate_crossing(Scale,Position,C,P,Measure,Beat,Reason,Verified),_,fail),
     put_dict(rationale,E,Verified.rationale,Normalized),expert_equal_data(Normalized,Verified) -> true
    ; domain_error(third_crossing_exception,E)).
expert_third_exception_request(Request,Scale,Position,Length,Scopes) :-
    (get_dict(exceptions,Request,Items) -> must_be(list,Items) ; Items=[]),
    (Items=[] -> (get_dict(allow_exceptions,Request,true) -> domain_error(nonempty_exceptions,Items) ; Scopes=[])
    ; (get_dict(allow_exceptions,Request,true) -> true ; domain_error(explicit_exception_opt_in,Items)),
      length(Items,Count),(Count=<32 -> true ; domain_error(exception_record_count,Count)),
      maplist(expert_third_valid_exception(Scale,Position,Length),Items,Scopes),
      findall(M-B,(member(E,Scopes),M=E.measure,B=E.beat),Keys),sort(Keys,Unique),
      (same_length(Keys,Unique) -> true ; domain_error(duplicate_exception_beats,Keys))).

% The ordered exception engine changes only candidate side and exact recorded
% overlap transitions. All dissonance, accented-perfect and cadence checks
% remain the same as the ordinary third-species profile.
expert_third_exception_base(Scale,C,Position,Scopes,P) :-
    memberchk(Scale,[major,minor,harmonic_minor,melodic_minor]),memberchk(Position,[above,below]),
    is_list(C),length(C,N),N>=3,maplist(is_note,C),C=[Root|Rest],last(C,Final),
    note_value(Root,RV),note_value(Final,RV),cantus_scale_notes(C,Root,Scale),check_scale_direction(Scale,Root,C),
    append(_,[Penultimate,Final],C),interval(Penultimate,Final,Step),memberchk(Step,[1,2]),
    expert_third_down_candidate(Root,Root,Scale,Position,start,1,Scopes,Down),
    note_value(Down,V),expert_third_exception_measures(Root,Rest,Root,Scale,Position,Down,none,none,
        bounds(V,V,none),1,Scopes,P),
    counterpoint_static_spacing(C,third,P),counterpoint_leading_tone_downbeats(C,third,P),
    check_scale_direction(Scale,Root,P),mostly_steps(P),range_within(P),unique_extremes(P),
    counterpoint_extreme_relation(C,third,P,_).
expert_third_exception_measures(C,[Next|Rest],Root,Scale,Position,Down,PrevLeap,PrevPattern,
                                 Bounds0,Index,Scopes,[Down,B,D,E|Notes]) :-
    I2 is Index+1,I3 is Index+2,I4 is Index+3,I5 is Index+4,
    expert_third_beat_candidate(C,Root,Scale,Position,middle,Down,I2,Scopes,B),
    extend_counterpoint_bounds(Bounds0,B,Bounds1),expert_third_transition(C,C,Down,B,PrevLeap,L2,Index,Scopes),
    expert_third_beat_candidate(C,Root,Scale,Position,middle,B,I3,Scopes,D),
    extend_counterpoint_bounds(Bounds1,D,Bounds2),expert_third_transition(C,C,B,D,L2,L3,I2,Scopes),
    third_dissonance_rule(C,Down,B,D),
    (Rest=[] -> WeakPlace=penultimate,NextPlace=end ; WeakPlace=middle,NextPlace=middle),
    expert_third_beat_candidate(C,Root,Scale,Position,WeakPlace,D,I4,Scopes,E),
    extend_counterpoint_bounds(Bounds2,E,Bounds3),expert_third_transition(C,C,D,E,L3,L4,I3,Scopes),
    third_accent_rule(C,B,D,E),no_repeated_quarter_motif(Down,B,D,E),
    quarter_measure_pattern([Down,B,D,E],Pattern),Pattern\==PrevPattern,third_dissonance_rule(C,B,D,E),
    expert_third_down_candidate(Next,Root,Scale,Position,NextPlace,I5,Scopes,NextDown),
    extend_counterpoint_bounds(Bounds3,NextDown,Bounds4),
    expert_third_transition(C,Next,E,NextDown,L4,NextLeap,I4,Scopes),
    third_dissonance_rule(C,D,E,NextDown),third_species_accented_perfect_rule(C,Next,Down,D,NextDown),
    (Rest=[] -> second_cadence(C,Next,E,NextDown,Root),Notes=[NextDown]
    ; expert_third_exception_measures(Next,Rest,Root,Scale,Position,NextDown,NextLeap,Pattern,
                                      Bounds4,I5,Scopes,Notes)).
expert_third_down_candidate(C,Root,Scale,Position,start,_,_,N) :- third_opening(C,Root,Scale,Position,N).
expert_third_down_candidate(C,Root,Scale,Position,Place,_,_,N) :-
    Place\==start,species_candidate(C,Root,Scale,Position,Place,N).
expert_third_down_candidate(C,Root,Scale,Position,Place,Index,Scopes,N) :-
    expert_third_scoped_crossing(C,Position,Index,Scopes,N),
    note_value(C,CV),note_value(N,NV),Distance is abs(CV-NV),
    (Place==start -> memberchk(Distance,[0,7,12]) ; once(species_distance(Place,Position,Distance))),
    Distance=<16,canonical_note(N,N),once(species_scale_note(N,Root,Scale,Place)).
expert_third_beat_candidate(C,Root,Scale,Position,Place,Previous,_,_,N) :-
    third_note_candidate(C,Root,Scale,Position,Place,Previous,N).
expert_third_beat_candidate(C,Root,Scale,Position,Place,Previous,Index,Scopes,N) :-
    expert_third_scoped_crossing(C,Position,Index,Scopes,N),
    note_value(C,CV),note_value(N,NV),note_value(Previous,PV),Distance is abs(NV-CV),
    between(1,16,Distance),Offset is NV-PV,memberchk(Offset,[1,-1,2,-2,3,-3,4,-4,5,-5,7,-7,8,12,-12]),
    canonical_note(N,N),once(species_scale_note(N,Root,Scale,Place)).
expert_third_scoped_crossing(C,Position,Index,Scopes,N) :-
    member(E,Scopes),E.position==Position,Index=:=4*(E.measure-1)+E.beat,
    E.cantus==C,N=E.counterpoint,note_value(C,CV),note_value(N,NV),
    (Position==above -> NV<CV ; NV>CV).
expert_third_transition(C1,C2,P1,P2,Prev,Leap,Index,Scopes) :-
    (species_transition(C1,C2,P1,P2,Prev,Leap) -> true
    ; member(E,Scopes),member(T,E.related_overlaps),T.index=:=Index,
      T.cantus==[C1,C2],T.counterpoint==[P1,P2],
      expert_crossing_transition(C1,C2,P1,P2,Prev,Leap)).
