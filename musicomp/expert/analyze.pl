:- ensure_loaded('../musicomp.pl').
:- ensure_loaded('knowledge.pl').
:- use_module(library(error)).

% expert_analyze(+Cantus,+Counterpoint,+Position,-Report)
% Report covers a limited catalog; it is not a complete validity judgment.
% Measures are one-based. Pitches compare by sounding semitone, as in the
% existing engine. Input lines must be ground, equal length, and >= 3 notes.
expert_analyze(Cantus,Counterpoint,Position,Report) :-
    expert_analyze_context(unknown,Cantus,Counterpoint,Position,Report).

% Explicit scale enables scale-specific checks; the original /4 remains valid.
expert_analyze(Scale,Cantus,Counterpoint,Position,Report) :-
    must_be(oneof([major,minor,harmonic_minor,melodic_minor]),Scale),
    expert_analyze_context(Scale,Cantus,Counterpoint,Position,Report).

expert_analyze_context(Scale,Cantus,Counterpoint,Position,Report) :-
    must_be(oneof([above,below]),Position),
    must_be(list,Cantus), must_be(list,Counterpoint),
    ( ground(Cantus-Counterpoint) -> true ; instantiation_error(Cantus-Counterpoint) ),
    ( same_length(Cantus,Counterpoint), length(Cantus,Length), Length >= 3 -> true
    ; domain_error(equal_length_first_species_lines,Cantus-Counterpoint) ),
    maplist(expert_valid_note,Cantus), maplist(expert_valid_note,Counterpoint),
    findall(F,expert_finding(Cantus,Counterpoint,Position,F),General),
    ( Scale==unknown -> ScaleFindings=[], NotEvaluated=[scale_membership,scale_direction,contour_preference]
    ; findall(F,expert_scale_finding(Scale,Cantus,Counterpoint,F),ScaleFindings),
      NotEvaluated=[contour_preference] ),
    append(General,ScaleFindings,Findings),
    findall(Id,(expert_rule(Id,_,_,_),expert_applicable_rule(Scale,Id)),Evaluated),
    Report = report{profile:existing_first_species,scale:Scale,coverage:partial,
                    evaluated_rules:Evaluated,not_evaluated:NotEvaluated,findings:Findings}.

expert_applicable_rule(unknown,Id) :- !, \+ memberchk(Id,[scale_membership,scale_direction]).
expert_applicable_rule(_,_).

expert_valid_note(Note) :-
    ( is_note(Note) -> true ; domain_error(piano_note,Note) ).

expert_boundary_distances(opening,_,[0,7,12]).
expert_boundary_distances(ending,above,[0,7,12]).
expert_boundary_distances(ending,below,[0,12]).

% Classify sounding consonance independently from position, endpoint rules,
% and the profile's separate major-tenth spacing limit.
expert_finding(C,P,_,Finding) :-
    nth1(I,C,CNote), nth1(I,P,PNote), interval(CNote,PNote,Distance),
    Class is Distance mod 12, \+ memberchk(Class,[0,3,4,7,8,9]),
    Finding=finding{rule:vertical_consonance,status:violation,severity:hard,
                    measures:[I],cantus:CNote,counterpoint:PNote,
                    interval_semitones:Distance,interval_class:Class}.

% Opening and ending distance restrictions are distinct from consonance and
% position. The upper final fifth is allowed; the lower final fifth is not.
expert_finding(C,P,Position,Finding) :-
    length(C,Length), member(Place-I,[opening-1,ending-Length]),
    nth1(I,C,CNote), nth1(I,P,PNote), interval(CNote,PNote,Distance),
    expert_boundary_distances(Place,Position,Allowed), \+ memberchk(Distance,Allowed),
    Finding=finding{rule:boundary_interval,status:violation,severity:hard,
                    measures:[I],place:Place,position:Position,cantus:CNote,
                    counterpoint:PNote,interval_semitones:Distance,allowed:Allowed}.
expert_finding(C,_,_,Finding) :-
    C=[Root|_], append(_,[Previous,Final],C), length(C,Length), Prev is Length-1,
    note_value(Root,R), note_value(Final,F), interval(Previous,Final,Step),
    ( R=:=F -> TonicMatch=true ; TonicMatch=false ),
    ( memberchk(Step,[1,2]) -> Stepwise=true ; Stepwise=false ),
    ( TonicMatch==true, Stepwise==true -> fail ; true ),
    Finding=finding{rule:cantus_cadence,status:violation,severity:hard,
                    measures:[Prev,Length],root:Root,cantus:[Previous,Final],
                    tonic_match:TonicMatch,stepwise:Stepwise,step_semitones:Step}.
expert_finding(C,P,_,Finding) :-
    C=[Root|_], append(_,[CPrev,CFinal],C), append(_,[PPrev,PFinal],P),
    \+ second_cadence(CPrev,CFinal,PPrev,PFinal,Root),
    length(C,Length), Prev is Length-1,
    note_value(Root,R), note_value(CPrev,A), note_value(CFinal,B),
    note_value(PPrev,X), note_value(PFinal,Y),
    CMotion is B-A, PMotion is Y-X,
    CDegree is (A-R) mod 12, PDegree is (X-R) mod 12, EndDegree is (Y-R) mod 12,
    ( abs(PMotion)=<2, abs(PMotion)>=1 -> CounterStep=true ; CounterStep=false ),
    ( CMotion*PMotion<0 -> Contrary=true ; Contrary=false ),
    ( memberchk([CDegree,PDegree,EndDegree],[[2,11,0],[11,2,0],[2,5,7]]) ->
        DegreesMatch=true ; DegreesMatch=false ),
    Finding=finding{rule:cadential_approach,status:violation,severity:hard,
                    measures:[Prev,Length],root:Root,cantus:[CPrev,CFinal],
                    counterpoint:[PPrev,PFinal],cantus_motion:CMotion,
                    counterpoint_motion:PMotion,counterpoint_step:CounterStep,
                    contrary:Contrary,degrees:[CDegree,PDegree,EndDegree],
                    degrees_match:DegreesMatch}.

% Pitch-span and extreme checks follow the first-species generator.
expert_finding(C,P,_,Finding) :-
    nth1(I,C,CNote), nth1(I,P,PNote), interval(CNote,PNote,Distance), Distance>16,
    Finding=finding{rule:voice_spacing,status:violation,severity:hard,
                    measures:[I],cantus:CNote,counterpoint:PNote,interval_semitones:Distance,limit:16}.
expert_finding(_,P,_,Finding) :-
    maplist(note_value,P,Values), min_list(Values,Min), max_list(Values,Max),
    Range is Max-Min, Range>16, length(P,Length), numlist(1,Length,Measures),
    Finding=finding{rule:melodic_range,status:violation,severity:hard,
                    measures:Measures,counterpoint:P,min_value:Min,max_value:Max,
                    interval_semitones:Range,limit:16}.
expert_finding(_,P,_,Finding) :-
    maplist(note_value,P,Values), min_list(Values,Min), max_list(Values,Max),
    member(Kind-Extreme,[low-Min,high-Max]), \+ unique_extreme(Values,Extreme),
    findall(I,nth1(I,Values,Extreme),Measures),
    findall(Note,(member(I,Measures),nth1(I,P,Note)),Notes),
    Finding=finding{rule:melodic_extreme,status:violation,severity:hard,
                    measures:Measures,kind:Kind,notes:Notes,pitch_value:Extreme}.
expert_finding(C,P,_,Finding) :-
    maplist(note_value,C,CV), maplist(note_value,P,PV),
    min_list(CV,CLow), max_list(CV,CHigh), min_list(PV,PLow), max_list(PV,PHigh),
    member(Kind-V1-V2,[low-CLow-PLow,high-CHigh-PHigh]), V1=:=V2,
    findall(I,nth1(I,CV,V1),CantusMeasures),
    findall(I,nth1(I,PV,V2),CounterMeasures),
    append(CantusMeasures,CounterMeasures,AllMeasures), sort(AllMeasures,Measures),
    CantusMeasures=[FirstCantus|_], CounterMeasures=[FirstCounter|_],
    nth1(FirstCantus,C,CNote), nth1(FirstCounter,P,PNote),
    Finding=finding{rule:shared_voice_extreme,status:violation,severity:hard,
                    measures:Measures,kind:Kind,pitch_value:V1,cantus_note:CNote,counterpoint_note:PNote,
                    cantus_measures:CantusMeasures,counterpoint_measures:CounterMeasures}.
% Like counterpoint_extreme_relation/4, the preference is considered only
% after both voices have different high and low sounding pitches.
expert_finding(C,P,_,Finding) :-
    maplist(note_value,C,CV), maplist(note_value,P,PV),
    min_list(CV,CLow), max_list(CV,CHigh), min_list(PV,PLow), max_list(PV,PHigh),
    CLow=\=PLow, CHigh=\=PHigh,
    member(Kind-CExtreme-PExtreme,[low-CLow-PLow,high-CHigh-PHigh]),
    findall(I,(nth1(I,CV,CExtreme),nth1(I,PV,PExtreme)),Measures), Measures=[First|_],
    nth1(First,C,CNote), nth1(First,P,PNote),
    Finding=finding{rule:shared_extreme_measure,status:preference,severity:preference,
                    kind:Kind,measures:Measures,cantus_note:CNote,counterpoint_note:PNote}.
expert_finding(C,P,_,Finding) :-
    C=[Root|_], nth1(I,C,CNote), nth1(I,P,PNote),
    note_value(Root,R), note_value(CNote,CV), note_value(PNote,PV),
    (CV-R) mod 12=:=11, (PV-CV) mod 12=:=0,
    Finding=finding{rule:leading_tone_doubling,status:violation,severity:hard,
                    measures:[I],root:Root,cantus:CNote,counterpoint:PNote}.

% These checks concern the counterpoint line. They intentionally reproduce
% species_transition/6 and mostly_steps/1 rather than isometric melody rules.
expert_finding(_,P,_,Finding) :-
    nth1(I,P,First), Next is I+1, nth1(Next,P,Second),
    note_value(First,A), note_value(Second,B), Motion is B-A,
    expert_melodic_interval_reason(Motion,Reason), Distance is abs(Motion),
    Finding=finding{rule:melodic_interval,status:violation,severity:hard,
                    measures:[I,Next],counterpoint:[First,Second],
                    motion_semitones:Motion,interval_semitones:Distance,reason:Reason}.
expert_finding(_,P,_,Finding) :-
    nth1(I,P,First), Middle is I+1, Last is I+2,
    nth1(Middle,P,Second), nth1(Last,P,Third),
    note_value(First,A), note_value(Second,B), note_value(Third,C),
    Leap is B-A, Recovery is C-B, abs(Leap)>4,
    \+ (abs(Recovery)=<2, Leap*Recovery<0),
    Finding=finding{rule:leap_recovery,status:violation,severity:hard,
                    measures:[I,Middle,Last],counterpoint:[First,Second,Third],
                    leap_semitones:Leap,recovery_semitones:Recovery}.
expert_finding(_,P,_,Finding) :-
    findall(D,(append(_,[A,B|_],P),interval(A,B,D)),Intervals),
    include(is_step,Intervals,Steps), length(Intervals,Total), length(Steps,Count),
    Count*2 =< Total, length(P,Length), numlist(1,Length,Measures),
    Finding=finding{rule:mostly_stepwise,status:violation,severity:hard,
                    measures:Measures,counterpoint:P,intervals_semitones:Intervals,
                    step_count:Count,interval_count:Total}.

expert_finding(C,P,Position,Finding) :-
    nth1(I,C,CNote), nth1(I,P,PNote),
    note_value(CNote,CV), note_value(PNote,PV),
    ( Position=above -> PV<CV ; PV>CV ),
    Finding=finding{rule:voice_crossing,status:violation,severity:hard,
                    measures:[I],cantus:CNote,counterpoint:PNote,position:Position}.
expert_finding(C,P,_,Finding) :-
    length(C,Length), nth1(I,C,CNote), I>1, I<Length, nth1(I,P,PNote),
    note_value(CNote,V), note_value(PNote,V),
    Finding=finding{rule:interior_unison,status:violation,severity:hard,
                    measures:[I],cantus:CNote,counterpoint:PNote}.
expert_finding(C,P,_,Finding) :-
    expert_transition(C,P,I,C1,C2,P1,P2,DC,DP,Old,New),
    DC*DP>0, memberchk(Old,[0,7]), Old=:=New,
    Next is I+1,
    Finding=finding{rule:parallel_perfect,status:violation,severity:hard,
                    measures:[I,Next],cantus:[C1,C2],counterpoint:[P1,P2],
                    interval_class:New}.
% Report non-parallel similar approaches separately; parallel perfects are
% already reported by parallel_perfect and are not duplicated here.
expert_finding(C,P,_,Finding) :-
    expert_transition(C,P,I,C1,C2,P1,P2,DC,DP,Old,New),
    DC*DP>0, memberchk(New,[0,7]), Old=\=New,
    Next is I+1,
    Finding=finding{rule:direct_perfect,status:violation,severity:hard,
                    measures:[I,Next],cantus:[C1,C2],counterpoint:[P1,P2],
                    previous_interval_class:Old,interval_class:New}.
% Mirror species_transition/6, including its at-or-above choice when the
% previous pitches are equal. Crossing is checked separately.
expert_finding(C,P,_,Finding) :-
    expert_transition(C,P,I,C1,C2,P1,P2,_,_,_,_),
    note_value(C1,A), note_value(C2,B), note_value(P1,X), note_value(P2,Y),
    ( X>=A -> Side=at_or_above, (Y<A -> CounterOverlap=true ; CounterOverlap=false),
               (B>X -> CantusOverlap=true ; CantusOverlap=false)
    ; Side=below, (Y>A -> CounterOverlap=true ; CounterOverlap=false),
                  (B<X -> CantusOverlap=true ; CantusOverlap=false) ),
    ( CounterOverlap==true -> true ; CantusOverlap==true ),
    Next is I+1,
    Finding=finding{rule:voice_overlap,status:violation,severity:hard,
                    measures:[I,Next],cantus:[C1,C2],counterpoint:[P1,P2],
                    previous_side:Side,cantus_overlaps:CantusOverlap,
                    counterpoint_overlaps:CounterOverlap}.
expert_finding(C,P,_,Finding) :-
    expert_transition(C,P,I,C1,C2,P1,P2,DC,DP,_,_), DC*DP<0,
    Next is I+1,
    Finding=finding{rule:contrary_motion,status:preference,severity:preference,
                    measures:[I,Next],cantus:[C1,C2],counterpoint:[P1,P2]}.
expert_finding(C,P,_,Finding) :-
    expert_imperfect_findings(C,P,Findings), member(Finding,Findings).

% The scale is explicit; minor's raised-seventh exception applies only in the
% penultimate measure, exactly as in species_scale_note/4.
expert_scale_finding(Scale,C,P,Finding) :-
    C=[Root|_], length(C,Length), member(Voice-Notes,[cantus-C,counterpoint-P]),
    nth1(I,Notes,Note), (I=:=Length-1 -> Place=penultimate ; Place=middle),
    \+ species_scale_note(Note,Root,Scale,Place),
    Finding=finding{rule:scale_membership,status:violation,severity:hard,
                    measures:[I],voice:Voice,note:Note,root:Root,scale:Scale,place:Place}.
expert_scale_finding(Scale,C,P,Finding) :-
    C=[Root|_], member(Voice-Notes,[cantus-C,counterpoint-P]),
    nth1(I,Notes,Before), Next is I+1, nth1(Next,Notes,Note),
    \+ check_scale_direction(Scale,Root,[Before,Note]),
    note_value(Root,R), note_value(Before,A), note_value(Note,B),
    Degree is (B-R) mod 12, Motion is B-A,
    Finding=finding{rule:scale_direction,status:violation,severity:hard,
                    measures:[I,Next],voice:Voice,notes:[Before,Note],root:Root,
                    scale:Scale,degree:Degree,motion_semitones:Motion}.

expert_melodic_interval_reason(Motion,repetition) :- Motion=:=0, !.
expert_melodic_interval_reason(Motion,descending_minor_sixth) :- Motion=:= -8, !.
expert_melodic_interval_reason(Motion,disallowed_interval) :-
    Distance is abs(Motion), \+ memberchk(Distance,[1,2,3,4,5,7,8,12]).

expert_transition(C,P,I,C1,C2,P1,P2,DC,DP,Old,New) :-
    nth1(I,C,C1), Next is I+1, nth1(Next,C,C2),
    nth1(I,P,P1), nth1(Next,P,P2),
    note_value(C1,A), note_value(C2,B), note_value(P1,X), note_value(P2,Y),
    DC is B-A, DP is Y-X, Old is abs(X-A) mod 12, New is abs(Y-B) mod 12.

% Match imperfect_parallel_pairs/5: identical successive sounding pairs do
% not reset or extend a run. Evidence records the last four distinct pairs.
expert_imperfect_findings(C,P,Findings) :-
    expert_imperfect_scan(C,P,1,none,0,[],Findings).
expert_imperfect_scan([],[],_,_,_,_,[]).
expert_imperfect_scan([C|Cs],[P|Ps],I,Previous,Run,History,Findings) :-
    note_value(C,CV), note_value(P,PV), imperfect_interval(CV,PV,Kind),
    ( Previous=previous(PC,PN,_), CV=:=PC, PV=:=PN ->
        NextRun=Run, NextHistory=History, Here=[]
    ; Previous=previous(PC,PN,PreviousKind), Kind\==none, Kind==PreviousKind,
      DC is CV-PC, DP is PV-PN, DC*DP>0 ->
        NextRun is Run+1, append(History,[entry(I,C,P)],Extended),
        expert_last_four(Extended,NextHistory),
        ( NextRun>3 ->
            maplist(expert_entry_measure,NextHistory,Measures),
            maplist(expert_entry_cantus,NextHistory,CantusNotes),
            maplist(expert_entry_counterpoint,NextHistory,CounterNotes),
            Here=[finding{rule:parallel_imperfect_run,status:preference,
                          severity:preference,measures:Measures,interval_kind:Kind,
                          cantus:CantusNotes,counterpoint:CounterNotes,penalty:1}]
        ; Here=[] )
    ; ( Kind==none -> NextRun=0, NextHistory=[]
      ; NextRun=1, NextHistory=[entry(I,C,P)] ), Here=[] ),
    Next is I+1,
    expert_imperfect_scan(Cs,Ps,Next,previous(CV,PV,Kind),NextRun,NextHistory,Tail),
    append(Here,Tail,Findings).
expert_last_four([_,A,B,C,D],[A,B,C,D]) :- !.
expert_last_four(History,History).
expert_entry_measure(entry(I,_,_),I).
expert_entry_cantus(entry(_,C,_),C).
expert_entry_counterpoint(entry(_,_,P),P).
