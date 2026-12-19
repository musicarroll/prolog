% Explicit exceptions for a documented crossing at one measure.
% Its existing adjacent overlap findings are recorded separately and may be
% reused only with the exact same transition evidence.
expert_annotate_crossing(Scale,Position,Cantus,Counterpoint,Measure,Rationale,Exception) :-
    must_be(integer,Measure),
    ( atom(Rationale) -> atom_string(Rationale,Text)
    ; must_be(string,Rationale), Text=Rationale ),
    normalize_space(string(Trimmed),Text),
    ( Trimmed\=="" -> true ; domain_error(nonempty_exception_rationale,Rationale) ),
    expert_analyze(Scale,Cantus,Counterpoint,Position,Report),
    length(Cantus,Length),
    ( Measure>=1, Measure=<Length -> true ; domain_error(crossing_measure,Measure) ),
    ( once((member(F,Report.findings),F.rule==voice_crossing,F.measures==[Measure])) -> true
    ; domain_error(voice_crossing_finding,Measure) ),
    Before is Measure-1, After is Measure+1,
    findall(Overlap,(member(Overlap,Report.findings),Overlap.rule==voice_overlap,
                     (Overlap.measures==[Before,Measure];Overlap.measures==[Measure,After])),Related),
    Exception=exception{profile:existing_first_species,scale:Scale,position:Position,
        rule:voice_crossing,measures:F.measures,cantus:F.cantus,
        counterpoint:F.counterpoint,rationale:Text,finding:F,related_overlaps:Related,
        source:source{cantus:Cantus,counterpoint:Counterpoint}}.

% Origin metadata is supplied by the caller and does not establish authorship.
expert_annotate_crossing(Scale,Position,Cantus,Counterpoint,Measure,Rationale,Origin,Exception) :-
    must_be(dict,Origin),
    ( acyclic_term(Origin), expert_data_ground(Origin) -> true ; instantiation_error(Origin) ),
    expert_annotate_crossing(Scale,Position,Cantus,Counterpoint,Measure,Rationale,Base),
    put_dict(origin,Base.source,Origin,Source), put_dict(source,Base,Source,Exception).

% Recreate the annotation from its original passage to detect altered scope.
expert_valid_crossing_exception(Scale,Position,Length,Exception,Verified) :-
    must_be(dict,Exception),
    ( acyclic_term(Exception), expert_data_ground(Exception) -> true ; instantiation_error(Exception) ),
    expert_required(Exception,source,Source), must_be(dict,Source),
    expert_required(Source,cantus,Cantus), expert_required(Source,counterpoint,Counterpoint),
    expert_required(Exception,measures,Measures),
    ( Measures=[Index], integer(Index), Index>=1, Index=<Length -> true
    ; domain_error(exception_measures,Measures) ),
    expert_required(Exception,rationale,Rationale),
    ( catch((get_dict(origin,Source,Origin) ->
                expert_annotate_crossing(Scale,Position,Cantus,Counterpoint,Index,Rationale,Origin,Verified)
            ; expert_annotate_crossing(Scale,Position,Cantus,Counterpoint,Index,Rationale,Verified)),_,fail),
      put_dict(rationale,Exception,Verified.rationale,Normalized),
      expert_equal_data(Normalized,Verified) -> true
    ; domain_error(crossing_exception,Exception) ).

% JSON discards Prolog dict tags; compare their keys and values, not tags.
expert_equal_data(A,B) :- is_dict(A), is_dict(B), !,
    dict_pairs(A,_,APairs), dict_pairs(B,_,BPairs),
    same_length(APairs,BPairs), maplist(expert_equal_pair,APairs,BPairs).
expert_equal_data(A,B) :- is_list(A), is_list(B), !,
    same_length(A,B), maplist(expert_equal_data,A,B).
expert_equal_data(A,B) :- A==B.
expert_equal_pair(Key-A,Key-B) :- expert_equal_data(A,B).
expert_data_ground(Value) :- is_dict(Value), !,
    dict_pairs(Value,_,Pairs), forall(member(_-Item,Pairs),expert_data_ground(Item)).
expert_data_ground(Value) :- is_list(Value), !, maplist(expert_data_ground,Value).
expert_data_ground(Value) :- ground(Value).

expert_exception_request(Request,Scale,Position,Length,Scopes) :-
    ( get_dict(exceptions,Request,Items) ->
        must_be(list,Items),
        ( Items=[] -> Scopes=[]
        ; (get_dict(allow_exceptions,Request,true) -> true
          ; domain_error(explicit_exception_opt_in,Items)),
          maplist(expert_valid_crossing_exception(Scale,Position,Length),Items,Validated),
          findall(Measures,(member(E,Validated),Measures=E.measures),All),
          sort(All,Unique),
          ( same_length(All,Unique) -> Scopes=Validated
          ; domain_error(duplicate_exception_measures,All) ) )
    ; Scopes=[] ).

% The ordinary engine's rules are retained except for the exact crossing and
% recorded, adjacent overlap findings. A final analyzer check rejects any
% other hard finding, including parallel and direct perfect intervals.
expert_exception_first_base(Scale,Cantus,Position,Scopes,Counterpoint) :-
    Cantus=[Root|_],
    expert_exception_candidate(Root,Root,Scale,Position,start,1,Scopes,First),
    Counterpoint=[First|Tail], Cantus=[_|Rest],
    expert_exception_tail(Rest,Root,Scale,Position,Root,First,none,1,Scopes,Tail),
    counterpoint_static_spacing(Cantus,first,Counterpoint),
    counterpoint_leading_tone_downbeats(Cantus,first,Counterpoint),
    check_scale_direction(Scale,Root,Counterpoint),
    mostly_steps(Counterpoint), range_within(Counterpoint), unique_extremes(Counterpoint),
    counterpoint_extreme_relation(Cantus,first,Counterpoint,_),
    expert_analyze(Scale,Cantus,Counterpoint,Position,Report),
    forall((member(F,Report.findings),F.severity==hard,F.status==violation),
           expert_finding_is_allowed(F,Scopes)).

expert_exception_tail([C],Root,Scale,Position,PreviousC,Previous,PreviousLeap,Index,Scopes,[N]) :-
    Measure is Index+1,
    expert_exception_candidate(C,Root,Scale,Position,end,Measure,Scopes,N),
    expert_exception_transition(PreviousC,C,Previous,N,PreviousLeap,_,Index,Scopes),
    second_cadence(PreviousC,C,Previous,N,Root).
expert_exception_tail([C,Next|Cs],Root,Scale,Position,PreviousC,Previous,PreviousLeap,Index,Scopes,[N|Ns]) :-
    ( Cs=[] -> Place=penultimate ; Place=middle ),
    Measure is Index+1,
    expert_exception_candidate(C,Root,Scale,Position,Place,Measure,Scopes,N),
    expert_exception_transition(PreviousC,C,Previous,N,PreviousLeap,Leap,Index,Scopes),
    expert_exception_tail([Next|Cs],Root,Scale,Position,C,N,Leap,Measure,Scopes,Ns).

expert_exception_candidate(C,Root,Scale,Position,Place,_,_,N) :-
    species_candidate(C,Root,Scale,Position,Place,N).
expert_exception_candidate(C,Root,Scale,Position,Place,Measure,Scopes,N) :-
    member(E,Scopes), E.measures==[Measure], E.cantus==C,
    N=E.counterpoint, note_value(C,CV), note_value(N,NV),
    ( Position==above -> NV<CV ; NV>CV ),
    Distance is abs(NV-CV), Distance=<16,
    once(species_distance(Place,Position,Distance)),
    canonical_note(N,N), once(species_scale_note(N,Root,Scale,Place)).

expert_exception_transition(C1,C2,N1,N2,PreviousLeap,Leap,Index,Scopes) :-
    ( species_transition(C1,C2,N1,N2,PreviousLeap,Leap) -> true
    ; expert_scope_overlap(Scopes,Index,C1,C2,N1,N2),
      expert_crossing_transition(C1,C2,N1,N2,PreviousLeap,Leap) ).

% Same melodic and perfect-interval checks as species_transition/6, with only
% its overlap condition omitted after an exact recorded overlap has matched.
expert_crossing_transition(C1,C2,N1,N2,PreviousLeap,Leap) :-
    maplist(note_value,[C1,C2,N1,N2],[A,B,X,Y]),
    DC is B-A, DN is Y-X, Abs is abs(DN),
    memberchk(Abs,[1,2,3,4,5,7,8,12]),
    ( Abs=:=8 -> DN>0 ; true ),
    ( PreviousLeap=leap(Old) -> Abs=<2, Old*DN<0 ; true ),
    ( Abs>4 -> Leap=leap(DN) ; Leap=none ),
    NewInterval is abs(Y-B) mod 12,
    ( memberchk(NewInterval,[0,7]) -> DC*DN=<0 ; true ).

expert_scope_overlap(Scopes,Index,C1,C2,N1,N2) :-
    Next is Index+1, member(E,Scopes), member(F,E.related_overlaps),
    F.measures==[Index,Next], F.cantus==[C1,C2], F.counterpoint==[N1,N2], !.
expert_finding_is_allowed(F,Scopes) :-
    ( F.rule==voice_crossing ->
        member(E,Scopes), expert_equal_data(F,E.finding)
    ; F.rule==voice_overlap ->
        member(E,Scopes), member(Recorded,E.related_overlaps), expert_equal_data(F,Recorded) ).
