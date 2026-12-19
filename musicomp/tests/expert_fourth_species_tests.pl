:- begin_tests(expert_fourth_species).
:- ensure_loaded('../expert/fourth_species.pl').

fixture(cantus,[[c,0,4],[g,0,4],[f,0,3],[f,0,4],[e,0,4],[d,0,4],[c,0,4]]).
fixture(counterpoint,[[rest,[c,0,4]],[tie([c,0,4]),[e,0,4]],[tie([e,0,4]),[d,0,4]],
    [tie([d,0,4]),[a,0,4]],[tie([a,0,4]),[g,0,4]],[[a,0,4],[b,0,4]],[[c,0,5]]]).
annotations(Es) :- fixture(cantus,C),fixture(counterpoint,P),
    findall(E,(member(M-B,[2-1,2-3,4-1]),
      expert_fourth_annotate_crossing(major,above,C,P,M,B,'Intentional crossing',E)),Es).

test(explains_crossing_and_scoped_overlaps) :-
    fixture(cantus,C),fixture(counterpoint,P),annotations(Es),
    expert_fourth_analyze(major,C,P,above,R),R.coverage==partial,
    include(is_crossing,R.findings,Findings),length(Findings,3),
    forall(member(F,Findings),(expert_fourth_explanation(F,E),string(E.text))),
    \+ fourth_species_base(major,C,above,P),
    once(expert_fourth_exception_base(major,C,above,Es,P)),
    Es=[_,_,Last],length(Last.related_overlaps,2).
is_crossing(F) :- F.rule==voice_crossing.

test(no_crossing_permission_omits_no_other_restrictions) :-
    fixture(cantus,C),fixture(counterpoint,P),annotations([E1,E2,_]),
    \+ expert_fourth_exception_base(major,C,above,[E1,E2],P).

test(explicit_opt_in_required, [throws(error(domain_error(explicit_exception_opt_in,_),_))]) :-
    annotations([E|_]),expert_fourth_exception_request(request{exceptions:[E]},major,above,7,_).

test(tampered_overlap_rejected, [throws(error(domain_error(fourth_crossing_exception,_),_))]) :-
    annotations([_,_,E]),put_dict(related_overlaps,E,[],Bad),expert_fourth_valid_exception(major,above,7,Bad,_).

test(tied_barline_overlap_must_match_recorded_evidence) :-
    annotations([E|_]),
    expert_fourth_tie_transition([c,0,4],[g,0,4],[c,0,4],above,2,[E]),
    \+ expert_fourth_tie_transition([b,0,3],[g,0,4],[c,0,4],above,2,[E]),
    \+ expert_fourth_tie_transition([c,0,4],[g,0,4],[c,0,4],above,2,[]),
    expert_fourth_tie_transition([c,0,4],[d,0,4],[c,0,4],below,2,[]).

test(scoped_transition_does_not_allow_direct_fifth) :-
    C1=[c,0,4],C2=[g,0,4],P1=[b,0,3],P2=[c,0,4],
    T=transition{from:[1,3],to:[2,1],cantus:[C1,C2],counterpoint:[P1,P2]},
    E=exception{related_overlaps:[T]},
    \+ expert_fourth_transition(C1,C2,P1,P2,none,_,[1,3],[2,1],[E]),
    \+ fourth_weak_perfect_rule([c,0,4],[e,0,4],[g,0,4],[b,0,4]).

test(unison_is_reported_as_preference) :-
    C=[[c,0,4],[d,0,4],[f,0,4],[e,0,4],[d,0,4],[c,0,4]],
    P=[[rest,[g,0,4]],[tie([g,0,4]),[f,0,4]],[tie([f,0,4]),[a,0,4]],
       [tie([a,0,4]),[g,0,4]],[[a,0,4],[b,0,4]],[[c,0,5]]],
    expert_fourth_analyze(major,C,P,above,R),
    once((member(F,R.findings),F.rule==interior_unison,F.measures==[3],F.beat=:=1,F.severity==preference)).

test(explains_full_measure_span_even_when_each_pitch_is_near_cantus) :-
    C=[[c,0,4],[d,0,4],[c,0,4]],
    P=[[rest,[c,0,5]],[tie([c,0,5]),[g,0,3]],[[c,0,4]]],
    expert_fourth_analyze(major,C,P,above,R),
    once((member(F,R.findings),F.rule==bar_span,F.measures==[2])),
    \+ (member(G,R.findings),G.rule==voice_spacing,G.measures==[2]).

test(weak_beat_fifths_are_explained) :-
    C=[[c,0,4],[e,0,4],[d,0,4],[f,0,4],[e,0,4],[d,0,4],[c,0,4]],
    P=[[rest,[g,0,4]],[tie([g,0,4]),[b,0,4]],[tie([b,0,4]),[a,0,4]],
       [tie([a,0,4]),[d,0,5]],[tie([d,0,5]),[c,0,5]],
       [tie([c,0,5]),[b,0,4]],[[c,0,5]]],
    expert_fourth_analyze(major,C,P,above,R),
    once((member(F,R.findings),F.rule==weak_beat_perfect,F.measures==[1,2])).
test(crossing_scopes_do_not_waive_weak_fifths) :-
    annotations(Scopes),
    C=[[c,0,4],[e,0,4],[d,0,4],[f,0,4],[e,0,4],[d,0,4],[c,0,4]],
    P=[[rest,[g,0,4]],[tie([g,0,4]),[b,0,4]],[tie([b,0,4]),[a,0,4]],
       [tie([a,0,4]),[d,0,5]],[tie([d,0,5]),[c,0,5]],
       [tie([c,0,5]),[b,0,4]],[[c,0,5]]],
    \+ expert_fourth_exception_base(major,C,above,Scopes,P).

test(scoped_engine_matches_strict_generated_lines) :-
    C=[[c,0,4],[d,0,4],[c,0,4],[f,0,4],[e,0,4],[d,0,4],[c,0,4]],
    forall(member(Position,[above,below]),
      (once((fourth_species_base(major,C,Position,P),counterpoint_extreme_relation(C,fourth,P,_))),
       once(expert_fourth_exception_base(major,C,Position,[],P)))).

test(scoped_engine_matches_strict_short_tied_lines) :-
    C=[[c,0,4],[d,0,4],[c,0,4]],
    Choices=[[b,0,3],[c,0,4],[d,0,4],[e,0,4],[f,0,4],[g,0,4],[a,0,4],[b,0,4],[c,0,5]],
    forall((member(Position,[above,below]),member(A,Choices),member(B,Choices),member(D,Choices),
            P=[[rest,A],[tie(A),B],[D]]),
      ((once((fourth_species_base(major,C,Position,P),counterpoint_extreme_relation(C,fourth,P,_))) -> Expected=accept ; Expected=reject),
       (once(expert_fourth_exception_base(major,C,Position,[],P)) -> Actual=accept ; Actual=reject),
       assertion(Expected==Actual))).

test(scoped_engine_matches_strict_short_untied_lines) :-
    C=[[c,0,4],[d,0,4],[c,0,4]],
    Starts=[[c,0,4],[g,0,4],[c,0,5]],StrongNotes=[[e,0,4],[f,0,4],[g,0,4],[a,0,4]],
    WeakNotes=[[b,0,3],[f,0,4],[b,0,4]],
    forall((member(Position,[above,below]),member(A,Starts),member(B,StrongNotes),
            member(D,WeakNotes),member(E,Starts),P=[[rest,A],[B,D],[E]]),
      ((once((fourth_species_base(major,C,Position,P),counterpoint_extreme_relation(C,fourth,P,_))) -> Expected=accept ; Expected=reject),
       (once(expert_fourth_exception_base(major,C,Position,[],P)) -> Actual=accept ; Actual=reject),
       assertion(Expected==Actual))).

test(cantus_search_returns_valid_alternative) :-
    C=[[c,0,4],[d,0,4],[c,0,4],[f,0,4],[e,0,4],[d,0,4],[c,0,4]],
    P=[[rest,[c,0,4]],[tie([c,0,4]),[b,0,3]],[tie([b,0,3]),[a,0,3]],
       [tie([a,0,3]),[d,0,4]],[tie([d,0,4]),[c,0,4]],
       [tie([c,0,4]),[b,0,3]],[[c,0,4]]],
    once(expert_fourth_cantus_candidate(major,C,P,below,Alternative)),
    Alternative\==C,once(fourth_species_base(major,Alternative,below,P)).

:- end_tests(expert_fourth_species).
