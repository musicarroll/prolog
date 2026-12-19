:- begin_tests(expert_third_species).
:- ensure_loaded('../expert/third_species.pl').

fixture(cantus,[[c,0,4],[b,0,3],[g,0,4],[d,0,4],[c,0,4],[e,0,4],[d,0,4],[c,0,4]]).
fixture(counterpoint,[[c,0,5],[b,0,4],[a,0,4],[g,0,4],[d,0,5],[c,0,5],[b,0,4],[d,0,5],
    [e,0,5],[d,0,5],[e,0,5],[e,0,4],[f,0,4],[g,0,4],[a,0,4],[b,0,4],
    [c,0,5],[b,0,4],[a,0,4],[g,0,4],[c,0,5],[b,0,4],[c,0,5],[e,0,5],
    [f,0,5],[d,0,5],[c,0,5],[b,0,4],[c,0,5]]).
annotation(E) :- fixture(cantus,C),fixture(counterpoint,P),
    expert_third_annotate_crossing(major,above,C,P,3,4,'Crossing for review',E).

test(explains_crossing_and_exact_adjacent_overlaps) :-
    fixture(cantus,C),fixture(counterpoint,P),annotation(E),
    expert_third_analyze(major,C,P,above,R),R.coverage==partial,
    once((member(F,R.findings),F.rule==voice_crossing,F.measures==[3],F.beat=:=4,
          expert_third_explanation(F,Text),string(Text.text))),
    maplist(get_dict(index),E.related_overlaps,[11,12]),
    \+ third_species_base(ordered,major,C,above,P),
    once(expert_third_exception_base(major,C,above,[E],P)).

test(exception_scope_requires_explicit_opt_in,
     [throws(error(domain_error(explicit_exception_opt_in,_),_))]) :-
    annotation(E),expert_third_exception_request(request{exceptions:[E]},major,above,8,_).

test(tampered_crossing_evidence_rejected,
     [throws(error(domain_error(third_crossing_exception,_),_))]) :-
    annotation(E),put_dict(related_overlaps,E,[],Bad),expert_third_valid_exception(major,above,8,Bad,_).

test(exception_cannot_authorize_other_crossing) :-
    fixture(cantus,C),fixture(counterpoint,P),annotation(E),
    nth1(11,P,_,Rest),nth1(11,Bad,[f,0,4],Rest),
    \+ expert_third_exception_base(major,C,above,[E],Bad).

test(crossing_does_not_waive_perfect_motion) :-
    annotation(E),
    \+ expert_third_transition([c,0,4],[d,0,4],[e,0,4],[a,0,4],none,_,11,[E]),
    \+ third_species_accented_perfect_rule([c,0,4],[d,0,4],[g,0,4],[e,0,4],[a,0,4]).

test(scoped_overlap_does_not_waive_direct_perfect) :-
    C1=[c,0,4],C2=[g,0,4],P1=[b,0,3],P2=[c,0,4],
    T=transition{index:1,cantus:[C1,C2],counterpoint:[P1,P2]},
    E=exception{related_overlaps:[T]},
    \+ expert_third_transition(C1,C2,P1,P2,none,_,1,[E]).

test(explains_old_accented_fifths) :-
    C=[[c,0,4],[d,0,4],[c,0,4]],
    P=[[c,0,5],[b,0,4],[g,0,4],[f,0,4],[a,0,4],[g,0,4],[f,0,4],[b,0,4],[c,0,5]],
    expert_third_analyze(major,C,P,above,R),
    once((member(F,R.findings),F.rule==accented_perfect,F.measures==[1,2],F.beat=:=3)).

test(explains_dissonance_and_melodic_motion) :-
    C=[[c,0,4],[d,0,4],[c,0,4]],
    P=[[c,0,5],[e,0,5],[f,0,5],[a,0,5],[d,0,5],[d,0,5],[f,0,4],[b,0,4],[c,0,5]],
    expert_third_analyze(major,C,P,above,R),
    once((member(F,R.findings),F.rule==weak_dissonance,F.measures==[1],F.beat=:=3)),
    once((member(G,R.findings),G.rule==melodic_interval,G.measures==[2],G.beat=:=1)),
    once((member(H,R.findings),H.rule==leap_recovery,H.measures==[1],H.beat=:=4)),
    forall(member(Item,R.findings),expert_third_explanation(Item,_)).

test(ordinary_and_scoped_engine_match_ground_lines, [nondet]) :-
    C=[[c,0,4],[d,0,4],[c,0,4]],
    findnsols(8,P,(third_species_base(ordered,major,C,above,P),counterpoint_extreme_relation(C,third,P,_)),Lines),
    Lines\=[],forall(member(Line,Lines),once(expert_third_exception_base(major,C,above,[],Line))).

test(ordinary_and_scoped_engine_reject_same_single_note_changes) :-
    C=[[c,0,4],[d,0,4],[c,0,4]],
    once((third_species_base(ordered,major,C,above,P),counterpoint_extreme_relation(C,third,P,_))),
    Choices=[[b,0,3],[c,0,4],[d,0,4],[e,0,4],[f,0,4],[g,0,4],[a,0,4],[b,0,4],[c,0,5]],
    forall((between(1,9,I),member(Note,Choices),nth1(I,P,_,Rest),nth1(I,Changed,Note,Rest)),
        ((once((third_species_base(ordered,major,C,above,Changed),
                counterpoint_extreme_relation(C,third,Changed,_))) -> Expected=accept ; Expected=reject),
         (once(expert_third_exception_base(major,C,above,[],Changed)) -> Actual=accept ; Actual=reject),
         assertion(Expected==Actual))).

:- end_tests(expert_third_species).
