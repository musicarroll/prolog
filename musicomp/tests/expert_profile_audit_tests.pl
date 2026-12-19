:- begin_tests(expert_profile_audit).
:- ensure_loaded('../expert/analyze.pl').
:- use_module(library(solution_sequences)).

% First-species base plus the existing cross-voice hard-extreme check.
audit_engine_accepts(Scale,C,P,Position) :-
    once((first_species_base(Scale,C,Position,P),
          counterpoint_extreme_relation(C,first,P,_))).
audit_same_hard_result(Scale,C,P,Position) :-
    (audit_engine_accepts(Scale,C,P,Position) -> Expected=accepted ; Expected=rejected),
    expert_analyze(Scale,C,P,Position,R),
    (member(F,R.findings), F.severity==hard, F.status==violation -> Actual=rejected ; Actual=accepted),
    assertion(result(Scale,Position,C,P,Expected) == result(Scale,Position,C,P,Actual)),
    ( member(E,R.findings), E.rule==shared_extreme_measure -> Seen=shared_measure ; Seen=separate ),
    ( once(counterpoint_extreme_relation(C,first,P,Relation)) -> assertion(preference(Scale,Position,C,P,Seen)==preference(Scale,Position,C,P,Relation))
    ; assertion(Seen==separate) ).

audit_line(major,[[c,0,4],[b,0,3],[c,0,4],[d,0,4],
                  [c,0,4],[e,0,4],[d,0,4],[c,0,4]]).
audit_line(Scale,[[c,0,4],[d,0,4],[c,0,4],[f,0,3],
                  [g,0,3],[e,-1,4],[d,0,4],[c,0,4]]) :-
    memberchk(Scale,[minor,harmonic_minor,melodic_minor]).

audit_choices(above,[[c,0,4],[d,0,4],[e,0,4],[f,0,4],
                     [g,0,4],[a,0,4],[b,0,4],[c,0,5]]).
audit_choices(below,[[c,0,3],[e,0,3],[f,0,3],[g,0,3],
                     [a,0,3],[b,0,3],[c,0,4],[d,0,4]]).

test(exhaustive_short_lines_agree,
     [forall((member(Scale,[major,minor,harmonic_minor,melodic_minor]),
              member(Position,[above,below])))]) :-
    C=[[c,0,4],[d,0,4],[c,0,4]], audit_choices(Position,Choices),
    forall((member(A,Choices),member(B,Choices),member(D,Choices)),
           audit_same_hard_result(Scale,C,[A,B,D],Position)).

test(generated_lines_and_single_note_changes_agree,
     [forall((member(Scale,[major,minor,harmonic_minor,melodic_minor]),
              member(Position,[above,below])))]) :-
    once(audit_line(Scale,C)),
    once(findnsols(3,P,(first_species_base(Scale,C,Position,P),
                   counterpoint_extreme_relation(C,first,P,_)),Solutions)),
    length(Solutions,3),
    Choices=[[c,0,3],[f,0,3],[g,0,3],[b,0,3],[c,0,4],[d,0,4],
             [d,1,4],[e,0,4],[f,0,4],[g,0,4],[a,0,4],[b,0,4],[c,0,5]],
    forall(member(P,Solutions),
        (audit_same_hard_result(Scale,C,P,Position),
         forall((nth1(I,P,_,Rest),member(Note,Choices),nth1(I,Changed,Note,Rest)),
                audit_same_hard_result(Scale,C,Changed,Position)),
         forall((nth1(I,C,_,Rest),member(Note,Choices),nth1(I,ChangedCantus,Note,Rest)),
                audit_same_hard_result(Scale,ChangedCantus,P,Position)))).

:- end_tests(expert_profile_audit).
