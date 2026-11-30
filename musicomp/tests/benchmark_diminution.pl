% Run from the project directory: swipl -q -s tests/benchmark_diminution.pl
:- ensure_loaded('../musicomp.pl').
:- initialization(main, main).

benchmark_line(major, [c,0,4], [[c,0,4],[b,0,3],[c,0,4],[d,0,4],
                                [c,0,4],[e,0,4],[d,0,4],[c,0,4]]).
benchmark_line(dorian, [d,0,4], [[d,0,4],[c,0,4],[d,0,4],[e,0,4],
                                 [d,0,4],[f,0,4],[e,0,4],[d,0,4]]).

main :-
    forall((benchmark_line(Scale,Root,Line),
            member(Mode,[halves,quarters,neighbors,syncopated,mixed]),
            member(Count,[1,20])),
           benchmark_case(Scale,Root,Line,Mode,Count)).

benchmark_case(Scale, Root, Line, Mode, Count) :-
    statistics(walltime,[Start,_]), statistics(inferences,Before),
    catch((call_with_time_limit(10,
               findnsols(Count,Variation,
                          diminution(Scale,Root,Line,Mode,Variation),Solutions)),
           length(Solutions,Found), Status = Found),
          time_limit_exceeded, Status = timeout),
    statistics(walltime,[End,_]), statistics(inferences,After),
    Milliseconds is End-Start, Inferences is After-Before,
    format('~w ~w requested=~d found=~w time=~dms inferences=~d~n',
           [Scale,Mode,Count,Status,Milliseconds,Inferences]).
