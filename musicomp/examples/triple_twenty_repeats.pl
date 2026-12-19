:- ensure_loaded('../musicomp.pl').
:- use_module(library(filesex)).
:- initialization(main, main).

main :-
    make_directory_path('examples/triple_review'),
    Line = [[c,0,4],[b,0,3],[c,0,4],[d,0,4],
            [c,0,4],[e,0,4],[d,0,4],[c,0,4]],
    set_random(seed(42)),
    findnsols(20,Counterpoint,
              triple_counterpoint(major,Line,above,first,Counterpoint),Solutions),
    length(Solutions,20),
    File = 'examples/triple_review/twenty_counterpoints_repeated.xml',
    write_triple_solutions_xml(Line,Solutions,above,File,piano),
    format('Wrote ~w~n',[File]),
    forall(nth1(Number,Solutions,Measures),
           (format('~nSolution ~d~n',[Number]),maplist(writeln,Measures))).
