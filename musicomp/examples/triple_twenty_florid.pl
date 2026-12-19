:- ensure_loaded('../musicomp.pl').
:- use_module(library(filesex)).
:- initialization(main, main).

main :-
    make_directory_path('examples/triple_review'),
    Line = [[c,0,4],[b,0,3],[c,0,4],[d,0,4],
            [c,0,4],[e,0,4],[d,0,4],[c,0,4]],
    % Select different downbeat contours, not merely a moved ornament.
    findnsols(20,Counterpoint,
              distinct(Downbeats,
                  (triple_counterpoint(major,Line,above,florid,Counterpoint),
                   maplist(downbeat_pitch,Counterpoint,Downbeats))),Solutions),
    length(Solutions,20),
    File = 'examples/triple_review/twenty_florid_counterpoints.xml',
    write_triple_solutions_xml(Line,Solutions,above,File,piano),
    format('Wrote ~w~n',[File]),
    forall(nth1(Number,Solutions,Measures),
           (format('~nSolution ~d~n',[Number]),maplist(writeln,Measures))).

downbeat_pitch([note(Pitch,_,_)|_],Pitch).
