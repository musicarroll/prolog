:- ensure_loaded('../musicomp.pl').
:- use_module(library(filesex)).
:- initialization(main, main).

main :-
    make_directory_path('examples/triple_review'),
    Line = [[c,0,4],[b,0,3],[c,0,4],[d,0,4],
            [c,0,4],[e,0,4],[d,0,4],[c,0,4]],
    triple_isometric(Line,Cantus),
    write_triple_musicxml([Cantus],'examples/triple_review/isometric.xml',guitar),
    show('Isometric cantus',Cantus),
    forall(member(Mode,[quarters,triplets]),
        (once(triple_diminution(major,[c,0,4],Line,Mode,Variation)),
         format(atom(File),'examples/triple_review/diminution_~w.xml',[Mode]),
         write_triple_musicxml([Variation],File,guitar), show(File,Variation))),
    forall(member(Style,[first,third,triplets]),
        (once(triple_counterpoint_guitar(major,Line,above,Style,Counterpoint)),
         format(atom(File),'examples/triple_review/counterpoint_~w.xml',[Style]),
         write_triple_counterpoint_xml(Line,Counterpoint,above,File,guitar),
         show(File,Counterpoint))).
show(Label,Measures) :- format('~w~n',[Label]), maplist(writeln,Measures).
