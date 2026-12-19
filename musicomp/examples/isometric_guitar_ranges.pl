:- ensure_loaded('../musicomp.pl').
:- use_module(library(filesex)).
:- initialization(main, main).

main :-
    make_directory_path('examples/triple_review'),
    example(minor,[c,0,4],up,[a,-1,4],6,
            'examples/triple_review/isometric_guitar_standard.xml'),
    example(major,[c,0,4],down,[d,0,3],6,
            'examples/triple_review/isometric_guitar_drop_d.xml').

example(Scale,Root,Direction,Extreme,Measure,File) :-
    once(isometric_phrase_extreme_guitar(Scale,Root,Direction,Extreme,Measure,Line,Tuning)),
    triple_isometric(Line,Measures),
    write_triple_musicxml([Measures],File,guitar),
    format('~w (required tuning: ~w)~n',[File,Tuning]),
    maplist(writeln,Measures).
