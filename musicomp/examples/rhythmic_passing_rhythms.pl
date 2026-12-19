:- ensure_loaded('../musicomp.pl').
:- initialization(main, main).

main :-
    example(held),
    example(late).

example(Kind) :-
    ( Kind = held ->
        Bar = [note([d,0,4],quarter,none),note([e,0,4],quarter,none),note([f,0,4],half,none)],
        Next = [c,0,4],
        Shape = [note(_,dotted_quarter,none),note(_,eighth,none),note(_,half,_)]
    ; Bar = [note([d,0,4],dotted_half,none),note([e,0,4],quarter,none)],
      Next = [f,0,4],
      Shape = [note(_,half,none),note(_,quarter,none),note([a,0,4],eighth,none),note([g,0,4],eighth,none)] ),
    Cantus = [[note([c,0,4],whole,none)],
              [note([b,0,3],dotted_half,none),note([b,0,3],quarter,none)],
              [note([c,0,4],whole,none)],Bar,[note(Next,whole,none)],
              [note([e,0,4],whole,none)],[note([d,0,4],whole,none)],
              [note([c,0,4],whole,none)]],
    length(Counterpoint,8), nth0(3,Counterpoint,Shape),
    ( Kind = late -> nth0(4,Counterpoint,[note([a,0,4],_,_)|_]) ; true ),
    rhythmic_cantus_input(major,Cantus,Anchors),
    ( nb_current(musicomp_rhythmic_cantus,Old) -> Previous = some(Old) ; Previous = none ),
    setup_call_cleanup(nb_setval(musicomp_rhythmic_cantus,Cantus),
        once((fifth_species_base(major,Anchors,above,Counterpoint),
              rhythmic_counterpoint_valid(Cantus,Counterpoint,above),
              rhythmic_interior_unison_penalty(Cantus,Counterpoint,0),
              forall((member(M,Cantus),member(note(N,_,_),M)),fifth_pitch_in_range(40,88,N)),
              forall((member(M,Counterpoint),member(note(N,_,_),M)),fifth_pitch_in_range(40,88,N)))),
        restore_rhythmic_cantus(Previous)),
    format(atom(File),'examples/florid_review/rhythmic_passing_~w.xml',[Kind]),
    write_fifth_species_rhythmic_xml(Cantus,Counterpoint,above,File,guitar),
    format('~w~nCantus:~n',[File]), maplist(writeln,Cantus),
    writeln('Counterpoint:'), maplist(writeln,Counterpoint).
