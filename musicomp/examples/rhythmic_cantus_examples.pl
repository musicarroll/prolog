:- ensure_loaded('../musicomp.pl').
:- use_module(library(filesex)).
:- initialization(main, main).
main :-
    make_directory_path('examples/florid_review'),
    Counterpoint = [[rest(half),note([c,0,5],half,none)],
        [note([d,0,5],quarter,none),note([e,0,5],eighth,none),note([d,0,5],eighth,none),note([g,0,4],half,start)],
        [note([g,0,4],half,stop),note([a,0,4],half,none)],
        [note([f,0,4],half,none),note([a,0,4],half,start)],
        [note([a,0,4],half,stop),note([g,0,4],half,start)],
        [note([g,0,4],quarter,stop),note([b,0,4],quarter,none),note([c,0,5],half,start)],
        [note([c,0,5],half,stop),note([b,0,4],half,none)],
        [note([c,0,5],whole,none)]],
    NeighborBar = [note([d,0,4],quarter,none),note([e,0,4],quarter,none),note([d,0,4],half,none)],
    PassingBar = [note([d,0,4],quarter,none),note([e,0,4],quarter,none),note([f,0,4],half,none)],
    example(NeighborBar,Counterpoint,'examples/florid_review/rhythmic_quarter_neighbor.xml'),
    example(PassingBar,Counterpoint,'examples/florid_review/rhythmic_quarter_passing.xml').
example(Bar,P,File) :-
    C = [[note([c,0,4],whole,none)],
         [note([b,0,3],dotted_half,none),note([b,0,3],quarter,none)],
         [note([c,0,4],whole,none)],Bar,[note([c,0,4],whole,none)],
         [note([e,0,4],whole,none)],[note([d,0,4],whole,none)],
         [note([c,0,4],whole,none)]],
    once(rhythmic_cantus_input(major,C,Anchors)), once(rhythmic_counterpoint_valid(C,P,above)), rhythmic_interior_unison_penalty(C,P,0),
    fifth_score_attacks(Anchors,P,_), grabner_ties_valid(P),
    forall((member(M,C),member(note(N,_,_),M)),fifth_pitch_in_range(40,88,N)),
    forall((member(M,P),member(note(N,_,_),M)),fifth_pitch_in_range(40,88,N)),
    write_fifth_species_rhythmic_xml(C,P,above,File,guitar),
    format('~w~nCantus:~n',[File]),maplist(writeln,C),writeln('Counterpoint:'),maplist(writeln,P).
