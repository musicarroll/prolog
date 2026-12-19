:- ensure_loaded('../musicomp.pl').
:- use_module(library(filesex)).
:- initialization(main, main).

% Fixed generated lines keep the listening examples reproducible even if the
% randomized search order changes. Run from the repository root.
main :-
    make_directory_path('examples/fifth_species_review'),
    forall(review_score(Name, Position, Cantus, Line),
           write_review_score(Name, Position, Cantus, Line)).

write_review_score(Name, Position, Cantus, Line) :-
    once(fifth_species_base(major, Cantus, Position, Line)),
    counterpoint_extreme_relation(Cantus, fifth, Line, _),
    format(atom(File), 'examples/fifth_species_review/~w.musicxml', [Name]),
    format(atom(Title), 'Fifth species ~w', [Name]),
    write_fifth_species_xml(Cantus, Line, Position, File, piano, Title),
    format('Wrote ~w~n', [File]).

review_score('01-above', above,
    [[c,0,4],[d,0,4],[e,0,4],[g,0,4],[f,0,4],[e,0,4],[d,0,4],[c,0,4]],
    [[rest(half),note([c,0,5],half,start)],
     [note([c,0,5],half,stop),note([b,0,4],half,start)],
     [note([b,0,4],quarter,stop),note([g,0,4],quarter,none),note([c,0,5],half,start)],
     [note([c,0,5],half,stop),note([b,0,4],half,none)],
     [note([a,0,4],quarter,none),note([b,0,4],quarter,none),note([c,0,5],half,none)],
     [note([e,0,5],quarter,none),note([f,0,5],eighth,none),note([e,0,5],eighth,none),note([c,0,5],half,start)],
     [note([c,0,5],half,stop),note([b,0,4],half,none)],
     [note([c,0,5],whole,none)]]).

review_score('02-below', below,
    [[c,0,4],[d,0,4],[e,0,4],[g,0,4],[f,0,4],[e,0,4],[d,0,4],[c,0,4]],
    [[rest(half),note([c,0,4],half,start)],
     [note([c,0,4],half,stop),note([b,0,3],half,start)],
     [note([b,0,3],half,stop),note([a,0,3],half,none)],
     [note([b,0,3],quarter,none),note([a,0,3],quarter,none),note([g,0,3],half,none)],
     [note([a,0,3],quarter,none),note([b,0,3],eighth,none),note([a,0,3],eighth,none),note([d,0,4],half,start)],
     [note([d,0,4],half,stop),note([c,0,4],half,start)],
     [note([c,0,4],half,stop),note([b,0,3],half,none)],
     [note([c,0,4],whole,none)]]).

review_score('03-above', above,
    [[c,0,4],[b,0,3],[c,0,4],[e,0,4],[f,0,4],[e,0,4],[d,0,4],[c,0,4]],
    [[note([c,0,4],half,none),note([e,0,4],half,start)],
     [note([e,0,4],half,stop),note([d,0,4],half,none)],
     [note([e,0,4],quarter,none),note([f,0,4],eighth,none),note([e,0,4],eighth,none),note([a,0,4],half,start)],
     [note([a,0,4],half,stop),note([g,0,4],half,none)],
     [note([a,0,4],quarter,none),note([b,0,4],quarter,none),note([c,0,5],half,none)],
     [note([e,0,5],quarter,none),note([d,0,5],quarter,none),note([c,0,5],half,start)],
     [note([c,0,5],half,stop),note([b,0,4],half,none)],
     [note([c,0,5],whole,none)]]).

review_score('04-below', below,
    [[c,0,4],[b,0,3],[c,0,4],[e,0,4],[f,0,4],[e,0,4],[d,0,4],[c,0,4]],
    [[rest(half),note([c,0,3],half,none)],
     [note([e,0,3],quarter,none),note([f,0,3],quarter,none),note([g,0,3],half,none)],
     [note([a,0,3],quarter,none),note([g,0,3],quarter,none),note([f,0,3],half,none)],
     [note([g,0,3],quarter,none),note([f,0,3],quarter,none),note([e,0,3],half,start)],
     [note([e,0,3],half,stop),note([d,0,3],half,start)],
     [note([d,0,3],half,stop),note([c,0,3],half,start)],
     [note([c,0,3],half,stop),note([b,0,2],half,none)],
     [note([c,0,3],whole,none)]]).
