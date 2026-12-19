:- ensure_loaded('../musicomp.pl').
:- ensure_loaded('role_reversal_imitation.pl').
:- use_module(library(filesex)).
:- initialization(piano_main,main).

% Five keys and four variants: two different second themes, with different
% placements of eighth-note neighbor ornaments in each thematic version.
piano_main :-
    current_prolog_flag(argv,[Directory|_]), make_directory_path(Directory),
    forall(between(1,20,N),piano_example(N,Directory)).

piano_example(N,Directory) :-
    KeyIndex is (N-1)//4, Variant is (N-1) mod 4,
    key(KeyIndex,Key,Shift,Spelling),
    ( 0 is Variant mod 2 -> Kind=stepwise ; Kind=leaping ),
    first_section(U1,L1), midpoint_upper(Kind,U1,Adjusted),
    second_section(Kind,U2,L2), append(Adjusted,U2,U0), append(L1,L2,L0),
    vary_first_theme(Variant,U0,L0,UTheme,LTheme),
    vary_ornaments(Variant,UTheme,UVar), vary_ornaments(Variant,LTheme,LVar),
    maplist(map_key_bar(Shift,Spelling),UVar,Upper),
    maplist(map_key_bar(Shift,Spelling),LVar,Lower),
    append(UpperBefore,[_],Upper), append(LowerBefore,[_],Lower),
    checked_harmony(UpperBefore,LowerBefore),
    last(Upper,[note(End,whole,none)]), last(Lower,[note(End,whole,none)]),
    format(atom(File),'~w/study_~|~`0t~d~2+.xml',[Directory,N]),
    write_event_counterpoint_xml(Upper,Lower,File,piano),
    format('~d|~w|~w|~d|~w~n',[N,Key,Kind,Variant,File]).

% A contrasting first theme moves down before rising to its third note;
% the answer receives the exact same change, transposed a fifth below.
vary_first_theme(Variant,U,L,NewU,NewL) :-
    Variant >= 2, !,
    U=[[_C,note([d,0,4],quarter,none),E]|URest],
    L=[Rest1,Rest2,[F,note([g,0,3],quarter,none),A]|LRest],
    U=[ [C,_,_]|_ ],
    NewU=[[C,note([b,0,3],quarter,none),E]|URest],
    NewL=[Rest1,Rest2,[F,note([e,0,3],quarter,none),A]|LRest].
vary_first_theme(_,U,L,U,L).

% Removing selected weak neighbor figures produces distinct textures while
% preserving all pitches and rhythms of both themes and their imitations.
vary_ornaments(Variant,Bars,Result) :-
    findall(Bar,(nth1(I,Bars,Old),
        ( thin_bar(Variant,I) -> remove_neighbor(Old,Bar) ; Bar=Old )),Result).
thin_bar(1,3).
thin_bar(1,9).
thin_bar(2,4).
thin_bar(2,10).
thin_bar(3,3).
thin_bar(3,10).
thin_bar(3,11).
remove_neighbor([note(A,quarter,none),note(B,quarter,none),
                 note(C,eighth,none),note(_,eighth,none),note(C,quarter,none)],
                [note(A,quarter,none),note(B,quarter,none),note(C,half,none)]) :- !.
remove_neighbor([note(A,eighth,none),note(_,eighth,none),
                 note(A,quarter,none),note(B,half,none)],
                [note(A,half,none),note(B,half,none)]) :- !.
remove_neighbor(Bar,Bar).

key(0,'C major',0,[[c,0],[d,0],[e,0],[f,0],[g,0],[a,0],[b,0]]).
key(1,'D major',2,[[d,0],[e,0],[f,1],[g,0],[a,0],[b,0],[c,1]]).
key(2,'E-flat major',3,[[e,-1],[f,0],[g,0],[a,-1],[b,-1],[c,0],[d,0]]).
key(3,'F major',5,[[f,0],[g,0],[a,0],[b,-1],[c,0],[d,0],[e,0]]).
key(4,'G major',7,[[g,0],[a,0],[b,0],[c,0],[d,0],[e,0],[f,1]]).

map_key_bar(Shift,Spelling,Bar,Mapped) :- maplist(map_key_event(Shift,Spelling),Bar,Mapped).
map_key_event(_,_,rest(D),rest(D)).
map_key_event(Shift,Spelling,note([Name,0,Oct],D,T),note([NewName,Acc,NewOct],D,T)) :-
    nth0(Index,[c,d,e,f,g,a,b],Name), nth0(Index,Spelling,[NewName,Acc]),
    note_value([Name,0,Oct],V), Target is V+Shift,
    natural_value(NewName,Base), NewOct is (Target-Base-Acc)//12,
    note_value([NewName,Acc,NewOct],Target).
