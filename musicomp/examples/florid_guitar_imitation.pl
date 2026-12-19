:- ensure_loaded('../musicomp.pl').
:- ensure_loaded('short_guitar_imitation.pl').
:- use_module(library(filesex)).
:- initialization(florid_main,main).

% The first voice ornaments the last half-note of each imitation measure with
% a short upper neighbor. The exact copy stays intact in the second voice.
florid_main :-
    make_directory_path('examples/imitation_review'),
    florid_example(fifth_below,below,
      [[c,0,4],[d,0,4],[e,0,4]], [[d,0,4],[e,0,4],[c,0,4]],
      [[f,0,3],[g,0,3],[a,0,3]], [[g,0,3],[a,0,3],[f,0,3]],
      [[d,0,4],[e,0,4],[c,0,4]], [d,0,4],
      [[b,0,3],[c,0,4],[a,0,3]], [b,0,3],
      [[g,0,3],[a,0,3]], [f,0,3], [[b,0,3],[c,0,4]], [c,0,4], -7),
    florid_example(fifth_above,above,
      [[c,0,4],[d,0,4],[e,0,4]], [[d,0,4],[e,0,4],[c,0,4]],
      [[g,0,4],[a,0,4],[b,0,4]], [[a,0,4],[b,0,4],[g,0,4]],
      [[e,0,4],[f,0,4],[g,0,4]], [a,0,4],
      [[f,0,4],[g,0,4],[e,0,4]], [f,0,4],
      [[a,0,4],[b,0,4]], [g,0,4], [[f,0,4],[g,0,4]], [e,0,4], 7),
    florid_example(octave_below,below,
      [[c,0,5],[d,0,5],[e,0,5]], [[d,0,5],[e,0,5],[c,0,5]],
      [[c,0,4],[d,0,4],[e,0,4]], [[d,0,4],[e,0,4],[c,0,4]],
      [[a,0,4],[b,0,4],[g,0,4]], [a,0,4],
      [[f,0,4],[g,0,4],[e,0,4]], [f,0,4],
      [[d,0,4],[e,0,4]], [c,0,4], [[f,0,4],[g,0,4]], [e,0,4], -12).

florid_example(Name,Position,T1,T2,I1,I2,A1,N1,A2,N2,Closing,Final,Response,ResponseFinal,Interval) :-
    maplist(transposed(Interval),T1,I1), maplist(transposed(Interval),T2,I2),
    I1=[Final|_],
    three_notes(T1,Theme1), three_notes(T2,Theme2),
    three_notes(I1,Imitation1), three_notes(I2,Imitation2),
    neighbor_ornament(A1,N1,Accomp1), neighbor_ornament(A2,N2,Accomp2),
    two_notes(Closing,ClosingBar), response_ornament(Response,ResponseBar),
    First = [Theme1,Theme2,Accomp1,Accomp2,ResponseBar,[note(ResponseFinal,whole,none)]],
    Second = [[rest(whole)],[rest(whole)],Imitation1,Imitation2,ClosingBar,[note(Final,whole,none)]],
    ( Position=below -> Upper=First,Lower=Second ; Upper=Second,Lower=First ),
    forall((member(Voice,[Upper,Lower]),member(Bar,Voice),member(note(P,_,_),Bar)),
           fifth_pitch_in_range(40,88,P)),
    checked_harmony(Upper,Lower),
    format(atom(File),'examples/imitation_review/guitar_florid_imitation_~w.xml',[Name]),
    write_event_counterpoint_xml(Upper,Lower,File,guitar),
    format('Wrote ~w (imitation ~d semitones).~n',[File,Interval]).

neighbor_ornament([A,B,C],Neighbor,
    [note(A,quarter,none),note(B,quarter,none),note(C,eighth,none),
     note(Neighbor,eighth,none),note(C,quarter,none)]) :-
    note_value(C,CV), note_value(Neighbor,NV), Delta is NV-CV, memberchk(Delta,[1,2]).

response_ornament([A,B],[note(A,eighth,none),note(B,eighth,none),
                           note(A,quarter,none),note(B,half,none)]) :-
    neighbor_step(A,B).

% Dissonant eighth-note neighbors occur off the beat and return by step.
checked_harmony(Upper,Lower) :-
    maplist(rhythmic_bar_slots,Upper,UBars), maplist(rhythmic_bar_slots,Lower,LBars),
    maplist(checked_bar,UBars,LBars).
checked_bar(Us,Ls) :-
    forall((nth0(I,Us,U),nth0(I,Ls,L),U\==rest,L\==rest),
        (note_value(U,UV),note_value(L,LV),UV>LV,
         (third_consonant(L,U) -> true ; allowed_neighbor(I,Us,Ls)))).
allowed_neighbor(I,Us,Ls) :-
    memberchk(I,[1,5]), Before is I-1, After is I+1,
    nth0(Before,Us,U0), nth0(I,Us,U1), nth0(After,Us,U2),
    nth0(Before,Ls,L0), nth0(I,Ls,L1), nth0(After,Ls,L2),
    ( U0==U2, L0==L1, L1==L2, neighbor_step(U0,U1), third_consonant(L0,U0)
    ; L0==L2, U0==U1, U1==U2, neighbor_step(L0,L1), third_consonant(L0,U0) ).
neighbor_step(A,B) :- note_value(A,AV),note_value(B,BV), D is abs(BV-AV), memberchk(D,[1,2]).
