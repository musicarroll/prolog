:- ensure_loaded('../musicomp.pl').
:- use_module(library(filesex)).
:- initialization(main,main).

% Two-measure themes followed by exact interval transposition. In the final
% two measures the imitating voice returns to its own opening pitch.
main :-
    make_directory_path('examples/imitation_review'),
    example(fifth_below,below,
            [[c,0,4],[d,0,4],[e,0,4]], [[d,0,4],[e,0,4],[c,0,4]],
            [[f,0,3],[g,0,3],[a,0,3]], [[g,0,3],[a,0,3],[f,0,3]],
            [[d,0,4],[e,0,4],[c,0,4]], [[b,0,3],[c,0,4],[a,0,3]],
            [[g,0,3],[a,0,3]], [f,0,3], [[b,0,3],[c,0,4]], [c,0,4], -7),
    example(fifth_above,above,
            [[c,0,4],[d,0,4],[e,0,4]], [[d,0,4],[e,0,4],[c,0,4]],
            [[g,0,4],[a,0,4],[b,0,4]], [[a,0,4],[b,0,4],[g,0,4]],
            [[e,0,4],[f,0,4],[g,0,4]], [[f,0,4],[g,0,4],[e,0,4]],
            [[a,0,4],[b,0,4]], [g,0,4], [[f,0,4],[g,0,4]], [e,0,4], 7),
    example(octave_below,below,
            [[c,0,5],[d,0,5],[e,0,5]], [[d,0,5],[e,0,5],[c,0,5]],
            [[c,0,4],[d,0,4],[e,0,4]], [[d,0,4],[e,0,4],[c,0,4]],
            [[a,0,4],[b,0,4],[g,0,4]], [[f,0,4],[g,0,4],[e,0,4]],
            [[d,0,4],[e,0,4]], [c,0,4], [[f,0,4],[g,0,4]], [e,0,4], -12).

example(Name,Position,T1,T2,I1,I2,A1,A2,Closing,Final,Response,ResponseFinal,Interval) :-
    maplist(transposed(Interval),T1,I1), maplist(transposed(Interval),T2,I2),
    I1=[Final|_],
    three_notes(T1,Theme1), three_notes(T2,Theme2),
    three_notes(I1,Imitation1), three_notes(I2,Imitation2),
    three_notes(A1,Accomp1), three_notes(A2,Accomp2),
    two_notes(Closing,ClosingBar), two_notes(Response,ResponseBar),
    First = [Theme1,Theme2,Accomp1,Accomp2,ResponseBar,[note(ResponseFinal,whole,none)]],
    Second = [[rest(whole)],[rest(whole)],Imitation1,Imitation2,ClosingBar,[note(Final,whole,none)]],
    ( Position=below -> Upper=First,Lower=Second ; Upper=Second,Lower=First ),
    forall((member(Voice,[Upper,Lower]),member(Bar,Voice),member(note(P,_,_),Bar)),
           fifth_pitch_in_range(40,88,P)),
    consonant_duet(Upper,Lower),
    format(atom(File),'examples/imitation_review/guitar_imitation_~w.xml',[Name]),
    write_event_counterpoint_xml(Upper,Lower,File,guitar),
    format('Wrote ~w (imitation ~d semitones, return to ~w).~n',[File,Interval,Final]).

transposed(Interval,Source,Copy) :-
    note_value(Source,A), note_value(Copy,B), B-A=:=Interval.
three_notes([A,B,C],[note(A,quarter,none),note(B,quarter,none),note(C,half,none)]).
two_notes([A,B],[note(A,half,none),note(B,half,none)]).

% The solo entry has rests; where both voices sound, check every eighth slot.
consonant_duet(Upper,Lower) :-
    maplist(rhythmic_bar_slots,Upper,UpperSlots), append(UpperSlots,Us),
    maplist(rhythmic_bar_slots,Lower,LowerSlots), append(LowerSlots,Ls),
    maplist(consonant_slot,Us,Ls).
consonant_slot(rest,_) :- !.
consonant_slot(_,rest) :- !.
consonant_slot(U,L) :-
    note_value(U,UV), note_value(L,LV), UV > LV, third_consonant(L,U).
