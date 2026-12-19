#!/usr/bin/env python3
"""Create twenty role-reversal piano studies with varied generated themes."""
from pathlib import Path
import random
import xml.etree.ElementTree as ET

OUTPUT = Path(__file__).resolve().parent / 'imitation_review/twenty_piano_imitations_3.xml'
# MIDI tonic, name, mode, key signature. Minor uses the natural scale throughout.
KEYS = [(60,'C harmonic minor','harmonic_minor',-3),
        (62,'D harmonic minor','harmonic_minor',-1),
        (64,'E harmonic minor','harmonic_minor',1),
        (65,'F harmonic minor','harmonic_minor',-4),
        (67,'G harmonic minor','harmonic_minor',-2),
        (60,'C melodic minor','melodic_minor',-3),
        (62,'D melodic minor','melodic_minor',-1),
        (64,'E melodic minor','melodic_minor',1),
        (65,'F melodic minor','melodic_minor',-4),
        (67,'G melodic minor','melodic_minor',-2)]
NAT = {'C':0,'D':2,'E':4,'F':5,'G':7,'A':9,'B':11}
LETTERS = 'CDEFGAB'
MAJOR = [0,2,4,5,7,9,11]
MINOR = [0,2,3,5,7,8,10]
CONSONANCES = {0,3,4,7,8,9}
PERFECTS = {0,7}


def spelling(tonic, name, mode):
    offsets = [0,2,3,5,7,8,11] if mode == 'harmonic_minor' else MINOR
    letter = name[0]
    start = LETTERS.index(letter)
    mapping = {}
    for i, offset in enumerate(offsets):
        char = LETTERS[(start+i)%7]
        pitch = (tonic+offset)%12
        delta = (pitch-NAT[char]+6)%12-6
        if abs(delta)>1:
            raise ValueError('Unsupported key spelling')
        mapping[pitch] = (char,delta)
    if mode == 'melodic_minor':
        for degree, offset in [(5,9),(6,11)]:
            char = LETTERS[(start+degree)%7]
            pitch = (tonic+offset)%12
            delta = (pitch-NAT[char]+6)%12-6
            mapping[pitch] = (char,delta)
    return mapping


def scale_pitches(tonic, mode, low=43, high=84):
    offsets = ([0,2,3,5,7,8,11] if mode == 'harmonic_minor'
               else [0,2,3,5,7,8,9,10,11])
    return [p for p in range(low,high+1) if (p-tonic)%12 in offsets]


def direction_ok(mode, tonic, previous, note):
    if mode != 'melodic_minor' or note == previous:
        return True
    degree = (note-tonic)%12
    return not ((note>previous and degree in (8,10)) or
                (note<previous and degree in (9,11)))


def line_direction_ok(mode, tonic, pitches):
    return all(direction_ok(mode,tonic,a,b) for a,b in zip(pitches,pitches[1:]))


def make_theme(rng, tonic, mode, scale, origin, transposition):
    # Ensure every pitch and its exact fifth-transposed answer remain in key.
    choices = [p for p in scale if origin-2 <= p <= origin+9 and p+transposition in scale]
    pitches = [origin]
    for _ in range(5):
        previous = pitches[-1]
        eligible = [p for p in choices if 1 <= abs(p-previous) <= 5
                    and direction_ok(mode,tonic,previous,p)
                    and direction_ok(mode,tonic,previous+transposition,p+transposition)]
        if len(pitches)>=2:
            eligible = [p for p in eligible if p != pitches[-2]] or eligible
        if not eligible:
            return None
        pitches.append(rng.choice(eligible))
    return pitches


def appendix(rng, theme_end, target, scale, penultimate=None):
    # Four half-note pitches: move by step or small third toward the goal.
    for _ in range(150):
        p = theme_end
        seq = []
        for _ in range(2):
            choices = [q for q in scale if 1 <= abs(q-p) <= 4 and abs(q-target)<=7]
            if not choices:
                break
            p = rng.choice(choices)
            seq.append(p)
        if len(seq)!=2:
            continue
        if penultimate is not None:
            third = penultimate
            if not 1 <= abs(third-p) <= 4:
                continue
        else:
            choices = [q for q in scale if 1 <= abs(q-target) <= 2 and 1 <= abs(q-p) <= 4]
            if not choices:
                continue
            third = rng.choice(choices)
        return seq+[third,target]
    return None


def counterpoint(subject, upper, scale, final, rng, mode, tonic):
    # Beam-search consonant anchor notes. Reward contrary motion, penalize
    # consecutive parallel thirds/sixths, and reject parallel perfects.
    states = [(0, [])]
    for index, fixed in enumerate(subject):
        candidates = [p for p in scale if (p-fixed if upper else fixed-p) in range(3,25)
                      and abs(p-fixed)%12 in CONSONANCES]
        if index == len(subject)-1:
            candidates = [final]
        next_states = []
        for score, line in states:
            for p in candidates:
                interval = (p-fixed) if upper else (fixed-p)
                if interval < 0 or (interval == 0 and index != len(subject)-1):
                    continue
                if abs(interval)%12 not in CONSONANCES:
                    continue
                bonus = rng.uniform(-0.3,0.3)
                if line:
                    if not direction_ok(mode,tonic,line[-1],p):
                        continue
                    melodic = p-line[-1]
                    other = fixed-subject[index-1]
                    if abs(melodic)>7:
                        continue
                    old_interval = abs(line[-1]-subject[index-1])%12
                    new_interval = abs(interval)%12
                    if melodic*other > 0 and old_interval in PERFECTS and new_interval==old_interval:
                        continue
                    if melodic*other > 0 and new_interval in PERFECTS:
                        bonus -= 5
                    if melodic*other < 0:
                        bonus += 6
                    elif melodic*other > 0:
                        bonus -= 3
                        if old_interval == new_interval and new_interval in (3,4,8,9):
                            bonus -= 4
                    else:
                        bonus += 0.4
                    bonus -= max(0,abs(melodic)-2)*0.4
                    if melodic == 0:
                        bonus -= 0.5
                next_states.append((score+bonus,line+[p]))
        if not next_states:
            return None
        next_states.sort(key=lambda x:x[0],reverse=True)
        states = next_states[:120]
    return states[0][1]


def bar_events(pitches, durations):
    bars, bar = [], []
    total = 0
    for p,d in zip(pitches,durations):
        bar.append((p,d))
        total += d
        if total==8:
            bars.append(bar); bar=[]; total=0
    assert not bar and total==0
    return bars


def ornate(pitches,durations,subject,upper,scale,rng,mode,tonic):
    result = []
    for i,(p,d) in enumerate(zip(pitches,durations)):
        # On half notes, a consonant anchor, offbeat eighth neighbor and return.
        if d==4 and i<len(pitches)-1 and rng.random()<0.86:
            neighbors=[q for q in scale if 1<=abs(q-p)<=2
                       and (q>subject[i] if upper else q<subject[i])
                       and direction_ok(mode,tonic,p,q)
                       and direction_ok(mode,tonic,q,p)]
            if neighbors:
                q=rng.choice(neighbors)
                result.extend([(p,1),(q,1),(p,2)])
                continue
        result.append((p,d))
    return result


def events_to_bars(events):
    out=[]; bar=[]; total=0
    for event in events:
        bar.append(event); total+=event[1]
        if total==8:
            out.append(bar); bar=[]; total=0
        assert total<8 or total==0
    assert not bar
    return out


def make_piece(number, key, mode, rng):
    tonic=key
    scale=scale_pitches(tonic,mode)
    for _ in range(1500):
        first=make_theme(rng,tonic,mode,scale,tonic,-7)
        second=make_theme(rng,tonic,mode,scale,tonic-7,7)
        if not first or not second or [p-tonic for p in first]==[p-(tonic-7) for p in second]:
            continue
        first_answer=[p-7 for p in first]
        second_answer=[p+7 for p in second]
        app1=appendix(rng,first_answer[-1],tonic-7,scale)
        app2=appendix(rng,second_answer[-1],tonic,scale,tonic+2)
        if not app1 or not app2:
            continue
        subject1=first_answer+app1
        subject2=second_answer+app2
        if not line_direction_ok(mode,tonic,subject1) or not line_direction_ok(mode,tonic,subject2):
            continue
        accompaniment1=counterpoint(subject1,True,scale,tonic+2,rng,mode,tonic)
        accompaniment2=counterpoint(subject2,False,scale,tonic,rng,mode,tonic)
        if accompaniment1 is None or accompaniment2 is None:
            continue
        # The first voice continues into its counterpoint without a rest.
        if (not direction_ok(mode,tonic,first[-1],accompaniment1[0]) or
            not direction_ok(mode,tonic,second[-1],accompaniment2[0])):
            continue
        # Two related but varied rhythmic templates, copied exactly in answer.
        templates=[[2,2,4,4,2,2],[4,2,2,2,2,4],[2,4,2,2,4,2]]
        dur1=rng.choice(templates); dur2=rng.choice(templates)
        d1=dur1+[4,4,4,4]; d2=dur2+[4,4,4,4]
        first_theme=bar_events(first,dur1)
        second_theme=bar_events(second,dur2)
        first_sub=bar_events(subject1,d1)
        second_sub=bar_events(subject2,d2)
        first_acc=events_to_bars(ornate(accompaniment1,d1,subject1,True,scale,rng,mode,tonic))
        second_acc=events_to_bars(ornate(accompaniment2,d2,subject2,False,scale,rng,mode,tonic))
        rest=[(None,8)]
        upper=first_theme+first_acc+[rest,rest]+second_sub
        lower=[rest,rest]+first_sub+second_theme+second_acc
        assert len(upper)==len(lower)==12
        degrees={(pitch-tonic)%12 for voice in (upper,lower) for bar in voice
                 for pitch,_ in bar if pitch is not None}
        required = {11} if mode == 'harmonic_minor' else {8,9,10,11}
        if not required.issubset(degrees):
            continue
        return upper,lower,subject1,accompaniment1,subject2,accompaniment2
    raise RuntimeError(f'Unable to generate study {number}')


def xml_note(measure,pitch,duration,voice,staff,spell):
    n=ET.SubElement(measure,'note')
    if pitch is None:
        ET.SubElement(n,'rest')
    else:
        p=ET.SubElement(n,'pitch'); step,alter=spell[pitch%12]
        ET.SubElement(p,'step').text=step
        if alter: ET.SubElement(p,'alter').text=str(alter)
        ET.SubElement(p,'octave').text=str(pitch//12-1)
    ET.SubElement(n,'duration').text=str(duration)
    ET.SubElement(n,'voice').text=str(voice)
    ET.SubElement(n,'type').text={1:'eighth',2:'quarter',4:'half',8:'whole'}[duration]
    ET.SubElement(n,'staff').text=str(staff)


def main():
    score=ET.Element('score-partwise',version='3.1')
    work=ET.SubElement(score,'work'); ET.SubElement(work,'work-title').text='Twenty Imitation Studies for Piano, Book 3'
    parts=ET.SubElement(score,'part-list'); desc=ET.SubElement(parts,'score-part',id='P1')
    ET.SubElement(desc,'part-name').text='Piano'
    instrument=ET.SubElement(desc,'score-instrument',id='I1'); ET.SubElement(instrument,'instrument-name').text='Piano'
    midi=ET.SubElement(desc,'midi-instrument',id='I1'); ET.SubElement(midi,'midi-channel').text='1'; ET.SubElement(midi,'midi-program').text='1'
    part=ET.SubElement(score,'part',id='P1')
    seen=set(); stats=[]
    for n in range(1,21):
        tonic,name,mode,fifths=KEYS[(n-1)%10]
        rng=random.Random(9000+n)
        upper,lower,s1,c1,s2,c2=make_piece(n,tonic,mode,rng)
        signature=(tuple(p-tonic for p,_ in upper[0]+upper[1]),tuple(p-tonic for p,_ in lower[6]+lower[7]))
        if signature in seen: raise ValueError('Duplicate theme pair')
        seen.add(signature)
        contrary=sum((s[i]-s[i-1])*(c[i]-c[i-1])<0 for s,c in ((s1,c1),(s2,c2)) for i in range(1,len(s)))
        stats.append(contrary)
        spell=spelling(tonic,name,mode)
        for i,(ub,lb) in enumerate(zip(upper,lower)):
            measure=ET.SubElement(part,'measure',number=str((n-1)*12+i+1))
            if i==0:
                if n>1: ET.SubElement(measure,'print',{'new-system':'yes'})
                a=ET.SubElement(measure,'attributes'); ET.SubElement(a,'divisions').text='2'
                k=ET.SubElement(a,'key'); ET.SubElement(k,'fifths').text=str(fifths); ET.SubElement(k,'mode').text='minor'
                t=ET.SubElement(a,'time'); ET.SubElement(t,'beats').text='4'; ET.SubElement(t,'beat-type').text='4'
                ET.SubElement(a,'staves').text='2'
                for staff,sign,line in [(1,'G','2'),(2,'F','4')]:
                    clef=ET.SubElement(a,'clef',number=str(staff)); ET.SubElement(clef,'sign').text=sign; ET.SubElement(clef,'line').text=line
                direction=ET.SubElement(measure,'direction',placement='above'); dt=ET.SubElement(direction,'direction-type')
                ET.SubElement(dt,'words',{'font-weight':'bold'}).text=f'Study {n}: {name}'
                ET.SubElement(direction,'staff').text='1'
            for pitch,duration in ub: xml_note(measure,pitch,duration,1,1,spell)
            backup=ET.SubElement(measure,'backup'); ET.SubElement(backup,'duration').text='8'
            for pitch,duration in lb: xml_note(measure,pitch,duration,2,2,spell)
            if i==11:
                b=ET.SubElement(measure,'barline',location='right'); ET.SubElement(b,'bar-style').text='light-light'
    OUTPUT.parent.mkdir(parents=True,exist_ok=True)
    ET.ElementTree(score).write(OUTPUT,encoding='utf-8',xml_declaration=True)
    print(f'Wrote {OUTPUT}: 20 studies; contrary anchor changes per study: {stats}')

if __name__=='__main__':
    main()
