"""Import the supported, two-voice fourth-species MusicXML subset."""
from musicxml_import import integer, parse_xml, score_bytes


def _pitch(note):
    pitch = note.find('pitch')
    if pitch is None or set(x.tag for x in pitch) - {'step', 'alter', 'octave'}:
        raise ValueError('Each pitched note must have a supported pitch.')
    if any(len(pitch.findall(tag)) > 1 for tag in ('step', 'alter', 'octave')):
        raise ValueError('A pitch has ambiguous repeated fields.')
    step = pitch.findtext('step', '').lower()
    alter = integer(pitch.findtext('alter', '0'), 'pitch accidental')
    octave = integer(pitch.findtext('octave'), 'pitch octave')
    if step not in ('a', 'b', 'c', 'd', 'e', 'f', 'g') or alter not in (-1, 0, 1) or not 0 <= octave <= 8:
        raise ValueError('Only single accidentals and octaves 0–8 are supported.')
    value = 12 * octave + {'c':0, 'd':2, 'e':4, 'f':5, 'g':7, 'a':9, 'b':11}[step] + alter
    if not 9 <= value <= 96:
        raise ValueError('A note is outside the supported piano range A0–C8.')
    return [step, alter, octave]


def _note(item, divisions, cursor):
    allowed = {'pitch', 'rest', 'duration', 'voice', 'type', 'staff', 'accidental', 'tie', 'notations'}
    unsupported = set(child.tag for child in item) - allowed
    if unsupported:
        raise ValueError('Unsupported note notation: ' + ', '.join(sorted(unsupported)))
    if any(len(item.findall(tag)) > 1 for tag in ('pitch', 'rest', 'duration', 'voice', 'type', 'staff', 'notations')):
        raise ValueError('A note has ambiguous repeated fields.')
    voice = item.findtext('voice')
    if voice not in ('1', '2'):
        raise ValueError('Each note must belong to voice 1 or 2.')
    duration = integer(item.findtext('duration'), 'note duration')
    if duration not in (2 * divisions, 4 * divisions):
        raise ValueError('Only half notes and whole notes are supported.')
    kind = 'half' if duration == 2 * divisions else 'whole'
    if item.findtext('type') not in (None, kind):
        raise ValueError('The written note type must match its duration.')
    if cursor < 0 or cursor + duration > 4 * divisions:
        raise ValueError('A note extends outside its measure.')
    is_rest = item.find('rest') is not None
    if is_rest == (item.find('pitch') is not None):
        raise ValueError('Each note must have exactly one pitch or rest.')
    pitch = None if is_rest else _pitch(item)
    tie_list = [tie.get('type') for tie in item.findall('tie')]
    if (any(set(tie.attrib) != {'type'} for tie in item.findall('tie')) or
        any(t not in ('start', 'stop') for t in tie_list) or len(tie_list) != len(set(tie_list))):
        raise ValueError('Invalid tie notation.')
    notations = item.find('notations')
    if notations is not None:
        if set(child.tag for child in notations) - {'tied'}:
            raise ValueError('Unsupported note notation in the score.')
        graphical = [tie.get('type') for tie in notations.findall('tied')]
        if len(graphical) != len(set(graphical)) or set(graphical) != set(tie_list):
            raise ValueError('Sounding and notated ties must match.')
    if is_rest and tie_list:
        raise ValueError('A rest cannot be tied.')
    return voice, {'start':cursor, 'duration':duration, 'pitch':pitch, 'ties':set(tie_list)}


def import_fourth_species(encoded, filename, position):
    if position not in ('above', 'below'):
        raise ValueError('Choose whether the counterpoint is above or below.')
    root = parse_xml(score_bytes(encoded, filename))
    if root.tag != 'score-partwise':
        raise ValueError('Only partwise MusicXML is supported.')
    parts = root.findall('./part')
    if len(parts) != 1 or not parts[0].get('id'):
        raise ValueError('Import requires one identified part containing voices 1 and 2.')
    measures = parts[0].findall('./measure')
    if not 3 <= len(measures) <= 32:
        raise ValueError('Import requires between 3 and 32 measures.')
    cantus_voice, moving_voice = ('2', '1') if position == 'above' else ('1', '2')
    divisions = meter = None
    cantus, counterpoint, labels = [], [], []
    pending = None
    for index, measure in enumerate(measures):
        number = measure.get('number')
        if number is None:
            raise ValueError('Each measure must have a number.')
        labels.append(number)
        cursor = 0
        voices = {'1': [], '2': []}
        for item in measure:
            if item.tag == 'attributes':
                if cursor != 0 or voices['1'] or voices['2']:
                    raise ValueError('Mid-measure attribute changes are not supported.')
                if item.find('transpose') is not None or any(c.find('clef-octave-change') is not None for c in item.findall('clef')):
                    raise ValueError('Transposing instruments and clefs are not supported.')
                if set(x.tag for x in item) - {'divisions', 'time', 'key', 'staves', 'clef'}:
                    raise ValueError('Unsupported score attributes.')
                if any(len(item.findall(tag)) > 1 for tag in ('divisions', 'time', 'staves')):
                    raise ValueError('Score attributes contain ambiguous repeated fields.')
                if item.find('divisions') is not None:
                    divisions = integer(item.findtext('divisions'), 'divisions')
                    if divisions <= 0:
                        raise ValueError('Divisions must be positive.')
                if item.find('time') is not None:
                    time = item.find('time')
                    if set(child.tag for child in time) - {'beats','beat-type'} or len(time.findall('beat-type')) != 1:
                        raise ValueError('Unsupported time signature notation.')
                    meter = (time.findtext('beats'), time.findtext('beat-type'))
                    if meter != ('4', '4') or len(time.findall('beats')) != 1:
                        raise ValueError('Import requires 4/4 meter.')
                for key in item.findall('key'):
                    if set(x.tag for x in key) - {'fifths', 'mode', 'cancel'}:
                        raise ValueError('Nontraditional key signatures are not supported.')
            elif item.tag == 'backup':
                if divisions is None:
                    raise ValueError('Divisions must precede backups.')
                if len(item) != 1 or item[0].tag != 'duration':
                    raise ValueError('Unsupported backup notation.')
                amount = integer(item.findtext('duration'), 'backup duration')
                if amount <= 0:
                    raise ValueError('Backup duration must be positive.')
                cursor -= amount
                if cursor < 0:
                    raise ValueError('A backup moves before the measure start.')
            elif item.tag == 'note':
                if divisions is None or meter is None:
                    raise ValueError('Divisions and 4/4 meter must precede the first note.')
                voice, note = _note(item, divisions, cursor)
                voices[voice].append(note)
                cursor += note['duration']
            elif item.tag == 'barline':
                if item.find('repeat') is not None or item.find('ending') is not None:
                    raise ValueError('Repeated sections and endings are not supported.')
            elif item.tag != 'print':
                raise ValueError('Unsupported measure element: ' + item.tag)
        cf, cp = voices[cantus_voice], voices[moving_voice]
        if len(cf) != 1 or cf[0]['start'] != 0 or cf[0]['duration'] != 4*divisions or cf[0]['pitch'] is None or cf[0]['ties']:
            raise ValueError('The cantus must have one untied whole note in every measure.')
        cantus.append(cf[0]['pitch'])
        if index == len(measures)-1:
            if len(cp) != 1 or cp[0]['start'] != 0 or cp[0]['duration'] != 4*divisions or cp[0]['pitch'] is None or cp[0]['ties'] or pending is not None:
                raise ValueError('The final counterpoint must be one untied whole note.')
            counterpoint.append([cp[0]['pitch']])
            continue
        if len(cp) != 2 or [x['start'] for x in cp] != [0, 2*divisions] or any(x['duration'] != 2*divisions for x in cp):
            raise ValueError('Each nonfinal counterpoint measure must contain two half-note slots.')
        strong, weak = cp
        if weak['pitch'] is None or 'stop' in weak['ties']:
            raise ValueError('The second half note must be an attack.')
        if index == 0:
            if strong['pitch'] is not None or strong['ties']:
                raise ValueError('The first counterpoint measure must start with a half rest.')
            first = 'rest'
        elif 'stop' in strong['ties']:
            if strong['pitch'] is None or strong['ties'] != {'stop'} or pending != strong['pitch']:
                raise ValueError('A tied continuation must match its preparation.')
            first = {'tie':strong['pitch']}
            pending = None
        else:
            if index != len(measures)-2 or strong['pitch'] is None or strong['ties'] or pending is not None:
                raise ValueError('Only the penultimate measure may start with an untied note.')
            first = strong['pitch']
        if pending is not None:
            raise ValueError('A tie is missing its continuation.')
        pending = weak['pitch'] if weak['ties'] == {'start'} else None
        if weak['ties'] not in (set(), {'start'}):
            raise ValueError('Invalid tie on a weak beat.')
        counterpoint.append([first, weak['pitch']])
    return {'cantus':cantus, 'measures':counterpoint,
            'source':{'filename':filename, 'part_id':parts[0].get('id'), 'measure_numbers':labels},
            'warnings':['Title, instrument, clefs, key and measure labels are not retained on export.']}
