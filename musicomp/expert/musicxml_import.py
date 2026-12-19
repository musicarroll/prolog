"""Strict, inspectable first-species MusicXML import for the local workspace.

This first subset accepts one part with voices 1 and 2, one untied whole note
per voice and 4/4 measure. It does not infer transposition or interpret notation
that changes playback. The original file is not modified or overwritten.
"""
import base64
import binascii
import io
import zipfile
import xml.etree.ElementTree as ET
import zlib

MAX_FILE = 1024 * 1024
MAX_XML = 4 * 1024 * 1024


def parse_xml(data):
    if len(data) > MAX_XML:
        raise ValueError('MusicXML is too large.')
    try:
        source = data.decode('utf-8-sig')
    except UnicodeDecodeError as error:
        raise ValueError('Only UTF-8 MusicXML is currently supported.') from error
    if '<!ENTITY' in source.upper():
        raise ValueError('MusicXML entity declarations are not supported.')
    try:
        root = ET.fromstring(source)
    except ET.ParseError as error:
        raise ValueError('The MusicXML is not well formed.') from error
    for element in root.iter():
        if isinstance(element.tag, str):
            element.tag = element.tag.rsplit('}', 1)[-1]
    return root


def score_bytes(encoded, filename):
    if not isinstance(encoded, str) or len(encoded) > 2 * MAX_FILE:
        raise ValueError('Choose a MusicXML file of at most 1 MB.')
    try:
        data = base64.b64decode(encoded, validate=True)
    except (ValueError, binascii.Error) as error:
        raise ValueError('The score data is not valid base64.') from error
    if not data or len(data) > MAX_FILE:
        raise ValueError('Choose a MusicXML file of at most 1 MB.')
    if not isinstance(filename, str):
        raise ValueError('Provide the score filename.')
    suffix = filename.lower().rsplit('.', 1)[-1]
    if suffix in ('xml', 'musicxml'):
        return data
    if suffix != 'mxl':
        raise ValueError('Choose a .musicxml, .xml, or .mxl file.')
    try:
        with zipfile.ZipFile(io.BytesIO(data)) as archive:
            names = archive.namelist()
            if len(names) != len(set(names)):
                raise ValueError('The compressed score contains duplicate paths.')
            def read_bounded(name):
                info = archive.getinfo(name)
                if info.file_size > MAX_XML or info.flag_bits & 1:
                    raise ValueError('The compressed score is too large or encrypted.')
                return archive.read(info)
            container = parse_xml(read_bounded('META-INF/container.xml'))
            roots = container.findall('./rootfiles/rootfile')
            if len(roots) != 1 or not roots[0].get('full-path'):
                raise ValueError('The compressed score must identify exactly one root score.')
            path = roots[0].get('full-path')
            if path.startswith('/') or '..' in path.split('/') or '\\' in path:
                raise ValueError('The compressed score has an invalid root path.')
            return read_bounded(path)
    except (zipfile.BadZipFile, KeyError, OSError, RuntimeError, NotImplementedError,
            EOFError, zlib.error) as error:
        raise ValueError('The compressed MusicXML container is invalid.') from error


def integer(text, description):
    try:
        return int(text)
    except (TypeError, ValueError) as error:
        raise ValueError('Invalid or missing ' + description + '.') from error


def import_first_species(encoded, filename, position):
    if position not in ('above', 'below'):
        raise ValueError('Choose whether the counterpoint is above or below.')
    root = parse_xml(score_bytes(encoded, filename))
    if root.tag != 'score-partwise':
        raise ValueError('Only partwise MusicXML is supported.')
    parts = root.findall('./part')
    if len(parts) != 1:
        raise ValueError('Import currently supports one part containing voices 1 and 2.')
    part = parts[0]
    if not part.get('id'):
        raise ValueError('The score part must have an ID.')
    measures = part.findall('./measure')
    if not 3 <= len(measures) <= 32:
        raise ValueError('Import requires between 3 and 32 measures.')
    divisions = None
    meter = None
    keys = []
    lines = {'1': [], '2': []}
    labels = []
    warnings = set()
    for number, measure in enumerate(measures, 1):
        label = measure.get('number')
        if label is None:
            raise ValueError('Each measure must have a number.')
        labels.append(label)
        cursor = 0
        notes = {}
        for item in measure:
            if item.tag == 'attributes':
                if item.find('transpose') is not None:
                    raise ValueError('Transposing instruments are not yet supported for import.')
                if any(clef.find('clef-octave-change') is not None for clef in item.findall('clef')):
                    raise ValueError('Octave-transposing clefs are not yet supported for import.')
                if item.find('divisions') is not None:
                    divisions = integer(item.findtext('divisions'), 'divisions')
                    if divisions <= 0:
                        raise ValueError('Divisions must be positive.')
                if item.find('time') is not None:
                    time = item.find('time')
                    meter = (time.findtext('beats'), time.findtext('beat-type'))
                    if meter != ('4', '4') or len(time.findall('beats')) != 1:
                        raise ValueError('Import currently requires 4/4 meter.')
                for key in item.findall('key'):
                    if set(child.tag for child in key) - {'fifths','mode','cancel'}:
                        raise ValueError('Nontraditional key signatures are not yet supported.')
                    keys.append({'measure': number, 'fifths': key.findtext('fifths'),
                                 'mode': key.findtext('mode'), 'cancel': key.findtext('cancel')})
                unsupported = set(child.tag for child in item) - {'divisions','time','key','staves','clef'}
                if unsupported:
                    raise ValueError('Unsupported score attributes: ' + ', '.join(sorted(unsupported)))
            elif item.tag == 'backup':
                if divisions is None:
                    raise ValueError('Divisions must precede notes and backups.')
                cursor -= integer(item.findtext('duration'), 'backup duration')
                if cursor < 0:
                    raise ValueError('A backup moves before the measure start.')
            elif item.tag == 'note':
                if divisions is None or meter is None:
                    raise ValueError('Divisions and 4/4 meter must precede the first note.')
                allowed = {'pitch','duration','voice','type','staff','accidental'}
                unsupported = set(child.tag for child in item) - allowed
                if unsupported:
                    raise ValueError('Unsupported note notation: ' + ', '.join(sorted(unsupported)))
                voice = item.findtext('voice')
                if voice not in lines or voice in notes:
                    raise ValueError('Each measure must contain exactly one note in each of voices 1 and 2.')
                if any(len(item.findall(tag)) > 1 for tag in ('pitch','duration','voice','type','staff')):
                    raise ValueError('A note has ambiguous repeated fields.')
                duration = integer(item.findtext('duration'), 'note duration')
                if cursor != 0 or duration != 4 * divisions or item.findtext('type') not in (None, 'whole'):
                    raise ValueError('Each voice must contain one whole note beginning at the measure start.')
                pitch = item.find('pitch')
                if pitch is None:
                    raise ValueError('Rests and unpitched notes are not supported.')
                if set(child.tag for child in pitch) - {'step','alter','octave'}:
                    raise ValueError('Unsupported pitch notation.')
                if any(len(pitch.findall(tag)) > 1 for tag in ('step','alter','octave')):
                    raise ValueError('A pitch has ambiguous repeated fields.')
                step = pitch.findtext('step', '').lower()
                if step not in ('a','b','c','d','e','f','g'):
                    raise ValueError('Invalid note step.')
                alter = integer(pitch.findtext('alter', '0'), 'pitch accidental')
                octave = integer(pitch.findtext('octave'), 'pitch octave')
                if alter not in (-1,0,1) or not 0 <= octave <= 8:
                    raise ValueError('Only single accidentals and octaves 0–8 are supported.')
                value = 12 * octave + {'c':0,'d':2,'e':4,'f':5,'g':7,'a':9,'b':11}[step] + alter
                if not 9 <= value <= 96:
                    raise ValueError('A note is outside the supported piano range A0–C8.')
                if item.find('accidental') is not None:
                    warnings.add('Accidental display formatting is not retained.')
                notes[voice] = [step, alter, octave]
                cursor += duration
            elif item.tag == 'barline':
                if item.find('repeat') is not None or item.find('ending') is not None:
                    raise ValueError('Repeated sections and endings are not supported.')
                warnings.add('Barline formatting is not retained.')
            elif item.tag == 'print':
                warnings.add('Layout formatting is not retained.')
            else:
                raise ValueError('Unsupported measure element: ' + item.tag)
        if set(notes) != {'1','2'}:
            raise ValueError('Each measure must contain exactly one note in each of voices 1 and 2.')
        for voice in lines:
            lines[voice].append(notes[voice])
    warnings.add('Score title, instrument, clef, key, meter and original measure labels are not retained in workspace export.')
    upper, lower = lines['1'], lines['2']
    cantus, counterpoint = (lower, upper) if position == 'above' else (upper, lower)
    return {'cantus':cantus, 'counterpoint':counterpoint,
            'source':{'filename':filename, 'part_id':part.get('id'), 'measure_numbers':labels,
                      'voices':{'upper':'1','lower':'2'}, 'meter':'4/4', 'keys':keys},
            'warnings':sorted(warnings)}
