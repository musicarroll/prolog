#!/usr/bin/env python3
"""Generate and concatenate twenty labeled MusicXML imitation studies."""
from copy import deepcopy
from pathlib import Path
import subprocess
import tempfile
import xml.etree.ElementTree as ET

ROOT = Path(__file__).resolve().parent.parent
OUTPUT = ROOT / 'examples/imitation_review/twenty_piano_imitations.xml'


def main():
    with tempfile.TemporaryDirectory(prefix='musicomp_piano_') as directory:
        result = subprocess.run(
            ['swipl', '-q', '-s', 'examples/twenty_piano_imitations.pl', '--', directory],
            cwd=ROOT, check=True, text=True, capture_output=True,
        )
        entries = [line.split('|', 4) for line in result.stdout.splitlines()]
        if len(entries) != 20:
            raise ValueError(f'Expected 20 studies, got {len(entries)}')
        score = ET.parse(entries[0][4]).getroot()
        work = ET.Element('work')
        ET.SubElement(work, 'work-title').text = 'Twenty short imitations for piano'
        score.insert(0, work)
        part = score.find('part')
        part.clear()
        part.set('id', 'P1')
        measure_number = 1
        for number, key, kind, variant, filename in entries:
            source = ET.parse(filename).getroot()
            measures = source.findall('./part/measure')
            if len(measures) != 12:
                raise ValueError(f'Study {number} has {len(measures)} measures')
            for index, original in enumerate(measures):
                measure = deepcopy(original)
                measure.set('number', str(measure_number))
                if index == 0:
                    if measure_number != 1:
                        # Each piece retains its own piano clefs and time signature.
                        measure.insert(0, ET.Element('print', {'new-system': 'yes'}))
                    direction = ET.Element('direction', {'placement': 'above'})
                    direction_type = ET.SubElement(direction, 'direction-type')
                    ET.SubElement(direction_type, 'words', {'font-weight': 'bold'}).text = (
                        f'Study {number}: {key}; {kind} second theme'
                    )
                    ET.SubElement(direction, 'staff').text = '1'
                    attributes = measure.find('attributes')
                    fifths = {'C major': 0, 'D major': 2, 'E-flat major': -3,
                              'F major': -1, 'G major': 1}
                    key_signature = ET.Element('key')
                    ET.SubElement(key_signature, 'fifths').text = str(fifths[key])
                    attributes.insert(1, key_signature)
                    measure.insert(list(measure).index(attributes) + 1, direction)
                if index == 11:
                    barline = ET.SubElement(measure, 'barline', {'location': 'right'})
                    ET.SubElement(barline, 'bar-style').text = 'light-light'
                part.append(measure)
                measure_number += 1
        OUTPUT.parent.mkdir(parents=True, exist_ok=True)
        ET.ElementTree(score).write(OUTPUT, encoding='utf-8', xml_declaration=True)
        print(f'Wrote {OUTPUT}: {len(entries)} studies, {measure_number - 1} measures.')


if __name__ == '__main__':
    main()
