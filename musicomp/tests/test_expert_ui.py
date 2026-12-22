"""End-to-end tests for the local HTTP → Prolog expert workspace."""
import http.client
import base64
import io
import json
import shutil
import subprocess
from html.parser import HTMLParser
from pathlib import Path
import sys
import threading
import unittest
import xml.etree.ElementTree as ET
import zipfile

ROOT = Path(__file__).resolve().parent.parent
sys.path.insert(0, str(ROOT / 'expert'))
import ui_server

CANTUS = [['c',0,4],['b',0,3],['c',0,4],['d',0,4],
          ['c',0,4],['e',0,4],['d',0,4],['c',0,4]]
COUNTER = [['c',0,4],['d',0,4],['e',0,4],['f',0,4],
           ['e',0,4],['g',0,4],['b',0,4],['c',0,5]]


class InitialPassageParser(HTMLParser):
    def __init__(self):
        super().__init__()
        self.field = None
        self.text = {}
        self.parallel_weight = None

    def handle_starttag(self, tag, attrs):
        attrs = dict(attrs)
        if tag == 'textarea' and attrs.get('id') in ('cantus', 'counterpoint'):
            self.field = attrs['id']
        if tag == 'input' and attrs.get('id') == 'parallel':
            self.parallel_weight = float(attrs['value'])

    def handle_data(self, data):
        if self.field:
            self.text[self.field] = data

    def handle_endtag(self, tag):
        if tag == 'textarea':
            self.field = None


class WorkspaceTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.server = ui_server.ThreadingHTTPServer(('127.0.0.1',0),ui_server.Handler)
        cls.thread = threading.Thread(target=cls.server.serve_forever,daemon=True)
        cls.thread.start()

    @classmethod
    def tearDownClass(cls):
        cls.server.shutdown()
        cls.server.server_close()
        cls.thread.join()

    def request(self, operation, **extra):
        data = {'operation':operation,'scale':'major','position':'above',
                'cantus':CANTUS,'counterpoint':COUNTER}
        data.update(extra)
        connection = http.client.HTTPConnection('127.0.0.1',self.server.server_port,timeout=20)
        try:
            connection.request('POST','/api',json.dumps(data),{'Content-Type':'application/json'})
            response = connection.getresponse()
            return response.status,json.loads(response.read().decode('utf-8'))
        finally:
            connection.close()

    def test_analyze_and_explain_proposed_change(self):
        status, result = self.request('analyze')
        self.assertEqual(status,200)
        self.assertEqual(result['report']['coverage'],'partial')
        self.assertEqual(result['report']['scale'],'major')
        self.assertEqual(result['validation']['sounding_pitch_result'],'accepted')
        self.assertEqual(result['validation']['exact_generator_result'],'accepted')
        status, result = self.request('replace',measure=2,note=['a',0,4])
        self.assertEqual(status,200)
        evaluation = result['evaluation']
        self.assertEqual(evaluation['counterpoint'][1],['a',0,4])
        self.assertEqual(result['validation']['sounding_pitch_result'],'rejected')
        self.assertTrue(any(x['finding']['severity']=='hard' and x['text']
                            for x in evaluation['explanations']))

    def test_initial_passage_and_strong_preference_remain_soft(self):
        parser = InitialPassageParser()
        parser.feed((ROOT / 'expert/ui/index.html').read_text())
        def pitches(text):
            return [[token[0].lower(),0,int(token[1:])] for token in text.split()]
        status, result = self.request('analyze',cantus=pitches(parser.text['cantus']),
                                      counterpoint=pitches(parser.text['counterpoint']))
        self.assertEqual(status,200)
        self.assertEqual(result['validation']['sounding_pitch_result'],'accepted')
        self.assertFalse(any(f['rule']=='parallel_imperfect_run' for f in result['report']['findings']))
        self.assertGreaterEqual(parser.parallel_weight,8)

        # The old example has a five-third run, but can still be generated
        # when it is explicitly fixed: the preference has not become a rule.
        status, result = self.request('complete',locked=[True]*8,seed=42,candidate_limit=1,
            weights={'contrary_motion':1,'parallel_imperfect_run':parser.parallel_weight})
        self.assertEqual(status,200,result)
        candidate = result['result']['candidates'][0]
        self.assertEqual(candidate['counterpoint'],COUNTER)
        penalty = next(c for c in candidate['contributions'] if c['rule']=='parallel_imperfect_run')
        self.assertEqual(penalty['count'],2)
        self.assertLess(penalty['score'],0)

    def test_generate_analyze_select_and_export(self):
        status, result = self.request('generate',seed=42,candidate_limit=2,
                                      weights={'contrary_motion':1,'parallel_imperfect_run':2})
        self.assertEqual(status,200)
        search = result['result']
        self.assertEqual(search['stop'],'candidate_limit')
        self.assertEqual(len(search['candidates']),2)
        self.assertEqual(search['ranking_scope'],'sample_only')
        candidate = search['candidates'][0]
        self.assertEqual(candidate['analysis']['scale'],'major')
        self.assertIn(candidate['provenance']['source'],('sampled_contour','ordered_search'))
        self.assertTrue(candidate['provenance_explanation'])
        self.assertIn('shared_extreme_measure',search['unscored_preferences'])
        status, exported = self.request('export',counterpoint=candidate['counterpoint'])
        self.assertEqual(status,200)
        root = ET.fromstring(exported['musicxml'])
        self.assertEqual(len(root.findall('./part/measure')),len(CANTUS))
        self.assertEqual(root.findtext('.//staves'),'2')
        self.assertEqual({n.text for n in root.findall('.//note/voice')},{'1','2'})

    def test_complete_preserves_locked_notes_and_independent_open_positions(self):
        locks = [True, True, False, False, False, True, True, True]
        status, result = self.request('complete',locked=locks,seed=42,candidate_limit=3,
                                      weights={'contrary_motion':1,'parallel_imperfect_run':2})
        self.assertEqual(status,200)
        search = result['result']
        self.assertEqual(search['stop'],'candidate_limit')
        self.assertEqual(len(search['candidates']),3)
        self.assertEqual([g['measures'] for g in search['template']['open_groups']],[[3],[4],[5]])
        for candidate in search['candidates']:
            for i, keep in enumerate(locks):
                if keep:
                    self.assertEqual(candidate['counterpoint'][i],COUNTER[i])
            self.assertTrue(candidate['provenance_explanation'])

    def test_complete_rejects_invalid_locks_and_reports_impossible_constraint(self):
        params = dict(seed=42,candidate_limit=2,weights={'contrary_motion':1,'parallel_imperfect_run':2})
        for locks in ([True]*7, [True]*7+[1], None):
            status, result = self.request('complete',locked=locks,**params)
            self.assertEqual(status,400)
            self.assertFalse(result['ok'])
        counter = [note[:] for note in COUNTER]
        counter[2] = ['c',0,4]  # An interior unison is prohibited by the profile.
        status, result = self.request('complete',counterpoint=counter,
                                      locked=[False,False,True,False,False,False,False,False],**params)
        self.assertEqual(status,200)
        self.assertEqual(result['result']['stop'],'exhausted')
        self.assertEqual(result['result']['candidates'],[])

    def test_complete_open_cantus_preserves_both_voices(self):
        cantus_locks = [True, True, True, False, True, True, True, True]
        status, result = self.request('complete',locked=[True]*8,cantus_locked=cantus_locks,
                                      seed=42,candidate_limit=1,
                                      weights={'contrary_motion':1,'parallel_imperfect_run':2})
        self.assertEqual(status,200)
        candidate = result['result']['candidates'][0]
        self.assertEqual(candidate['counterpoint'],COUNTER)
        for i, keep in enumerate(cantus_locks):
            if keep:
                self.assertEqual(candidate['cantus'][i],CANTUS[i])
        self.assertEqual(result['result']['cantus_template']['open_groups'][0]['measures'],[4])
        status, exported = self.request('export',cantus=candidate['cantus'],
                                        counterpoint=candidate['counterpoint'])
        self.assertEqual(status,200)
        self.assertEqual(len(ET.fromstring(exported['musicxml']).findall('./part/measure')),8)

    def test_complete_rejects_invalid_cantus_locks(self):
        params = dict(locked=[True]*8,seed=42,candidate_limit=1,
                      weights={'contrary_motion':1,'parallel_imperfect_run':2})
        for locks in ([True]*7,[True]*7+[1],None):
            status, result = self.request('complete',cantus_locked=locks,**params)
            self.assertEqual(status,400)
            self.assertFalse(result['ok'])

    def test_export_orders_voices_and_writes_measures_in_both_positions(self):
        counter = [['g',0,4]] * 8
        for position in ('above', 'below'):
            status, result = self.request('export',counterpoint=counter,position=position)
            self.assertEqual(status,200)
            root = ET.fromstring(result['musicxml'])
            measures = root.findall('./part/measure')
            self.assertEqual(len(measures),8)
            self.assertEqual(measures[0].findtext('./attributes/time/beats'),'4')
            self.assertEqual(measures[0].findtext('./attributes/time/beat-type'),'4')
            notes = measures[0].findall('note')
            self.assertEqual([n.findtext('voice') for n in notes],['1','2'])
            expected = ['G','C'] if position == 'above' else ['C','G']
            self.assertEqual([n.findtext('pitch/step') for n in notes],expected)
            self.assertEqual([n.findtext('type') for n in notes],['whole','whole'])

    def test_second_species_analyze_generate_and_export(self):
        cantus = [['c',0,4],['d',0,4],['c',0,4]]
        counter = [['c',0,5],['b',0,4],['a',0,4],['b',0,4],['c',0,5]]
        status, result = self.request('second_analyze',cantus=cantus,counterpoint=counter)
        self.assertEqual(status,200,result)
        self.assertEqual(result['validation']['sounding_pitch_result'],'accepted')
        self.assertEqual(result['report']['coverage'],'partial')
        self.assertEqual(result['report']['findings'],[])
        status, result = self.request('second_generate',cantus=cantus,counterpoint=counter,
            seed=42,candidate_limit=1,weights={'contrary_motion':1,'parallel_imperfect_run':10})
        self.assertEqual(status,200,result)
        self.assertEqual(result['result']['unscored_preferences'],['shared_extreme_measure'])
        candidate = result['result']['candidates'][0]
        self.assertEqual(len(candidate['counterpoint']),5)
        status, exported = self.request('second_export',cantus=cantus,counterpoint=candidate['counterpoint'])
        self.assertEqual(status,200,exported)
        root = ET.fromstring(exported['musicxml'])
        measures = root.findall('./part/measure')
        self.assertEqual(len(measures),3)
        self.assertEqual([n.findtext('type') for n in measures[0].findall('note')],['half','half','whole'])
        self.assertEqual([n.findtext('type') for n in measures[-1].findall('note')],['whole','whole'])
        status, invalid = self.request('second_analyze',cantus=cantus,counterpoint=counter[:-1])
        self.assertEqual(status,400,invalid)
        status, invalid = self.request('second_generate',cantus=cantus,counterpoint=counter,
            seed=42,candidate_limit=1,weights={'contrary_motion':1,'parallel_imperfect_run':10},
            exceptions=[{'rule':'voice_crossing'}],allow_exceptions=True)
        self.assertEqual(status,400,invalid)

    def test_second_species_page_is_available(self):
        connection = http.client.HTTPConnection('127.0.0.1',self.server.server_port,timeout=5)
        try:
            connection.request('GET','/second')
            response = connection.getresponse()
            self.assertEqual(response.status,200)
            self.assertIn(b'Second-species counterpoint',response.read())
        finally:
            connection.close()

    def test_third_species_generate_both_positions_and_export(self):
        for position in ('above', 'below'):
            with self.subTest(position=position):
                status, result = self.request('third_generate', position=position,
                    seed=42, candidate_limit=1)
                self.assertEqual(status, 200, result)
                self.assertEqual(result['result']['stop'], 'candidate_limit')
                counter = result['result']['candidates'][0]['counterpoint']
                self.assertEqual(len(counter), 4 * len(CANTUS) - 3)
                def pitch(note):
                    return 12 * note[2] + {'c':0,'d':2,'e':4,'f':5,'g':7,'a':9,'b':11}[note[0]] + note[1]
                for i, cantus_note in enumerate(CANTUS):
                    for note in counter[4*i:4*i+1 if i == len(CANTUS)-1 else 4*i+4]:
                        difference = pitch(note) - pitch(cantus_note)
                        self.assertGreaterEqual(difference, 0) if position == 'above' else self.assertLessEqual(difference, 0)
                status, exported = self.request('third_export', position=position, counterpoint=counter)
                self.assertEqual(status, 200, exported)
                measures = ET.fromstring(exported['musicxml']).findall('./part/measure')
                self.assertEqual(len(measures), len(CANTUS))
                expected = ['quarter']*4 + ['whole'] if position == 'above' else ['whole'] + ['quarter']*4
                self.assertEqual([n.findtext('type') for n in measures[0].findall('note')], expected)
                self.assertEqual([n.findtext('type') for n in measures[-1].findall('note')], ['whole','whole'])
        status, invalid = self.request('third_export', counterpoint=counter[:-1])
        self.assertEqual(status, 400, invalid)
        status, invalid = self.request('third_generate', seed=42, candidate_limit=1,
                                       allow_exceptions=True, exceptions=[])
        self.assertEqual(status, 400, invalid)

    def test_third_species_page_is_available(self):
        connection = http.client.HTTPConnection('127.0.0.1', self.server.server_port, timeout=5)
        try:
            connection.request('GET', '/third')
            response = connection.getresponse()
            self.assertEqual(response.status, 200)
            self.assertIn(b'Third-species counterpoint', response.read())
        finally:
            connection.close()

    def test_fourth_species_generation_and_tied_musicxml(self):
        cantus = [['c',0,4],['d',0,4],['c',0,4],['f',0,4],['e',0,4],['d',0,4],['c',0,4]]
        for position in ('above','below'):
            with self.subTest(position=position):
                status, result = self.request('fourth_generate', position=position, cantus=cantus,
                                              seed=42, candidate_limit=1)
                self.assertEqual(status, 200, result)
                self.assertEqual(result['result']['stop'], 'candidate_limit')
                candidate = result['result']['candidates'][0]
                self.assertEqual(len(candidate['measures']), len(cantus))
                self.assertEqual(candidate['measures'][0][0], 'rest')
                self.assertIsInstance(candidate['interior_unisons'], int)
                status, exported = self.request('fourth_export', position=position, cantus=cantus,
                                                measures=candidate['measures'])
                self.assertEqual(status, 200, exported)
                root = ET.fromstring(exported['musicxml'])
                measures = root.findall('./part/measure')
                self.assertEqual(len(measures), len(cantus))
                first = measures[0].findall('note')
                moving_voice = '1' if position=='above' else '2'
                moving = [n for n in first if n.findtext('voice')==moving_voice]
                self.assertEqual([n.findtext('type') for n in moving], ['half','half'])
                self.assertIsNotNone(moving[0].find('rest'))
                starts = root.findall('.//tie[@type="start"]')
                stops = root.findall('.//tie[@type="stop"]')
                self.assertTrue(starts)
                self.assertEqual(len(starts), len(stops))
                self.assertEqual([n.findtext('type') for n in measures[-1].findall('note')], ['whole','whole'])
                broken = [list(bar) for bar in candidate['measures']]
                broken[1] = [{'tie':['f',0,6]}, broken[1][1]]
                status, rejected = self.request('fourth_export', position=position, cantus=cantus, measures=broken)
                self.assertEqual(status, 400, rejected)
        status, result = self.request('fourth_generate', cantus=CANTUS, seed=14, candidate_limit=1)
        self.assertEqual(status, 200, result)
        self.assertEqual(len(result['result']['candidates']), 1)
        untied = [['rest',['c',0,5]],[['g',0,4],['b',0,4]],[['c',0,5]]]
        status, exported = self.request('fourth_export', cantus=[['c',0,4],['d',0,4],['c',0,4]],
                                        measures=untied)
        self.assertEqual(status, 200, exported)
        self.assertFalse(ET.fromstring(exported['musicxml']).findall('.//tie'))

    def test_fourth_species_page_is_available(self):
        connection = http.client.HTTPConnection('127.0.0.1', self.server.server_port, timeout=5)
        try:
            connection.request('GET', '/fourth')
            response = connection.getresponse()
            self.assertEqual(response.status, 200)
            self.assertIn(b'Fourth-species counterpoint', response.read())
        finally:
            connection.close()

    def test_fifth_species_generation_and_musicxml(self):
        parser = InitialPassageParser()
        parser.feed((ROOT / 'expert/ui/fifth.html').read_text())
        cantus = [[note[0].lower(), 0, int(note[1])] for note in parser.text['cantus'].split()]
        self.assertEqual(len(cantus), 8)
        offsets = {'c':0,'d':2,'e':4,'f':5,'g':7,'a':9,'b':11}
        value = lambda p: 12*p[2]+offsets[p[0]]+p[1]
        for position in ('above', 'below'):
            with self.subTest(position=position):
                status, result = self.request('fifth_generate', position=position, cantus=cantus,
                                              seed=42, candidate_limit=2, measures='ignored')
                self.assertEqual(status, 200, result)
                candidates = result['result']['candidates']
                self.assertEqual(len(candidates), 2)
                self.assertNotEqual(candidates[0], candidates[1])
                self.assertGreater(result['result']['candidates_examined'], len(candidates))
                ranks = []
                # The second upper result used to tie G4 into unison in bar 4.
                for candidate in candidates:
                    self.assertEqual(candidate['interior_unisons'], 0)
                    rhythms = [tuple((e.get('rest'), e.get('duration'), e.get('tie')) for e in bar)
                               for bar in candidate['measures']]
                    pitches = [[value(e['pitch']) for e in bar if 'pitch' in e]
                               for bar in candidate['measures']]
                    halfway = len(rhythms) // 2
                    early = {rhythm for rhythm in rhythms[:halfway] if len(rhythm) >= 3}
                    reused = [i for i, rhythm in enumerate(rhythms[halfway:], halfway + 1)
                              if rhythm in early]
                    transposed = []
                    for i in reused:
                        for j in range(halfway):
                            if rhythms[i - 1] != rhythms[j]:
                                continue
                            shifts = {b - a for a, b in zip(pitches[j], pitches[i - 1])}
                            if len(shifts) == 1 and 0 not in shifts:
                                transposed.append(i)
                                break
                    self.assertEqual(candidate['rhythmic_reuse_measures'], reused)
                    self.assertEqual(candidate['transposed_reuse_measures'], transposed)
                    ranks.append((candidate['interior_unisons'], -len(reused), -len(transposed)))
                    for c, bar in zip(cantus[1:-1], candidate['measures'][1:-1]):
                        self.assertTrue(all(value(e['pitch']) != value(c)
                                            for e in bar if 'pitch' in e))
                self.assertEqual(ranks, sorted(ranks))
                if position == 'above':
                    self.assertTrue(candidates[0]['rhythmic_reuse_measures'])
                measures = candidates[0]['measures']
                for c, bar in zip(cantus, measures):
                    for event in bar:
                        if 'pitch' in event:
                            if position == 'above':
                                self.assertGreaterEqual(value(event['pitch']),value(c))
                            else:
                                self.assertLessEqual(value(event['pitch']),value(c))
                status, exported = self.request('fifth_export', position=position, cantus=cantus,
                                                measures=measures)
                self.assertEqual(status, 200, exported)
                root = ET.fromstring(exported['musicxml'])
                bars = root.findall('./part/measure')
                self.assertEqual(len(bars), len(cantus))
                moving_voice = '1' if position == 'above' else '2'
                for bar in bars:
                    for voice in ('1','2'):
                        self.assertEqual(sum(int(n.findtext('duration')) for n in bar.findall('note')
                                             if n.findtext('voice') == voice), 8)
                moving = [n for n in root.findall('.//note') if n.findtext('voice') == moving_voice]
                self.assertIn('quarter', [n.findtext('type') for n in moving])
                self.assertEqual([n.findtext('type') for n in moving],
                                 [e.get('duration', e.get('rest')) for bar in measures for e in bar])
                self.assertEqual(len(root.findall('.//tie[@type="start"]')),
                                 len(root.findall('.//tie[@type="stop"]')))
                broken = [[dict(event) for event in bar] for bar in measures]
                for bar in broken:
                    for event in bar:
                        if event.get('tie') == 'stop':
                            event['pitch'] = ['f',0,6]
                            break
                    else:
                        continue
                    break
                status, rejected = self.request('fifth_export', position=position, cantus=cantus,
                                                measures=broken)
                self.assertEqual(status, 400, rejected)
        status, rejected = self.request('fifth_generate', cantus=cantus, seed=7, candidate_limit=1,
                                        allow_exceptions=True)
        self.assertEqual(status, 400, rejected)

    def test_fifth_species_page_is_available(self):
        connection = http.client.HTTPConnection('127.0.0.1', self.server.server_port, timeout=5)
        try:
            for path, text in (('/fifth', b'Fifth-species counterpoint'), ('/fifth.js', b'counterpointEvents')):
                connection.request('GET', path)
                response = connection.getresponse()
                self.assertEqual(response.status, 200)
                self.assertIn(text, response.read())
        finally:
            connection.close()

    def test_fifth_completion_keeps_mixed_rhythm_and_shares_tie_lock(self):
        cantus = [[n,0,4] for n in 'cdegfedc']
        def note(name, octave, duration, tie='none', accidental=0):
            return {'pitch':[name,accidental,octave], 'duration':duration, 'tie':tie}
        measures = [
            [{'rest':'half'}, note('b',4,'half','start',1)],
            [note('b',4,'half','stop',1), note('f',6,'half','start')],
            [note('f',6,'quarter','stop'), note('g',4,'quarter'), note('c',5,'half','start')],
            [note('c',5,'half','stop'), note('b',4,'half')],
            [note('a',4,'quarter'), note('b',4,'quarter'), note('c',5,'half')],
            [note('e',5,'quarter'), note('f',5,'eighth'), note('e',5,'eighth'), note('c',5,'half','start')],
            [note('c',5,'half','stop'), note('b',4,'half')],
            [note('c',5,'whole')],
        ]
        locks = [True, False] + [True]*12
        cantus_locks = [True]*8
        cantus_locks[3] = False
        status, result = self.request('fifth_complete', cantus=cantus, measures=measures,
                                      locked=locks, cantus_locked=cantus_locks, candidate_limit=2)
        self.assertEqual(status, 200, result)
        candidates = result['result']['candidates']
        self.assertEqual(len(candidates), 2)
        self.assertTrue(any(candidate['cantus'][3] != cantus[3] for candidate in candidates))
        for candidate in candidates:
            for source, completed, keep in zip(cantus, candidate['cantus'], cantus_locks):
                if keep:
                    self.assertEqual(completed, source)
            corrected = candidate['measures']
            repaired = corrected[1][1]['pitch']
            self.assertNotEqual(repaired, ['f',0,6])
            self.assertEqual(corrected[2][0]['pitch'], repaired)
            expected = [[dict(event) for event in bar] for bar in measures]
            expected[1][1]['pitch'] = expected[2][0]['pitch'] = repaired
            self.assertEqual(corrected, expected)
        status, result = self.request('fifth_complete', cantus=cantus, measures=measures,
                                      locked=locks+[True], cantus_locked=cantus_locks, candidate_limit=1)
        self.assertEqual(status, 400, result)

    @unittest.skipUnless(shutil.which('node'), 'Node.js is needed for the playback scheduling check')
    def test_fifth_playback_scheduling(self):
        subprocess.run(['node', 'tests/fifth_playback_test.js'], cwd=ROOT, check=True)

    def test_fourth_completion_preserves_attacks_and_tie_rhythm(self):
        cantus = [['c',0,4],['d',0,4],['c',0,4],['f',0,4],['e',0,4],['d',0,4],['c',0,4]]
        measures = [['rest',['c',0,4]],[{'tie':['c',0,4]},['b',0,3]],
            [{'tie':['b',0,3]},['a',0,3]],[{'tie':['a',0,3]},['d',0,4]],
            [{'tie':['d',0,4]},['c',0,4]],[{'tie':['c',0,4]},['b',0,3]],[['c',0,4]]]
        for voice in ('cantus', 'counterpoint'):
            locks, cantus_locks = [True]*7, [True]*7
            (cantus_locks if voice=='cantus' else locks)[3] = False
            status, result = self.request('fourth_complete', cantus=cantus, position='below', measures=measures,
                locked=locks, cantus_locked=cantus_locks, seed=42, candidate_limit=1)
            self.assertEqual(status, 200, result)
            candidate = result['result']['candidates'][0]
            for old, new, keep in zip(cantus,candidate['cantus'],cantus_locks):
                if keep: self.assertEqual(old,new)
            attacks = [n for bar in candidate['measures'] for n in bar if isinstance(n,list)]
            original = [n for bar in measures for n in bar if isinstance(n,list)]
            for old,new,keep in zip(original,attacks,locks):
                if keep: self.assertEqual(old,new)
            for i in range(1,len(measures)-1):
                self.assertEqual(candidate['measures'][i][0]['tie'],candidate['measures'][i-1][-1])
        untied = [['rest',['c',0,5]],[['a',0,4],['b',0,4]],[['c',0,5]]]
        status, result = self.request('fourth_complete', cantus=[['c',0,4],['d',0,4],['c',0,4]],
            measures=untied, locked=[False]*4, cantus_locked=[True]*3, seed=42, candidate_limit=3)
        self.assertEqual(status,200,result)
        self.assertTrue(result['result']['candidates'])
        self.assertTrue(all(isinstance(x['measures'][1][0],list) for x in result['result']['candidates']))
        tied = [['rest',['c',0,4]],[{'tie':['c',0,4]},['b',0,3]],[['c',0,4]]]
        status, result = self.request('fourth_complete', cantus=[['c',0,4],['d',0,4],['c',0,4]],
            position='below', measures=tied, locked=[False]*3, cantus_locked=[True]*3, seed=42, candidate_limit=2)
        self.assertEqual(status,200,result)
        candidates=result['result']['candidates']
        self.assertEqual(len(candidates),2)
        self.assertNotEqual(candidates[0]['measures'][0][1],candidates[1]['measures'][0][1])
        for candidate in candidates:
            self.assertEqual(candidate['measures'][1][0]['tie'],candidate['measures'][0][1])

    def test_fourth_cantus_alternatives_keep_counterpoint(self):
        cantus = [['c',0,4],['d',0,4],['c',0,4],['f',0,4],['e',0,4],['d',0,4],['c',0,4]]
        measures = [['rest',['c',0,4]],[{'tie':['c',0,4]},['b',0,3]],
            [{'tie':['b',0,3]},['a',0,3]],[{'tie':['a',0,3]},['d',0,4]],
            [{'tie':['d',0,4]},['c',0,4]],[{'tie':['c',0,4]},['b',0,3]],[['c',0,4]]]
        status,result = self.request('fourth_generate_cantus', cantus=cantus, position='below',
                                     measures=measures, seed=42, candidate_limit=2)
        self.assertEqual(status,200,result)
        candidates = result['result']['candidates']
        self.assertEqual(len(candidates),2)
        self.assertGreaterEqual(candidates[0]['score'],candidates[1]['score'])
        for candidate in candidates:
            self.assertEqual(candidate['measures'],measures)
            self.assertNotEqual(candidate['cantus'],cantus)
            self.assertEqual(candidate['cantus'][0],cantus[0])
            self.assertEqual(candidate['cantus'][-1],cantus[-1])

    def test_fourth_scoped_crossing_with_ties(self):
        cantus = [['c',0,4],['g',0,4],['f',0,3],['f',0,4],['e',0,4],['d',0,4],['c',0,4]]
        measures = [['rest',['c',0,4]],[{'tie':['c',0,4]},['e',0,4]],
            [{'tie':['e',0,4]},['d',0,4]],[{'tie':['d',0,4]},['a',0,4]],
            [{'tie':['a',0,4]},['g',0,4]],[['a',0,4],['b',0,4]],[['c',0,5]]]
        args = dict(cantus=cantus,measures=measures,position='above')
        status, analyzed = self.request('fourth_analyze',**args)
        self.assertEqual(status,200,analyzed)
        self.assertEqual(sum(f['rule']=='voice_crossing' for f in analyzed['report']['findings']),3)
        exceptions=[]
        for measure,beat in ((2,1),(2,3),(4,1)):
            status,result=self.request('fourth_annotate_crossing',**args,measure=measure,beat=beat,rationale='Intentional crossing')
            self.assertEqual(status,200,result)
            exceptions.append(result['annotation'])
        completion=dict(args,locked=[True]*7+[False],cantus_locked=[True]*7,seed=42,candidate_limit=1)
        status,result=self.request('fourth_complete',**completion)
        self.assertEqual(status,200,result)
        self.assertEqual(result['result']['candidates'],[])
        status,result=self.request('fourth_complete',**completion,exceptions=exceptions,allow_exceptions=False)
        self.assertEqual(status,400,result)
        status,result=self.request('fourth_complete',**completion,exceptions=exceptions,allow_exceptions=True)
        self.assertEqual(status,200,result)
        self.assertEqual(result['result']['candidates'][0]['measures'],measures)
        self.assertEqual(result['result']['candidates'][0]['applied_exceptions'],exceptions)
        status,result=self.request('fourth_generate_cantus',**args,seed=42,candidate_limit=1,
                                   exceptions=exceptions,allow_exceptions=True)
        self.assertEqual(status,200,result)
        self.assertTrue(result['result']['candidates'])
        self.assertEqual(result['result']['candidates'][0]['measures'],measures)
        self.assertNotEqual(result['result']['candidates'][0]['cantus'],cantus)
        status,result=self.request('fourth_validate_exceptions',exceptions=exceptions)
        self.assertEqual(status,200,result)
        altered=dict(exceptions[-1],related_overlaps=[])
        status,result=self.request('fourth_validate_exceptions',exceptions=[altered])
        self.assertEqual(status,400,result)
        parallel=dict(exceptions[0],rule='parallel_perfect')
        status,result=self.request('fourth_complete',**completion,exceptions=[parallel],allow_exceptions=True)
        self.assertEqual(status,400,result)

    def test_fourth_musicxml_import_roundtrip_and_rejects_broken_ties(self):
        cantus=[['c',0,4],['d',0,4],['c',0,4]]
        for position,measures in (
            ('above',[['rest',['c',0,5]],[{'tie':['c',0,5]},['b',0,4]],[['c',0,5]]]),
            ('below',[['rest',['c',0,4]],[['g',0,3],['b',0,3]],[['c',0,4]]])):
            status,exported=self.request('fourth_export',cantus=cantus,position=position,measures=measures)
            self.assertEqual(status,200,exported)
            data=exported['musicxml'].encode()
            status,imported=self.request('fourth_import',position=position,filename='score.musicxml',
                                        data=base64.b64encode(data).decode())
            self.assertEqual(status,200,imported)
            self.assertEqual(imported['imported']['cantus'],cantus)
            self.assertEqual(imported['imported']['measures'],measures)
            wrong_position='below' if position=='above' else 'above'
            status,rejected=self.request('fourth_import',position=wrong_position,filename='score.musicxml',
                                        data=base64.b64encode(data).decode())
            self.assertEqual(status,400,rejected)
            archive=io.BytesIO()
            with zipfile.ZipFile(archive,'w') as zipped:
                zipped.writestr('META-INF/container.xml',
                    '<container xmlns="urn:oasis:names:tc:opendocument:xmlns:container">'
                    '<rootfiles><rootfile full-path="score.xml"/></rootfiles></container>')
                zipped.writestr('score.xml',data)
            status,compressed=self.request('fourth_import',position=position,filename='score.mxl',
                                           data=base64.b64encode(archive.getvalue()).decode())
            self.assertEqual(status,200,compressed)
            self.assertEqual(compressed['imported']['measures'],measures)
            if position=='above':
                root=ET.fromstring(data)
                tied=root.find('./part/measure[@number="2"]/note/pitch/step')
                tied.text='D'
                status,rejected=self.request('fourth_import',position=position,filename='broken.musicxml',
                    data=base64.b64encode(ET.tostring(root)).decode())
                self.assertEqual(status,400,rejected)
                transposing=data.replace(b'<divisions>',b'<transpose><chromatic>2</chromatic></transpose><divisions>',1)
                status,rejected=self.request('fourth_import',position=position,filename='transpose.musicxml',
                    data=base64.b64encode(transposing).decode())
                self.assertEqual(status,400,rejected)

    def test_third_crossing_explanations_and_scoped_completion(self):
        cantus = [['c',0,4],['b',0,3],['g',0,4],['d',0,4],['c',0,4],['e',0,4],['d',0,4],['c',0,4]]
        counter = [['c',0,5],['b',0,4],['a',0,4],['g',0,4],['d',0,5],['c',0,5],['b',0,4],['d',0,5],
                   ['e',0,5],['d',0,5],['e',0,5],['e',0,4],['f',0,4],['g',0,4],['a',0,4],['b',0,4],
                   ['c',0,5],['b',0,4],['a',0,4],['g',0,4],['c',0,5],['b',0,4],['c',0,5],['e',0,5],
                   ['f',0,5],['d',0,5],['c',0,5],['b',0,4],['c',0,5]]
        passage = {'cantus':cantus, 'counterpoint':counter}
        status, analyzed = self.request('third_analyze', **passage)
        self.assertEqual(status, 200, analyzed)
        self.assertEqual(analyzed['report']['coverage'], 'partial')
        self.assertTrue(any(f['rule']=='voice_crossing' and f['beat']==4 for f in analyzed['report']['findings']))
        status, annotated = self.request('third_annotate_crossing', **passage,
                                         measure=3, beat=4, rationale='Intentional crossing')
        self.assertEqual(status, 200, annotated)
        exception = annotated['annotation']
        self.assertEqual([x['index'] for x in exception['related_overlaps']], [11,12])
        locks = [True]*len(counter)
        locks[-1] = False
        args = dict(passage, locked=locks, cantus_locked=[True]*len(cantus), seed=42, candidate_limit=1)
        status, rejected = self.request('third_complete', **args)
        self.assertEqual(status, 200, rejected)
        self.assertEqual(rejected['result']['candidates'], [])
        status, rejected = self.request('third_complete', **args, exceptions=[exception], allow_exceptions=False)
        self.assertEqual(status, 400, rejected)
        status, completed = self.request('third_complete', **args, exceptions=[exception], allow_exceptions=True)
        self.assertEqual(status, 200, completed)
        candidate = completed['result']['candidates'][0]
        self.assertEqual(candidate['counterpoint'], counter)
        self.assertEqual(candidate['applied_exceptions'], [exception])
        status, restored = self.request('third_validate_exceptions', exceptions=[exception])
        self.assertEqual(status, 200, restored)
        altered = dict(exception, related_overlaps=[])
        status, rejected = self.request('third_validate_exceptions', exceptions=[altered])
        self.assertEqual(status, 400, rejected)

    def test_third_completion_allows_contrary_actual_barline_approach(self):
        counter = [['c',0,4],['d',0,4],['e',0,4],['f',0,4],['g',0,4],['f',0,4],['g',0,4],['d',0,4],
                   ['e',0,4],['d',0,4],['e',0,4],['g',0,4],['b',0,4],['a',0,4],['g',0,4],['a',0,4],
                   ['e',0,4],['f',0,4],['e',0,4],['g',0,4],['c',0,5],['b',0,4],['a',0,4],['g',0,4],
                   ['a',0,4],['d',0,5],['c',0,5],['b',0,4],['c',0,5]]
        locks = [True]*len(counter)
        locks[-1] = False
        status, result = self.request('third_complete', counterpoint=counter, locked=locks,
            cantus_locked=[True]*len(CANTUS), seed=42, candidate_limit=1)
        self.assertEqual(status, 200, result)
        self.assertEqual(result['result']['candidates'][0]['counterpoint'], counter)

    def test_second_and_third_species_complete_individual_notes_in_both_voices(self):
        second = [['f',0,3],['e',0,3],['d',0,3],['b',0,2],['a',0,2],
                  ['c',0,3],['b',0,2],['b',0,3],['a',0,3],['f',0,3],
                  ['e',0,3],['f',0,3],['g',0,3],['b',0,3],['c',0,4]]
        third = [['c',0,3],['b',0,2],['a',0,2],['c',0,3],['g',0,3],['f',0,3],['g',0,3],['e',0,3],
                 ['c',0,3],['b',0,2],['c',0,3],['e',0,3],['b',0,3],['a',0,3],['g',0,3],['b',0,3],
                 ['a',0,3],['b',0,3],['a',0,3],['f',0,3],['e',0,3],['d',0,3],['e',0,3],['c',0,3],
                 ['g',0,3],['f',0,3],['g',0,3],['b',0,3],['c',0,4]]
        for species, counter in (('second',second),('third',third)):
            for open_voice in ('cantus','counterpoint'):
                with self.subTest(species=species, open_voice=open_voice):
                    locks, cantus_locks = [True]*len(counter), [True]*len(CANTUS)
                    (cantus_locks if open_voice == 'cantus' else locks)[3] = False
                    status, result = self.request(species+'_complete', position='below', counterpoint=counter,
                        locked=locks, cantus_locked=cantus_locks, seed=42, candidate_limit=1,
                        weights={'contrary_motion':1,'parallel_imperfect_run':10})
                    self.assertEqual(status, 200, result)
                    self.assertEqual(result['result']['stop'], 'candidate_limit')
                    candidate = result['result']['candidates'][0]
                    for original, actual, keep in zip(CANTUS, candidate['cantus'], cantus_locks):
                        if keep: self.assertEqual(original, actual)
                    for original, actual, keep in zip(counter, candidate['counterpoint'], locks):
                        if keep: self.assertEqual(original, actual)
        status, result = self.request('second_complete', position='below', counterpoint=second,
            locked=[True]*len(second), cantus_locked=[True]*7, seed=42, candidate_limit=1,
            weights={'contrary_motion':1,'parallel_imperfect_run':10})
        self.assertEqual(status, 400, result)
        status, result = self.request('second_complete', position='below', counterpoint=second,
            locked=[True]*len(second), cantus_locked=[True]*len(CANTUS), seed=42, candidate_limit=1,
            weights={'contrary_motion':1,'parallel_imperfect_run':10}, allow_exceptions=True)
        self.assertEqual(status, 400, result)
        locks = [True]*len(second)
        locks[2:6] = [False]*4
        status, result = self.request('second_complete', position='below', counterpoint=second,
            locked=locks, cantus_locked=[True]*len(CANTUS), seed=42, candidate_limit=2,
            weights={'contrary_motion':1,'parallel_imperfect_run':10})
        self.assertEqual(status, 200, result)
        alternatives = result['result']['candidates']
        self.assertEqual(len(alternatives), 2)
        self.assertNotEqual(alternatives[0]['counterpoint'], alternatives[1]['counterpoint'])
        for candidate in alternatives:
            self.assertEqual(candidate['cantus'], CANTUS)
            for original, actual, keep in zip(second, candidate['counterpoint'], locks):
                if keep: self.assertEqual(original, actual)

    def test_second_species_lower_voice_export(self):
        counter = [['f',0,3],['e',0,3],['d',0,3],['b',0,2],['a',0,2],
                   ['c',0,3],['b',0,2],['b',0,3],['a',0,3],['f',0,3],
                   ['e',0,3],['f',0,3],['g',0,3],['b',0,3],['c',0,4]]
        status, result = self.request('second_analyze',position='below',counterpoint=counter)
        self.assertEqual(status,200,result)
        self.assertEqual(result['validation']['sounding_pitch_result'],'accepted')
        status, result = self.request('second_export',position='below',counterpoint=counter)
        self.assertEqual(status,200,result)
        first = ET.fromstring(result['musicxml']).find('./part/measure')
        self.assertEqual([n.findtext('type') for n in first.findall('note')],['whole','half','half'])
        self.assertEqual([n.findtext('voice') for n in first.findall('note')],['1','2','2'])

    def test_second_species_cantus_alternatives_keep_counterpoint(self):
        counter = [['f',0,3],['e',0,3],['d',0,3],['b',0,2],['a',0,2],
                   ['c',0,3],['b',0,2],['b',0,3],['a',0,3],['f',0,3],
                   ['e',0,3],['f',0,3],['g',0,3],['b',0,3],['c',0,4]]
        status, result = self.request('second_generate_cantus',position='below',counterpoint=counter,
            seed=42,candidate_limit=2,weights={'contrary_motion':1,'parallel_imperfect_run':10})
        self.assertEqual(status,200,result)
        self.assertEqual(len(result['result']['candidates']),2)
        self.assertGreaterEqual(result['result']['candidates_examined'],2)
        self.assertEqual(result['result']['candidate_pool_limit'],10)
        for candidate in result['result']['candidates']:
            self.assertEqual(candidate['counterpoint'],counter)
            self.assertNotEqual(candidate['cantus'],CANTUS)
            self.assertEqual(candidate['cantus'][0],CANTUS[0])
            self.assertEqual(candidate['cantus_melody']['coverage'],'partial')
            melody = next(c for c in candidate['contributions'] if c['rule']=='cantus_melody')
            self.assertEqual(melody['count'],len(candidate['cantus_melody']['findings']))
            self.assertEqual(melody['score'],-3*melody['count'])
            status, checked = self.request('second_analyze',position='below',
                                           cantus=candidate['cantus'],counterpoint=counter)
            self.assertEqual(status,200,checked)
            self.assertEqual(checked['validation']['sounding_pitch_result'],'accepted')

    def test_import_exported_musicxml_and_compressed_score(self):
        status, exported = self.request('export')
        self.assertEqual(status,200)
        xml = exported['musicxml'].encode('utf-8')
        archive = io.BytesIO()
        with zipfile.ZipFile(archive,'w') as zipped:
            zipped.writestr('META-INF/container.xml',
                '<container xmlns="urn:oasis:names:tc:opendocument:xmlns:container">'
                '<rootfiles><rootfile full-path="score.xml"/></rootfiles></container>')
            zipped.writestr('score.xml',xml)
        for filename, content in (('score.musicxml',xml),('score.mxl',archive.getvalue())):
            status, result = self.request('import',filename=filename,
                                          data=base64.b64encode(content).decode())
            self.assertEqual(status,200, result)
            imported = result['imported']
            self.assertEqual(imported['cantus'],CANTUS)
            self.assertEqual(imported['counterpoint'],COUNTER)
            self.assertEqual(imported['source']['measure_numbers'],list(map(str,range(1,9))))
            self.assertTrue(imported['warnings'])
            status, checked = self.request('analyze',cantus=imported['cantus'],
                                           counterpoint=imported['counterpoint'])
            self.assertEqual(status,200)
            self.assertEqual(checked['validation']['sounding_pitch_result'],'accepted')

    def test_import_rejects_unsupported_score_features(self):
        _, exported = self.request('export')
        xml = exported['musicxml']
        cases = [xml.replace('<pitch>', '<tie type="start"/><pitch>',1),
                 xml.replace('<divisions>', '<transpose><chromatic>2</chromatic></transpose><divisions>',1),
                 xml.replace('<beats>4</beats>', '<beats>3</beats>',1),
                 xml.replace('<type>whole</type>', '<type>half</type>',1),
                 xml.replace('<voice>1</voice>', '<voice>1</voice><voice>2</voice>',1),
                 '<!DOCTYPE score-partwise [<!ENTITY test "C">]>' + xml]
        for content in cases:
            status, result = self.request('import',filename='score.xml',
                data=base64.b64encode(content.encode()).decode())
            self.assertEqual(status,400,result)
            self.assertFalse(result['ok'])

    def test_import_independent_fixture_preserves_spelling_and_measure_labels(self):
        def note(step, alter, octave, voice):
            return (f'<note><pitch><step>{step}</step><alter>{alter}</alter>'
                    f'<octave>{octave}</octave></pitch><duration>4</duration>'
                    f'<voice>{voice}</voice><type>whole</type></note>')
        attrs = ('<attributes><divisions>1</divisions><key><fifths>-1</fifths>'
                 '<mode>major</mode></key><time><beats>4</beats><beat-type>4</beat-type>'
                 '</time></attributes>')
        bars = []
        for number, upper, lower in [('10',('C',0,5),('C',0,4)),
                                     ('11',('B',-1,4),('D',0,4)),
                                     ('12',('C',0,5),('C',0,4))]:
            bars.append(f'<measure number="{number}">{attrs if number == "10" else ""}'
                        f'{note(*upper,1)}<backup><duration>4</duration></backup>'
                        f'{note(*lower,2)}</measure>')
        xml = ('<score-partwise><part id="Example">' + ''.join(bars) + '</part></score-partwise>')
        status, result = self.request('import',position='below',filename='independent.xml',
                                      data=base64.b64encode(xml.encode()).decode())
        self.assertEqual(status,200,result)
        score = result['imported']
        self.assertEqual(score['cantus'][1],['b',-1,4])
        self.assertEqual(score['counterpoint'][1],['d',0,4])
        self.assertEqual(score['source']['part_id'],'Example')
        self.assertEqual(score['source']['measure_numbers'],['10','11','12'])
        self.assertEqual(score['source']['keys'][0]['fifths'],'-1')

    def test_annotate_restore_and_opt_in_to_crossing_exception(self):
        cantus = [note[:] for note in CANTUS]
        cantus[3] = ['a',0,4]
        counter = COUNTER
        origin = {'kind':'imported_score','details':{'filename':'example.xml',
                  'measure_numbers':['1','2','3','4','5','6','7','8'],
                  'keys':[{'fifths':'0','mode':None,'cancel':None}]}}
        status, result = self.request('annotate_crossing',cantus=cantus,counterpoint=counter,measure=4,
                                      rationale='Intentional voice crossing',origin=origin)
        self.assertEqual(status,200,result)
        annotation = result['annotation']
        self.assertEqual(annotation['finding']['status'],'violation')
        self.assertEqual(annotation['rule'],'voice_crossing')
        self.assertEqual([f['measures'] for f in annotation['related_overlaps']],[[3,4],[4,5]])
        self.assertEqual(annotation['source']['origin'],origin)
        status, restored = self.request('validate_exceptions',exceptions=[annotation])
        self.assertEqual(status,200,restored)
        self.assertEqual(restored['exceptions'],[annotation])
        status, strict = self.request('complete',cantus=cantus,counterpoint=counter,locked=[True]*8,
            seed=42,candidate_limit=2,weights={'contrary_motion':1,'parallel_imperfect_run':2},
            allow_exceptions=False,exceptions=restored['exceptions'])
        self.assertEqual(status,200,strict)
        self.assertEqual(strict['result']['candidates'],[])
        status, result = self.request('complete',cantus=cantus,counterpoint=counter,locked=[True]*8,
            seed=42,candidate_limit=2,weights={'contrary_motion':1,'parallel_imperfect_run':2},
            allow_exceptions=True,exceptions=restored['exceptions'])
        self.assertEqual(status,200,result)
        self.assertEqual(result['result']['candidates'][0]['applied_exceptions'],[annotation])
        self.assertEqual(result['result']['candidates'][0]['counterpoint'],counter)
        status, exported = self.request('export',cantus=cantus,counterpoint=counter)
        self.assertEqual(status,200,exported)
        self.assertEqual(len(ET.fromstring(exported['musicxml']).findall('./part/measure')),8)
        changed = json.loads(json.dumps(annotation))
        changed['counterpoint'] = ['g',0,4]
        status, invalid = self.request('validate_exceptions',exceptions=[changed])
        self.assertEqual(status,400,invalid)
        old_record = json.loads(json.dumps(annotation))
        old_record['rule'] = 'parallel_perfect'
        old_record['measures'] = [3,4]
        status, invalid = self.request('validate_exceptions',exceptions=[old_record])
        self.assertEqual(status,400,invalid)

    def test_invalid_data_and_search_limit_are_reported(self):
        status, result = self.request('analyze',counterpoint=[['z',0,4]]*8)
        self.assertEqual(status,400)
        self.assertFalse(result['ok'])
        status, result = self.request('generate',seed=42,candidate_limit=9,
                                      weights={'contrary_motion':1,'parallel_imperfect_run':1})
        self.assertEqual(status,400)
        self.assertIn('1 and 8',result['error'])

    def test_static_page_and_cross_origin_rejection(self):
        connection = http.client.HTTPConnection('127.0.0.1',self.server.server_port,timeout=5)
        try:
            connection.request('GET','/')
            response = connection.getresponse()
            self.assertEqual(response.status,200)
            self.assertIn(b'First-species counterpoint',response.read())
            connection.request('POST','/api','{}',{'Content-Type':'application/json','Origin':'http://example.com'})
            response = connection.getresponse()
            self.assertEqual(response.status,403)
            response.read()
            hostile = f'example.test:{self.server.server_port}'
            connection.request('POST','/api','{}',{'Content-Type':'application/json',
                                                    'Host':hostile,'Origin':'http://'+hostile})
            response = connection.getresponse()
            self.assertEqual(response.status,403)
            response.read()
        finally:
            connection.close()


if __name__ == '__main__':
    unittest.main()
