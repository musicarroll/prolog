#!/usr/bin/env python3
"""Local species-counterpoint workspaces; uses only the Python standard library."""
import argparse
import json
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer
from pathlib import Path
import subprocess
from urllib.parse import urlsplit
from musicxml_import import import_first_species
from fourth_xml_import import import_fourth_species

ROOT = Path(__file__).resolve().parent.parent
STATIC = ROOT / 'expert' / 'ui'
WORKER = ROOT / 'expert' / 'ui_worker.pl'
MAX_BODY = 2 * 1024 * 1024
ASSETS = {'/': ('index.html', 'text/html; charset=utf-8'),
          '/app.js': ('app.js', 'text/javascript; charset=utf-8'),
          '/style.css': ('style.css', 'text/css; charset=utf-8'),
          '/species_locks.js': ('species_locks.js', 'text/javascript; charset=utf-8'),
          '/second': ('second.html', 'text/html; charset=utf-8'),
          '/second.js': ('second.js', 'text/javascript; charset=utf-8'),
          '/third': ('third.html', 'text/html; charset=utf-8'),
          '/third.js': ('third.js', 'text/javascript; charset=utf-8'),
          '/fourth': ('fourth.html', 'text/html; charset=utf-8'),
          '/fourth.js': ('fourth.js', 'text/javascript; charset=utf-8'),
          '/fifth': ('fifth.html', 'text/html; charset=utf-8'),
          '/fifth.js': ('fifth.js', 'text/javascript; charset=utf-8')}


def run_worker(request):
    """Send JSON as data to a fixed Prolog entry point, not as a query."""
    if not isinstance(request, dict):
        raise ValueError('Expected a JSON object.')
    if request.get('operation') == 'import':
        return {'ok': True, 'imported': import_first_species(
            request.get('data'), request.get('filename'), request.get('position'))}
    if request.get('operation') == 'fourth_import':
        return {'ok': True, 'imported': import_fourth_species(
            request.get('data'), request.get('filename'), request.get('position'))}
    if request.get('operation') not in ('analyze', 'replace', 'generate', 'complete', 'export', 'annotate_crossing', 'validate_exceptions',
                                        'second_analyze', 'second_generate', 'second_generate_cantus', 'second_export',
                                        'third_generate', 'third_export', 'third_analyze', 'third_annotate_crossing',
                                        'third_validate_exceptions', 'second_complete', 'third_complete',
                                        'fourth_generate', 'fourth_generate_cantus', 'fourth_export', 'fourth_complete', 'fourth_analyze',
                                        'fourth_annotate_crossing', 'fourth_validate_exceptions',
                                        'fifth_generate', 'fifth_complete', 'fifth_export'):
        raise ValueError('Unknown operation.')
    for field in ('cantus', 'counterpoint'):
        if field in request:
            line = request[field]
            operation = request.get('operation', '')
            limit = (125 if operation.startswith('third_') else 63 if operation.startswith('second_') else 32) if field == 'counterpoint' else 32
            if not isinstance(line, list) or not 3 <= len(line) <= limit:
                raise ValueError(f'{field.capitalize()} must contain 3–{limit} notes.')
    if request.get('operation') in ('generate', 'complete', 'second_generate', 'second_generate_cantus', 'third_generate', 'second_complete', 'third_complete', 'fourth_generate', 'fourth_complete', 'fourth_generate_cantus', 'fifth_generate', 'fifth_complete'):
        limit = request.get('candidate_limit')
        if type(limit) is not int or not 1 <= limit <= 8:
            raise ValueError('Choose between 1 and 8 alternatives.')
    if request.get('operation') in ('complete', 'second_complete', 'third_complete'):
        locks = request.get('locked')
        cantus, counterpoint = request.get('cantus'), request.get('counterpoint')
        if (not isinstance(cantus, list) or not isinstance(counterpoint, list) or
            not isinstance(locks, list) or len(locks) != len(counterpoint) or
            len(counterpoint) != ((2 * len(cantus) - 1) if request.get('operation') == 'second_complete' else (4 * len(cantus) - 3) if request.get('operation') == 'third_complete' else len(cantus)) or any(type(x) is not bool for x in locks)):
            raise ValueError('Provide one keep/open choice for each note in both voices.')
        cantus_locks = request.get('cantus_locked', [True] * len(cantus))
        if (not isinstance(cantus_locks, list) or len(cantus_locks) != len(cantus) or
            any(type(x) is not bool for x in cantus_locks)):
            raise ValueError('Provide one keep/open choice for each cantus note.')
    try:
        process = subprocess.run(['swipl', '-q', '-s', str(WORKER)], cwd=str(ROOT),
                                 input=json.dumps(request), text=True,
                                 stdout=subprocess.PIPE, stderr=subprocess.PIPE,
                                 timeout=15, check=True)
    except FileNotFoundError:
        raise RuntimeError('SWI-Prolog (swipl) was not found.')
    except subprocess.TimeoutExpired:
        raise RuntimeError('The request exceeded its time limit.')
    except subprocess.CalledProcessError:
        raise RuntimeError('The counterpoint engine could not complete the request.')
    try:
        return json.loads(process.stdout)
    except ValueError:
        raise RuntimeError('The counterpoint engine returned an unreadable response.')


class Handler(BaseHTTPRequestHandler):
    def send_bytes(self, status, data, content_type):
        self.send_response(status)
        self.send_header('Content-Type', content_type)
        self.send_header('Content-Length', str(len(data)))
        self.send_header('Cache-Control', 'no-store')
        self.send_header('X-Content-Type-Options', 'nosniff')
        self.send_header('Content-Security-Policy', "default-src 'self'; style-src 'self'; script-src 'self'; connect-src 'self'; object-src 'none'; base-uri 'none'")
        self.end_headers()
        self.wfile.write(data)

    def local_host(self):
        port = self.server.server_port
        return self.headers.get('Host') in (f'127.0.0.1:{port}', f'localhost:{port}')

    def do_GET(self):
        if not self.local_host():
            self.send_error(403)
            return
        path = urlsplit(self.path).path
        if path not in ASSETS:
            self.send_error(404)
            return
        filename, content_type = ASSETS[path]
        self.send_bytes(200, (STATIC / filename).read_bytes(), content_type)

    def do_POST(self):
        if not self.local_host():
            self.send_error(403)
            return
        if self.path != '/api':
            self.send_error(404)
            return
        origin = self.headers.get('Origin')
        if origin and (urlsplit(origin).scheme != 'http' or
                       urlsplit(origin).netloc != self.headers.get('Host')):
            self.send_error(403)
            return
        if self.headers.get_content_type() != 'application/json':
            self.send_error(415)
            return
        try:
            size = int(self.headers.get('Content-Length', '0'))
            if not 0 < size <= MAX_BODY:
                raise ValueError('Request is too large or empty.')
            request = json.loads(self.rfile.read(size).decode('utf-8'))
            result = run_worker(request)
            status = 200 if result.get('ok') else 400
        except (ValueError, UnicodeDecodeError) as error:
            result, status = {'ok': False, 'error': str(error)}, 400
        except RuntimeError as error:
            result, status = {'ok': False, 'error': str(error)}, 500
        self.send_bytes(status, json.dumps(result, ensure_ascii=False).encode('utf-8'),
                        'application/json; charset=utf-8')


def main():
    parser = argparse.ArgumentParser(description='Run the local Musicomp expert workspace.')
    parser.add_argument('--port', type=int, default=8765, help='Local port (default: 8765)')
    args = parser.parse_args()
    server = ThreadingHTTPServer(('127.0.0.1', args.port), Handler)
    print(f'Musicomp is ready at http://127.0.0.1:{server.server_port}/', flush=True)
    try:
        server.serve_forever()
    except KeyboardInterrupt:
        pass
    finally:
        server.server_close()


if __name__ == '__main__':
    main()
