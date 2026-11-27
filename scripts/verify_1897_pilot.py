from collections import Counter, defaultdict
from pathlib import Path
import csv
import hashlib
import subprocess
from tempfile import TemporaryDirectory
from openpyxl import load_workbook

root = Path(__file__).resolve().parents[1]
source_dir = root / 'data/source'
export = source_dir / 'ListIndust_FullText/ListIndust97_full_text.csv'
roster = source_dir / 'Industrialists_382.xlsx'
archived = root / 'results/1897_automated_pilot'
script = root / 'scripts/segment_shenbao_1897.R'
scratch = TemporaryDirectory()
out = Path(scratch.name) / 'pilot'
rerun = Path(scratch.name) / 'rerun'
thresholds_output = Path(scratch.name) / 'threshold_output'

def read(path):
    with path.open(encoding='utf-8-sig', newline='') as stream:
        return list(csv.DictReader(stream))

def run(source, output):
    subprocess.run(['Rscript', '--vanilla', str(script), str(source), str(roster), str(output)], check=True)

run(export, out)
run(export, rerun)
for name in ['documents.csv', 'segments.csv', 'roster_qualified_segments.csv', 'roster_mentions.csv', 'boundary_decisions.csv']:
    assert (out / name).read_bytes() == (rerun / name).read_bytes(), name
    assert (out / name).read_bytes() == (archived / name).read_bytes(), name

docs = {r['DocID']: r for r in read(export)}
manifest = {r['DocID']: r for r in read(out / 'documents.csv')}
assert len(docs) == len(manifest) == 23
assert all(r['filter_status'] == 'eligible' for r in manifest.values())
assert all(int(manifest[id_]['characters']) == len(r['Text']) for id_, r in docs.items())
segments = read(out / 'segments.csv')
by_id = {r['segment_id']: r for r in segments}
by_doc = defaultdict(list)
for segment in segments:
    by_doc[segment['doc_id']].append(segment)
assert len(segments) == len(by_id) == 81
assert set(by_doc) == set(docs)
for id_, group in by_doc.items():
    text = docs[id_]['Text']
    cursor = 1
    for s in group:
        start, end = int(s['start_char']), int(s['end_char'])
        assert start == cursor
        assert text[start - 1:end] == s['text']
        assert len(s['text']) == int(s['characters'])
        cursor = end + 1
    assert cursor == len(text) + 1

workbook = load_workbook(roster, read_only=True, data_only=True)
names = {row[0].strip() for row in list(workbook.active.values)[1:]}
assert len(names) == 382
word_matches = Counter()
for id_, doc in docs.items():
    for field in ('Title', 'Text'):
        for name in names:
            start = doc[field].find(name)
            while start >= 0:
                word_matches[id_, field, name, start + 1] += 1
                start = doc[field].find(name, start + len(name))
mentions = read(out / 'roster_mentions.csv')
assert word_matches == Counter((r['doc_id'], r['field'], r['roster_name'], int(r['start_char'])) for r in mentions)
for r in mentions:
    start, end = int(r['start_char']), int(r['end_char'])
    assert docs[r['doc_id']][r['field']][start - 1:end] == r['roster_name']
    segment = by_id[r['segment_id']]
    assert int(segment['start_char']) <= start <= end <= int(segment['end_char'])
assert len(mentions) == 18 and len({r['roster_name'] for r in mentions}) == 9
assert sum(r['identity_status'] == 'likely_name_boundary_collision' for r in mentions) == 1
qualifying_counts = Counter(r['segment_id'] for r in mentions
                            if r['field'] == 'Text' and r['identity_status'] == 'unverified_exact_name')
qualified = read(out / 'roster_qualified_segments.csv')
assert len(qualified) == 16
assert {r['segment_id'] for r in qualified} == set(qualifying_counts)
assert all(int(r['qualifying_roster_mentions']) == qualifying_counts[r['segment_id']] for r in segments)
assert all(r['meets_roster_requirement'] == ('TRUE' if qualifying_counts[r['segment_id']] else 'FALSE')
           for r in segments)


boundaries = read(out / 'boundary_decisions.csv')
for b in boundaries:
    start = int(b['offset']) - 1
    assert docs[b['doc_id']]['Text'][start:].startswith(b['marker'])
    assert any(s['start_char'] == b['offset'] and s['boundary_before'] == b['evidence']
               for s in by_doc[b['doc_id']]) == (b['action'] == 'split')
assert sum(r['action'] == 'split' for r in boundaries) == 58

fixture = Path(scratch.name) / 'threshold_fixture.csv'
with fixture.open('w', newline='', encoding='utf-8') as stream:
    writer = csv.writer(stream)
    writer.writerow(['DocID', 'Date', 'Title', 'Source', 'Text'])
    for length in (49, 50, 9000, 9001):
        writer.writerow([f'test{length}', '18970101', '', 'shunpao', '字' * length])
run(fixture, thresholds_output)
assert [r['filter_status'] for r in read(thresholds_output / 'documents.csv')] == [
    'excluded_under_50', 'eligible', 'eligible', 'excluded_over_9000']
assert {r['doc_id'] for r in read(thresholds_output / 'segments.csv')} == {'test50', 'test9000'}
assert read(thresholds_output / 'roster_qualified_segments.csv') == []
for path, expected in {
    roster: '0dc8931968474eec1ef1246e942f5015b3368ae62509dff27855d740936dbe33',
    export: 'f551d4c3445b21d2c670718afeefa273da323d280736d4d1d1c8951ffe748c71',
}.items():
    with path.open('rb') as stream:
        assert hashlib.file_digest(stream, 'sha256').hexdigest() == expected
print('Verified deterministic output, complete source-text reconstruction, exact mention offsets, inclusive length thresholds, and unchanged inputs.')
print('Short segments:', sum(int(s['characters']) < 50 for s in segments))
print('Boundary outcomes:', Counter(b['action'] for b in boundaries))
