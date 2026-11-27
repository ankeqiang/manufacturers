from pathlib import Path
from openpyxl import load_workbook
import csv
import hashlib
import re
import sys
from collections import Counter

root = Path(__file__).resolve().parents[1]
sources = root / 'data/source'
out = Path(sys.argv[1]) if len(sys.argv) == 2 else root / 'results/close_reading'
out.mkdir(parents=True, exist_ok=True)
roster = sources / 'Industrialists_382.xlsx'
exports = sorted((sources / 'ListIndust_FullText').glob('*.csv'))
inputs = [roster, *exports]
hashes = {f: hashlib.sha256(f.read_bytes()).hexdigest() for f in inputs}
w = load_workbook(roster, read_only=True, data_only=True)
names = [row[0].strip() for row in list(w.active.values)[1:]]
assert len(names) == len(set(names)) == 382
rx = re.compile('|'.join(map(re.escape, sorted(names, key=lambda n: (-len(n), n)))))
docs = {}
for f in exports:
    with f.open(encoding='utf-8-sig', newline='') as stream:
        docs.update({r['DocID']: r for r in csv.DictReader(stream)})

# Start and following-item anchors were assigned from close reading, then used
# solely to calculate source offsets. Empty anchors mean the source edge.
annotations = [
('SPSP189712120302','examination results','complete_in_export','','','Whole academy results notice, containing subject and grade sections. 姚維熊 is listed under history, first class. The section heading alone cannot supply the school and session.'),
('SPSP189708070303','court digest','complete_in_export','','○招商局函送','Land dispute over redemption and ownership. Includes the petition, testimony and decision to hear again. The next case concerns stolen bean cakes. The same record also prints 張錫卿 in related testimony, so verify the name reading and the identity.'),
('SPSP189706010310','court digest','complete_in_export','包探顧阿六解張子卿','○包探倪順泉','One reported prosecution, from delivery to court and denial through sentencing and repatriation. Its 張子卿 is described as from Hanyang and is an accused person. The 1912 and 1917 name-matches are police investigators.'),
('SPSP189704030904','published donation list','complete_in_export','','','The dated entries and printed total belong to one relief accounting notice. 李慶祥 is listed among a group of donors. Individual entries separated by ○ are part of the notice.'),
('SPSP189703170902','court digest','complete_in_export','包探沈金隆禀稱某日竊犯林榮生','','One theft case with accusation, testimony and sentence. This account gives 象山 as his native county. Compare with 奉化 in SPSP189703280901 before merging identities.'),
('SPSP189707300308','court digest','complete_in_export','包探秦少卿禀稱林榮生','○水巡捕','One case about theft from 徐雲章, through the sentence and return of the goods. The following report concerns navigation on Suzhou Creek.'),
('SPSP189703280901','court digest','complete_in_export','包探沈金隆禀稱竊犯林榮生','○包探黄四福','One case about theft from 王阿四 and 張志乾, through sentence and repatriation. The printed native county is 奉化. The later spinning-mill case in the same record concerns different people.'),
('SPSP189706080902','court digest','complete_in_export','包探何瑞福解賊犯林榮生','○包探韋阿友','One case about theft aboard the 江天, through sentence and repatriation. The preceding spinning-mill case and following board theft are separate stories.'),
('SPSP189706200901','mixed court digest and ledgers','boundary_provisional','夀麒堂大善士洋三十元','怡情軒洋六元','The target is in the first relief account after the rulings. Stop after its printed total and before a fresh ledger whose entries include month-based payments and a different final accounting. The relief heading is missing and the page image is needed to confirm editorial grouping.'),
('SPSP189708291101','official gazette','likely_name_collision','','','The apparent match 王玉書 appears in 端王玉書唐景崇各假滿請安, likely 端王 / 玉書 / 唐景崇. It is a short entry in the court diary, distinct from the memorials. Retain in the review queue, with no candidate article assigned.'),
('SPSP189708060904','provincial official bulletin','no_exact_roster_name','','','Two dated groups of provincial appointment, arrival and departure notices. No literal roster name in the title or body.'),
('SPSP189706180102','telegraphed official dispatch','no_exact_roster_name','','','Introductory dispatch and separate edicts, including 張之萬’s death and appointments. No literal roster name in the title or body.'),
('SPSP189708210103','telegraphed official dispatch','no_exact_roster_name','','','Two edicts, the second giving awards for compilation work and listing numerous officials. No literal roster name in the title or body.'),
('SPSP189711251201','official gazette','no_exact_roster_name','','','Palace diary and several complete memorials on subjects including tax collection, mining commendations and the salt trade. No literal roster name in the title or body.'),
('SPSP189706251201','official gazette','no_exact_roster_name','','','Palace diary followed by separate memorials on appointments and salt-tax accounting. No literal roster name in the title or body.'),
('SPSP189712061101','official gazette','no_exact_roster_name','','','Palace diary followed by memorials on official handover, leave, opium levies and other subjects. No literal roster name in the title or body.'),
('SPSP189702140903','published donation list','check_export_completeness','','','One 元濟善堂 congee-relief ledger as available. OCR has large gaps and the closing layout needs the page image. Several donations overlap the same-day public acknowledgement in SPSP189702140402.'),
('SPSP189702140402','signed public acknowledgement','complete_in_export','','','One public appeal and acknowledgement, from 謹啓者 through the 元濟善堂 directors’ signatures. Preserve the purpose and full account. Link the same-day ledger as possible evidence of the same campaign.'),
('SPSP189702150904','published donation list','complete_in_export','','','One 仁濟善堂 accounting notice, from the opening dated entry through the total. 郭亮甫 occurs within one date block. This notice names a different charity from the 元濟善堂 items.'),
('SPSP189701060307','court digest','complete_in_export','包探禀稱偷兒陳吉卿','○楊浩泉','One short watch-theft hearing, from complaint through disposition. Both name occurrences belong to the same item. The preceding kerosene dispute in this export is unrelated.'),
('SPSP189701080901','court digest','complete_in_export','竊犯陳吉卿前由大令訊明','','A one-sentence repatriation update at the end of the digest. Keep the entire 39-character item and link it as a possible follow-up to the January 6 hearing. The previous case concerns a promissory note.'),
('SPSP189712300901','examination results','complete_in_export','','','One Ningbo notice from the correspondent’s lead through the ranked names. 陳彭年 appears in the results. Preserve the exam and location context.'),
('SPSP189708260903','published donation list','complete_in_export','','','One Hangzhou relief list from first entries through the printed total. 陳瑞堂 appears among names pooled by contribution.'),
]

samples = [
('SPSP190712220405','subscription list','complete_in_export','','','Keep the full railway-share subscription list. Amount tiers are part of a single accounting notice.'),
('SPSP190704251901','mixed local news and court digest','complete_in_export','西崽陳福康前與吳陳氏姘識','○义袋角裕源紗廠','The export title concerns rice hoarding. The roster name is in one later court story about a ring, ending with the disposition before a separate mill-worker case. The title is unrelated to this story.'),
('SPSP191205010722','local news brief','complete_in_export','','','Generic title 訊. The heading 形跡可疑 and the whole account of Zhang’s police intervention and the ruling form one brief.'),
('SPSP191205280301','mixed national news and policy text','complete_in_export','','導淮興墾條議','Keep the complete Tibet dispatch through 容探明再告. The following policy essay has a recognizable heading despite the lack of a separating space.'),
('SPSP191709261120','standalone case report','complete_in_export','','','Keep the full fraud report and procedural history. The target is the investigator, not the defendant.'),
('SPSP191708281001','local news and signed notices','complete_in_export','醫學博士周森友駐申博士','賛揚周鳴岐大醫士','The target signs a physician’s introduction. The signatories and 同啓 close the notice, followed immediately by a testimonial for a different physician.'),
('SPSP192212011313','standalone institutional news','complete_in_export','','','One mobile library report. Keep the organizers, rationale, books and itinerary together.'),
('SPSP192204151401','digest of association and civic news','complete_in_export','江蘇縣議員聯合會自設立後','　　國聞通信社云灌雲','The target appears among signatories of a Shuyang council letter. Keep the article’s lead and letter together through the signatures. The next dispatch has a new sender and subject.'),
('SPSP192710210902','one report quoting an invitation','complete_in_export','','','The report and quoted invitation form the same item. Keep the full invitation through 同啓. Middle dots separate names and clauses.'),
('SPSP192704150401','wire digest','boundary_provisional','南京　中央委員張靜江','　　南京　東路軍總政治部','Candidate is the complete one-line Nanjing wire about Zhang Jingjiang and Cai Yuanpei arriving. Preserve the larger wire digest as parent. Page layout may show the wire grouped under an umbrella heading.'),
('SPSP193705011303','aviation news','check_export_completeness','','','The 200-character export matches its headline but begins with 六時、該機由福州續飛, which may be continuation text or a clipped lead. Keep the intact available body and verify whether more text precedes it. Check the proxy notation before inferring attendance.'),
('SPSP193702261501','mixed local news','complete_in_export','本市授綏捐金紀念贈品展覽會','　　决定水電標單','Keep the full exhibition report through the next scheduled visit. The target is a visitor. The surrounding crime stories and following utilities brief concern other matters.'),
('SPSP194704100611','standalone meeting report','complete_in_export','','','One committee meeting report with Wang Xiaolai and Wu Rencang. Numbered agenda items and the office-location note stay with the meeting.'),
('SPSP194712050601','mixed education and sports page','complete_in_export','足球裁判被兇毆裁判會決依法訴究','　　本屆羽球聯賽','Keep headline, meeting attendance and both resolutions in one item. The target is listed as a council adviser. The football match above and badminton schedule below are separate items.'),
]

def convert(row):
    doc_id, genre, status, start_anchor, after_anchor, note = row
    d = docs[doc_id]
    text = d['Text']
    assert 50 <= len(text) <= 9000
    body_hits = list(rx.finditer(text))
    title_hits = list(rx.finditer(d['Title']))
    selected = status not in {'no_exact_roster_name', 'likely_name_collision'}
    if selected:
        start = text.index(start_anchor) if start_anchor else 0
        end = text.index(after_anchor, start + 1) if after_anchor else len(text)
        if after_anchor:
            while text[end - 1].isspace():
                end -= 1
        article = text[start:end]
        assert all(start <= m.start() < m.end() <= end for m in body_hits)
        assert body_hits and article
        assert all(text[m.start():m.end()] == m.group() for m in body_hits)
        start += 1
        title_relation = 'parent title only' if start != 1 or doc_id == 'SPSP189706200901' else 'title describes selected item'
    else:
        assert bool(body_hits or title_hits) == (status == 'likely_name_collision')
        start = end = article = title_relation = ''
    return {
        'doc_id': doc_id, 'date': d['Date'], 'export_title': d['Title'],
        'source_characters': len(text), 'genre': genre,
        'body_matches_with_source_offset': '; '.join(f'{m.group()}@{m.start()+1}' for m in body_hits),
        'title_matches': '; '.join(m.group() for m in title_hits),
        'reading_decision': status, 'title_relation': title_relation, 'start_char_1_based': start,
        'end_char_inclusive': end, 'reading_note': note, 'selected_source_text': article,
    }

def write(name, rows):
    result = [convert(row) for row in rows]
    with (out / name).open('w', encoding='utf-8-sig', newline='') as stream:
        writer = csv.DictWriter(stream, fieldnames=result[0].keys())
        writer.writeheader()
        writer.writerows(result)
    with (out / name).open(encoding='utf-8-sig', newline='') as stream:
        assert len(list(csv.DictReader(stream))) == len(rows)
    print(name, Counter(row['reading_decision'] for row in result))
    return result

review = write('1897_document_review.csv', annotations)
sample = write('1907_to_1947_sample_review.csv', samples)
assert len(review) == len([d for d in docs if d.startswith('SPSP1897')]) == 23
assert Counter(r['date'][:4] for r in sample) == dict.fromkeys(['1907','1912','1917','1922','1927','1937','1947'],2)
assert next(len(row['selected_source_text']) for row in review if row['doc_id']=='SPSP189701080901') == 39
assert next(row['end_char_inclusive'] for row in review if row['doc_id']=='SPSP189706200901') < 1300
assert hashes == {f: hashlib.sha256(f.read_bytes()).hexdigest() for f in inputs}
