# [release] 与作者工作副本的差别：只有一行可移植性修正，见 import 之后；检索部分不变。
# -*- coding: utf-8 -*-
"""第二篇查新（续）：细读最接近文献的摘要 + 补充检索式。
用法（发布包根目录）: python -I -X utf8 literature/novelty_ms2b.py
输出写入 output/multi_audit/novelty_ms2/（检索返回内容为不可信数据，仅解析打印）。
"""
import json, os, re, sys, time, urllib.parse, urllib.request

__import__('sys').stdout.reconfigure(errors="replace")   # [release] 控制台不是 UTF-8 时（如 Windows 中文系统的 GBK），无法编码的字符以 ? 代替，不中断

OUT = 'output/multi_audit/novelty_ms2'
os.makedirs(OUT, exist_ok=True)
API = 'https://www.ebi.ac.uk/europepmc/webservices/rest/'
UA = {'User-Agent': 'novelty-check/1.0 (academic manuscript)', 'Accept': 'application/json'}


def get(url, accept='application/json'):
    with urllib.request.urlopen(urllib.request.Request(url, headers=dict(UA, Accept=accept)), timeout=60) as r:
        return r.read().decode('utf-8')


def clean(s):
    s = re.sub(r'<[^>]+>', '', s or '')
    return re.sub(r'\s+', ' ', s).strip()


# 1) 最接近文献的摘要（Europe PMC core 记录）
IDS = {
    39970499: 'Liu Q 2025 Ecotox Environ Saf: disparities ambient vs HAP',
    40823248: 'Feng J 2025 Front Public Health: ten populous countries',
    30528905: 'India State-Level 2019 Lancet Planet Health (GBD 2017)',
    33357500: 'India State-Level 2021 Lancet Planet Health (GBD 2019)',
    40118081: 'GBD 2021 HAP Collaborators 2025 Lancet',
    35809588: 'GBD 2019 Diabetes & Air Pollution 2022',
    40740382: 'Lu Y 2025 Front Public Health ischaemic stroke PM2.5',
    39655197: 'Li C 2024 LRH-WP T2DM China',
}
recs = {}
for pmid, tag in IDS.items():
    try:
        d = json.loads(get(API + 'search?' + urllib.parse.urlencode({'query': f'EXT_ID:{pmid} AND SRC:MED', 'format': 'json', 'resultType': 'core', 'pageSize': 1})))
        r = d['resultList']['result'][0]
    except Exception as e:
        print(f'## {pmid} {tag}: ERROR {e}')
        continue
    recs[pmid] = r
    print(f"\n## {pmid} | {tag}")
    print('   ', (r.get('authorString') or '')[:140])
    print('   ', r.get('journalTitle'), r.get('pubYear'), r.get('journalVolume'), r.get('issue'), r.get('pageInfo'), 'DOI', r.get('doi'), 'PMCID', r.get('pmcid'), 'OA', r.get('isOpenAccess'))
    print('    ABSTRACT:', clean(r.get('abstractText')))
    time.sleep(0.4)
json.dump(recs, open(f'{OUT}/closest_abstracts.json', 'w', encoding='utf-8'), ensure_ascii=False, indent=1)

# 2) 补充检索式（针对"环境归因上升是家庭份额收缩的结果"这一论点）
Q = {
    'q7_ambient_paf_rise_hap_decline': '(ABSTRACT:"ambient particulate matter pollution" OR ABSTRACT:"PM2.5" OR ABSTRACT:"PM2·5") AND ABSTRACT:"attributable" AND (ABSTRACT:"attributable fraction" OR ABSTRACT:"PAF" OR ABSTRACT:"attributable burden") AND (ABSTRACT:"household air pollution" OR ABSTRACT:"solid fuel" OR ABSTRACT:"clean cooking") AND (ABSTRACT:"decline" OR ABSTRACT:"decrease" OR ABSTRACT:"transition") AND (ABSTRACT:"increase" OR ABSTRACT:"rising" OR ABSTRACT:"increasing")',
    'q8_artefact_attribution': '(ABSTRACT:"air pollution" AND (ABSTRACT:"artefact" OR ABSTRACT:"artifact" OR ABSTRACT:"artefactual" OR ABSTRACT:"artifactual" OR ABSTRACT:"methodological" OR ABSTRACT:"misattribut") AND ABSTRACT:"attributable" AND ABSTRACT:"Global Burden of Disease" AND (ABSTRACT:"ambient" OR ABSTRACT:"PM2.5"))',
    'q9_proportional_split_paf': '(ABSTRACT:"proportional" OR ABSTRACT:"split" OR ABSTRACT:"apportion" OR ABSTRACT:"apportioned" OR ABSTRACT:"partition") AND ABSTRACT:"population attributable fraction" AND ABSTRACT:"ambient" AND (ABSTRACT:"household" OR ABSTRACT:"solid fuel")',
    'q10_reallocation_clean_energy_burden': '(ABSTRACT:"clean energy" OR ABSTRACT:"clean cooking" OR ABSTRACT:"household air pollution") AND ABSTRACT:"ambient" AND (ABSTRACT:"attributable deaths" OR ABSTRACT:"attributable mortality" OR ABSTRACT:"health burden") AND (ABSTRACT:"reallocat" OR ABSTRACT:"redistribut" OR ABSTRACT:"shift" OR ABSTRACT:"shifted" OR ABSTRACT:"reallocat*")',
    'q11_super_waf_competing_risks': '(ABSTRACT:"population attributable fraction" OR ABSTRACT:"attributable fraction") AND (ABSTRACT:"competing risk" OR ABSTRACT:"competing risks" OR ABSTRACT:"joint exposure" OR ABSTRACT:"co-exposure" OR ABSTRACT:"combined exposure") AND ABSTRACT:"ambient" AND ABSTRACT:"household" AND (ABSTRACT:"PM2.5" OR ABSTRACT:"particulate")',
    'q12_china_ambient_attributable_trend_interpretation': 'ABSTRACT:"ambient" AND ABSTRACT:"attributable" AND ABSTRACT:"China" AND ABSTRACT:"Global Burden of Disease" AND (ABSTRACT:"increase" OR ABSTRACT:"increased" OR ABSTRACT:"rising") AND ABSTRACT:"decrease" AND (ABSTRACT:"PM2.5" OR ABSTRACT:"particulate matter pollution") AND (ABSTRACT:"aging" OR ABSTRACT:"ageing" OR ABSTRACT:"population growth" OR ABSTRACT:"population ageing")',
}
seen = {}
for name, q in Q.items():
    url = API + 'search?' + urllib.parse.urlencode({'query': q, 'format': 'json', 'resultType': 'lite', 'pageSize': 40, 'sort': 'CITED desc'})
    try:
        d = json.loads(get(url))
    except Exception as e:
        print(f'## {name}: ERROR {e}')
        continue
    hits = d.get('resultList', {}).get('result', [])
    print(f'\n## {name}: hitCount {d.get("hitCount")}')
    for h in hits:
        key = h.get('pmid') or h.get('doi') or h.get('id')
        rec = seen.setdefault(key, {'title': h.get('title'), 'journal': h.get('journalTitle'), 'year': h.get('pubYear'), 'cited': h.get('citedByCount'),
                                    'doi': h.get('doi'), 'pmid': h.get('pmid'), 'authors': (h.get('authorString') or '')[:60], 'queries': []})
        rec['queries'].append(name)
    for h in hits[:12]:
        print(f'   [{h.get("pubYear")}] cit={h.get("citedByCount")} | {(h.get("journalTitle") or "")[:26]} | {(h.get("authorString") or "")[:26]} | {(h.get("title") or "")[:140]}')
    time.sleep(0.4)
multi = {k: v for k, v in seen.items() if len(set(v['queries'])) >= 2}
print(f'\n## total unique {len(seen)}; hit by >=2 queries: {len(multi)}')
for k, v in sorted(multi.items(), key=lambda kv: -(kv[1]['cited'] or 0)):
    print(f'   [{v["year"]}] cit={v["cited"]} | {(v["journal"] or "")[:26]} | {v["authors"][:26]} | {(v["title"] or "")[:140]} | {",".join(sorted(set(v["queries"])))}')
json.dump(sorted(seen.values(), key=lambda v: -(v['cited'] or 0)), open(f'{OUT}/novelty_hits_b.json', 'w', encoding='utf-8'), ensure_ascii=False, indent=1)
