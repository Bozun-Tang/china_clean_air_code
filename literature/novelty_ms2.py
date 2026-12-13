# [release] 与作者工作副本的差别：删去了脚本末尾取回一篇报告全文（用于核对一个成本口径）的一段，它不属于检索。检索部分不变。
# -*- coding: utf-8 -*-
"""第二篇查新检索（Europe PMC，可复现）。
用法（发布包根目录）: python -I -X utf8 literature/novelty_ms2.py
检索结果写入 output/multi_audit/novelty_ms2/（不可信数据，仅解析）。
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


QUERIES = {
    'q1_proportional_paf': '("proportional PAF" OR "proportional population attributable fraction" OR "proportionally split" OR "proportional split") AND "ambient" AND "household"',
    'q2_share_reallocation': '(ABSTRACT:"reallocation" OR ABSTRACT:"redistribution" OR ABSTRACT:"reallocated" OR ABSTRACT:"redistributed" OR ABSTRACT:"share of") AND ABSTRACT:"ambient" AND ABSTRACT:"household" AND ABSTRACT:"attributable" AND (ABSTRACT:"PM2.5" OR ABSTRACT:"PM2·5" OR ABSTRACT:"particulate matter")',
    'q3_china_ageing_attribution': 'ABSTRACT:"ambient" AND ABSTRACT:"attributable" AND ABSTRACT:"Global Burden of Disease" AND ABSTRACT:"China" AND (ABSTRACT:"aging" OR ABSTRACT:"ageing") AND (ABSTRACT:"PM2.5" OR ABSTRACT:"particulate") AND FIRST_PDATE:[2018 TO 2026]',
    'q4_joint_ambient_household_gbd': 'ABSTRACT:"ambient" AND ABSTRACT:"household air pollution" AND ABSTRACT:"jointly" AND ABSTRACT:"attributable" AND (ABSTRACT:"solid fuel" OR ABSTRACT:"clean cooking")',
    'q5_transition_attributed_burden': '(TITLE:"household air pollution" OR TITLE:"solid fuel") AND (TITLE:"ambient" OR TITLE:"air pollution") AND (TITLE:"burden" OR TITLE:"attributable" OR TITLE:"transition") AND ABSTRACT:"Global Burden of Disease" AND FIRST_PDATE:[2017 TO 2026]',
    'q6_overstatement_artefact': 'ABSTRACT:"ambient particulate matter pollution" AND ABSTRACT:"household air pollution" AND ABSTRACT:"GBD" AND (ABSTRACT:"overestimat" OR ABSTRACT:"underestimat" OR ABSTRACT:"misinterpret" OR ABSTRACT:"interpretation" OR ABSTRACT:"caveat") AND FIRST_PDATE:[2017 TO 2026]',
}
seen = {}
for name, q in QUERIES.items():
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
    for h in hits[:15]:
        print(f'   [{h.get("pubYear")}] cit={h.get("citedByCount")} | {(h.get("journalTitle") or "")[:28]} | {(h.get("authorString") or "")[:28]} | {(h.get("title") or "")[:150]}')
    time.sleep(0.4)

# 只被一条检索命中的条目多为噪声；重点看被 ≥2 条检索同时命中的
multi = {k: v for k, v in seen.items() if len(set(v['queries'])) >= 2}
print(f'\n## total unique {len(seen)}; hit by >=2 queries: {len(multi)}')
for k, v in sorted(multi.items(), key=lambda kv: -(kv[1]['cited'] or 0)):
    print(f'   [{v["year"]}] cit={v["cited"]} | {(v["journal"] or "")[:28]} | {v["authors"][:26]} | {(v["title"] or "")[:150]} | {",".join(sorted(set(v["queries"])))}')
json.dump(sorted(seen.values(), key=lambda v: -(v['cited'] or 0)), open(f'{OUT}/novelty_hits.json', 'w', encoding='utf-8'), ensure_ascii=False, indent=1)
