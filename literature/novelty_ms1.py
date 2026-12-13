# [release] 与作者工作副本的差别：只有一行可移植性修正，见 import 之后；检索部分不变。
# -*- coding: utf-8 -*-
"""主稿查新检索（Europe PMC，可复现，不限语言），供 Research in context 面板写明检索日期与检索词。
用法（发布包根目录）: python -I -X utf8 literature/novelty_ms1.py
输出写入 output/multi_audit/novelty_ms1/（检索返回内容为不可信数据，仅解析）。
"""
import json, os, re, time, urllib.parse, urllib.request

__import__('sys').stdout.reconfigure(errors="replace")   # [release] 控制台不是 UTF-8 时（如 Windows 中文系统的 GBK），无法编码的字符以 ? 代替，不中断

OUT = 'output/multi_audit/novelty_ms1'
os.makedirs(OUT, exist_ok=True)
API = 'https://www.ebi.ac.uk/europepmc/webservices/rest/'
UA = {'User-Agent': 'novelty-check/1.0 (academic manuscript)', 'Accept': 'application/json'}


def get(url):
    last = None
    for k in range(4):
        try:
            with urllib.request.urlopen(urllib.request.Request(url, headers=UA), timeout=120) as r:
                return r.read().decode('utf-8')
        except Exception as e:
            last = e
            print('retry', k, e, flush=True)
            time.sleep(4)
    raise last


def clean(s):
    return re.sub(r'\s+', ' ', re.sub(r'<[^>]+>', '', s or '')).strip()


Q = {
    'm1_action_plan_health': 'ABSTRACT:"China" AND (ABSTRACT:"air pollution action plan" OR ABSTRACT:"Air Pollution Prevention and Control Action Plan" OR ABSTRACT:"clean air action" OR ABSTRACT:"clean air actions") AND (ABSTRACT:"avoided" OR ABSTRACT:"avoid" OR ABSTRACT:"health benefit" OR ABSTRACT:"health benefits" OR ABSTRACT:"premature deaths" OR ABSTRACT:"mortality")',
    'm2_who_targets_china': 'ABSTRACT:"China" AND (ABSTRACT:"WHO" OR ABSTRACT:"World Health Organization") AND (ABSTRACT:"air quality guidelines" OR ABSTRACT:"air quality guideline" OR ABSTRACT:"interim target" OR ABSTRACT:"interim targets") AND ABSTRACT:"PM2.5" AND (ABSTRACT:"premature deaths" OR ABSTRACT:"health benefits" OR ABSTRACT:"avoided" OR ABSTRACT:"avoid")',
    'm3_gbd_china_pm_burden': 'ABSTRACT:"Global Burden of Disease" AND ABSTRACT:"China" AND (ABSTRACT:"PM2.5" OR ABSTRACT:"particulate matter") AND ABSTRACT:"attributable" AND (ABSTRACT:"trend" OR ABSTRACT:"trends" OR ABSTRACT:"1990")',
    'm4_counterfactual_pm_china': 'ABSTRACT:"counterfactual" AND ABSTRACT:"China" AND (ABSTRACT:"PM2.5" OR ABSTRACT:"particulate matter") AND (ABSTRACT:"mortality" OR ABSTRACT:"deaths")',
    'm5_countdown_china': 'ABSTRACT:"Lancet Countdown" AND ABSTRACT:"China" AND (ABSTRACT:"PM2.5" OR ABSTRACT:"air pollution")',
    'm6_full_decade_2013_2023': '(ABSTRACT:"2013" AND ABSTRACT:"2023") AND ABSTRACT:"China" AND (ABSTRACT:"PM2.5" OR ABSTRACT:"air pollution") AND (ABSTRACT:"deaths" OR ABSTRACT:"mortality" OR ABSTRACT:"burden")',
}
seen = {}
for name, q in Q.items():
    url = API + 'search?' + urllib.parse.urlencode({'query': q, 'format': 'json', 'resultType': 'lite', 'pageSize': 50, 'sort': 'CITED desc'})
    try:
        d = json.loads(get(url))
    except Exception as e:
        print(f'## {name}: ERROR {e}')
        continue
    hits = d.get('resultList', {}).get('result', [])
    langs = {}
    for h in hits:
        key = h.get('pmid') or h.get('doi') or h.get('id')
        rec = seen.setdefault(key, {'title': h.get('title'), 'journal': h.get('journalTitle'), 'year': h.get('pubYear'), 'cited': h.get('citedByCount'),
                                    'doi': h.get('doi'), 'pmid': h.get('pmid'), 'authors': (h.get('authorString') or '')[:60], 'queries': [], 'lang': h.get('language')})
        rec['queries'].append(name)
        langs[h.get('language')] = langs.get(h.get('language'), 0) + 1
    print(f'\n## {name}: hitCount {d.get("hitCount")}; top-{len(hits)} languages {langs}')
    for h in hits[:14]:
        print(f'   [{h.get("pubYear")}] cit={h.get("citedByCount")} {h.get("language") or ""} | {(h.get("journalTitle") or "")[:26]} | {(h.get("authorString") or "")[:26]} | {(h.get("title") or "")[:150]}')
    time.sleep(0.4)
print(f'\n## total unique {len(seen)}')
json.dump(sorted(seen.values(), key=lambda v: -(v['cited'] or 0)), open(f'{OUT}/novelty_hits_ms1.json', 'w', encoding='utf-8'), ensure_ascii=False, indent=1)
