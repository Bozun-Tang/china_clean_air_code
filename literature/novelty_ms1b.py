# [release] 与作者工作副本的差别：删去了脚本末尾下载 GBD 2023 capstone 论文附件的一段（IHME 数据，不随包分发），以及一处读入后未使用的变量。检索部分不变。
# -*- coding: utf-8 -*-
"""主稿查新（续）：细读最接近文献的摘要（Europe PMC core 记录）。
用法（发布包根目录）: python -I -X utf8 literature/novelty_ms1b.py
"""
import json, os, re, sys, time, urllib.parse, urllib.request

__import__('sys').stdout.reconfigure(errors="replace")   # [release] 控制台不是 UTF-8 时（如 Windows 中文系统的 GBK），无法编码的字符以 ? 代替，不中断

OUT = 'output/multi_audit/novelty_ms1'
os.makedirs(OUT, exist_ok=True)
API = 'https://www.ebi.ac.uk/europepmc/webservices/rest/'
UA = {'User-Agent': 'novelty-check/1.0 (academic manuscript)'}


def get(url, accept='application/json', tries=4):
    last = None
    for k in range(tries):
        try:
            with urllib.request.urlopen(urllib.request.Request(url, headers=dict(UA, Accept=accept)), timeout=180) as r:
                return r.read()
        except Exception as e:
            last = e
            print('retry', k, e, flush=True)
            time.sleep(4)
    raise last


def clean(s):
    return re.sub(r'\s+', ' ', re.sub(r'<[^>]+>', '', s or '')).strip()


keys = sys.argv[1:] or [
    'Estimating the benefits of China',                                  # Sager 2026 PLoS One（工作论文的期刊版）
    'Infant and Adult Mortality Burden Attributable to Fine Particulate Matter in China from 2013 to 2023',
    'Drivers of reduction in PM',                                        # Zhang 2026 Environ Pollut
    'Divergent trends and regional disparities in PM',                   # Tang 2025 Front Public Health
    'Health Risk of Fine Particulate Matter Across China with a Pollutant-Specific Index',
    'Accounting for the Health Benefits of Air Pollution Regulations in China',
    'Tracking PM',                                                       # Xiao 2022 EST
    'Stronger policy required to substantially reduce deaths',           # Yue 2020 Nat Commun
    'Role of climate goals and clean-air policies on reducing future air pollution deaths in China',
    'mismatch between PM',                                               # Lu 2025 Environ Int Sichuan
    'health benefits by attaining the new WHO air quality guideline',    # Yang 2022（已在稿内，复核）
    'New WHO global air quality guidelines help prevent',                # Xue 2022（已在稿内，复核）
    'Addressing global mortality from ambient',                         # Apte 2015（已在稿内）
    'Avoided mortality by particulate air pollution control measures',  # Georgoulias 2025（已在稿内）
    'Guidelines for accurate and transparent health estimates reporting',  # GATHER
    '2025 China report of the Lancet Countdown',                        # Cai 2025（已在稿内）
]
recs = {}
for k in keys:
    q = 'TITLE:"' + k.replace('"', '') + '"'
    url = API + 'search?' + urllib.parse.urlencode({'query': q, 'format': 'json', 'resultType': 'core', 'pageSize': 3})
    try:
        d = json.loads(get(url))
    except Exception as e:
        print(f'## {k}: ERROR {e}')
        continue
    res = d.get('resultList', {}).get('result', [])
    print(f"\n## {k}: hitCount {d.get('hitCount')}")
    for r in res[:2]:
        pm = r.get('pmid')
        recs[pm or r.get('doi')] = r
        print('   ', (r.get('authorString') or '')[:150])
        print('   ', r.get('journalTitle'), r.get('pubYear'), 'vol', r.get('journalVolume'), 'iss', r.get('issue'), 'pp', r.get('pageInfo'), '| DOI', r.get('doi'), '| PMID', pm, '| PMCID', r.get('pmcid'))
        print('    ABSTRACT:', clean(r.get('abstractText'))[:2600])
    time.sleep(0.4)
json.dump(recs, open(f'{OUT}/closest_abstracts_ms1.json', 'w', encoding='utf-8'), ensure_ascii=False, indent=1)
