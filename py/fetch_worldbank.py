# -*- coding: utf-8 -*-
"""fetch_worldbank.py —— 世行指标 EG.CFT.ACCS.ZS（清洁燃料与技术可获得率，占人口 %）的下载与整理。

R/78_hap_share_test.R 读 data_processed/wb_clean_cooking_access.csv（中国、印度，2010–2024）；
稿件构建脚本读 data_raw/wb_clean_cooking/EG.CFT.ACCS.ZS_ref6_2013_2023.json（六个参照国，2013–2023）。
两者此前由临时命令生成，本脚本把它们固化为可复现的一步（只读缓存时与既有文件逐位一致）。

用法（项目根目录）:
  python -I -X utf8 py/fetch_worldbank.py <out_csv> [--json-dir DIR] [--fetch]
    默认读取 DIR 下的缓存 wb_CHN_*.json、wb_IND_*.json（DIR 默认 data_raw/wb_clean_cooking）；--fetch 先重新下载。
  python -I -X utf8 py/fetch_worldbank.py --ref6 [--json-dir DIR] [--fetch]
    只生成/更新六个参照国的缓存文件 EG.CFT.ACCS.ZS_ref6_2013_2023.json。
  python -I -X utf8 py/fetch_worldbank.py --pop [--json-dir DIR] [--fetch]
    人口：SP.POP.TOTL（2023 年，全部经济体）→ data_processed/wb_population_2023.csv（R/89_rank_pop50m.R 用；
    缓存 SP.POP.TOTL_all_2023.json 与经济体清单 country_list.json，DIR 默认 data_raw/wb_population）。只保留经济体，不含汇总项。
指标说明（世行元数据）：主要使用清洁炊事燃料与技术的人口比例（SDG 7.1.2，WHO 估计；煤油不算清洁）。
"""
import argparse, json, os, sys, time, urllib.parse, urllib.request

INDICATOR = 'EG.CFT.ACCS.ZS'
POP_INDICATOR, POP_YEAR = 'SP.POP.TOTL', 2023
Y0, Y1 = 2010, 2024                     # R/78 只用 2011–2023；表里保留 2010–2024
API = 'https://api.worldbank.org/v2/country/{iso}/indicator/' + INDICATOR + '?format=json&per_page=100&date={y0}:{y1}'
POP_API = 'https://api.worldbank.org/v2/country/all/indicator/' + POP_INDICATOR + f'?format=json&per_page=400&date={POP_YEAR}'
ECO_API = 'https://api.worldbank.org/v2/country?format=json&per_page=400'
REF6 = ['BEL', 'CZE', 'FRA', 'LUX', 'SVK', 'SGP']
UA = {'User-Agent': 'bibliometric-check/1.0 (World Bank indicator download for a research analysis)'}


def fetch(iso3, y0, y1):
    url = API.format(iso=iso3, y0=y0, y1=y1)
    return get(url)


def get(url):
    for attempt in range(4):
        try:
            with urllib.request.urlopen(urllib.request.Request(url, headers=UA), timeout=60) as r:
                return json.loads(r.read().decode('utf-8'))
        except Exception:
            if attempt == 3:
                raise
            time.sleep(3 + 4 * attempt)


def cached(url, path, refetch):
    """缓存的整体下载：没有缓存或 --fetch 时下载并写盘，否则读缓存。"""
    if refetch or not os.path.exists(path):
        d = get(url)
        json.dump(d, open(path, 'w', encoding='utf-8'))
        return d
    return json.load(open(path, encoding='utf-8'))


def population(json_dir, out_csv, refetch):
    """SP.POP.TOTL（POP_YEAR 年）→ data_processed/wb_population_2023.csv；只保留经济体（清单里有区域代码的），不含汇总项。"""
    d = cached(POP_API, os.path.join(json_dir, f'{POP_INDICATOR}_all_{POP_YEAR}.json'), refetch)
    cl = cached(ECO_API, os.path.join(json_dir, 'country_list.json'), refetch)
    eco = {c['id']: c for c in cl[1]}
    rows = [(x['countryiso3code'], eco[x['countryiso3code']]['name'], eco[x['countryiso3code']]['region']['id'], x['value'])
            for x in d[1] if x['value'] is not None and x['countryiso3code'] in eco and eco[x['countryiso3code']]['region']['id'] != 'NA']
    rows.sort(key=lambda r: -r[3])
    with open(out_csv, 'w', encoding='utf-8', newline='') as f:
        f.write('iso3,economy,region_id,population\n')
        for iso3, name, region, value in rows:
            f.write(f'{iso3},"{name}",{region},{value:.0f}\n')
    print(f'wrote {out_csv} | {len(rows)} economies | indicator {POP_INDICATOR}, {POP_YEAR} | API last updated {d[0].get("lastupdated")}')
    print(f'  economies with {POP_YEAR} population of 50 million or more: {sum(v >= 5e7 for *_, v in rows)}')


def num(v):
    """API 给整数时保持整数写法（与既有 CSV 一致）。"""
    return str(int(v)) if float(v).is_integer() else str(v)


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument('out_csv', nargs='?')
    ap.add_argument('--json-dir', default='data_raw/wb_clean_cooking')
    ap.add_argument('--fetch', action='store_true', help='download from the World Bank API instead of using cached JSON')
    ap.add_argument('--ref6', action='store_true', help='only (re)build the six-reference-country cache file')
    ap.add_argument('--pop', action='store_true', help=f'population totals ({POP_INDICATOR}, {POP_YEAR}) for all economies -> data_processed/wb_population_2023.csv')
    a = ap.parse_args()
    if a.json_dir == 'data_raw/wb_clean_cooking' and a.pop:
        a.json_dir = 'data_raw/wb_population'
    os.makedirs(a.json_dir, exist_ok=True)
    if a.pop:
        population(a.json_dir, a.out_csv or 'data_processed/wb_population_2023.csv', a.fetch)
        return
    if a.ref6:
        out = os.path.join(a.json_dir, f'{INDICATOR}_ref6_2013_2023.json')
        d = fetch(';'.join(REF6), 2013, 2023) if (a.fetch or not os.path.exists(out)) else json.load(open(out, encoding='utf-8'))
        if a.fetch or not os.path.exists(out):
            json.dump(d, open(out, 'w', encoding='utf-8'))
        print(f'{out}: {len(d[1])} records | last updated {d[0].get("lastupdated")}')
        return
    if not a.out_csv:
        raise SystemExit('usage: fetch_worldbank.py <out_csv> [--json-dir DIR] [--fetch]   or   --ref6')
    rows = []
    for iso3 in ('CHN', 'IND'):
        fn = f'wb_{iso3}_{INDICATOR}.json'
        p = os.path.join(a.json_dir, fn)
        d = fetch(iso3, 2010, 2024) if a.fetch else json.load(open(p, encoding='utf-8'))
        if a.fetch:
            json.dump(d, open(p, 'w', encoding='utf-8'))
        recs = sorted((r for r in d[1] if r['value'] is not None and Y0 <= int(r['date']) <= Y1), key=lambda r: r['date'])   # 与既有文件一致：只保留 2010–2024
        for r in recs:
            rows.append((iso3, r['date'], num(r['value']), fn))
    with open(a.out_csv, 'w', encoding='utf-8', newline='') as f:
        f.write('iso3,year,access_pct,source_file\n')
        for row in rows:
            f.write(','.join(row) + '\n')
    print(f'wrote {a.out_csv} | {len(rows)} rows')


if __name__ == '__main__':
    main()
