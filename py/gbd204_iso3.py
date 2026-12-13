# -*- coding: utf-8 -*-
"""gbd204_iso3.py —— GBD 的 204 个国家/地区（层级表 level 3）与世行经济体代码（ISO3）的对应表。

R/89_rank_pop50m.R 用它把世行人口（py/fetch_worldbank.py --pop）接到 GBD 地点上，以限定“2023 年人口 5000 万及以上的国家”。

做法：名称完全一致（不分大小写）的自动对应；其余 28 个写在下面的 MANUAL 里（逐个核对过名称）；
GBD 的 level-3 清单里有 4 个地点不在世行的经济体清单里（NOT_WB），没有世行人口数，进不了按人口分的组（附录 2 如实列出）。

完整性检查（写盘前）：① 204 行；② 世行 2023 年人口 2500 万及以上的经济体都必须对应到某个 GBD 地点——
这样 5000 万的分组不会因为漏配而出错。

用法（项目根目录）: python -I -X utf8 py/gbd204_iso3.py
输出: data_meta/gbd204_iso3_worldbank.csv（location_id, location_name, iso3；iso3 留空 = 不在世行清单里）
"""
import csv, json, os, sys

L3 = 'data_meta/gbd2021_location_hierarchy_level3.csv'
POP = 'data_processed/wb_population_2023.csv'
OUT = 'data_meta/gbd204_iso3_worldbank.csv'
MIN_CHECK = 25_000_000
MANUAL = {   # GBD location_id -> 世行 ISO3（GBD 名称 -> 世行名称）
    37: 'KGZ',    # Kyrgyzstan -> Kyrgyz Republic
    54: 'SVK',    # Slovakia -> Slovak Republic
    61: 'MDA',    # Republic of Moldova -> Moldova
    68: 'KOR',    # Republic of Korea -> Korea, Rep.
    102: 'USA',   # United States of America -> United States
    121: 'BOL',   # Bolivia (Plurinational State of) -> Bolivia
    106: 'BHS',   # Bahamas -> Bahamas, The
    385: 'PRI',   # Puerto Rico -> Puerto Rico (US)
    393: 'KNA',   # Saint Kitts and Nevis -> St. Kitts and Nevis
    116: 'LCA',   # Saint Lucia -> St. Lucia
    117: 'VCT',   # Saint Vincent and the Grenadines -> St. Vincent and the Grenadines
    422: 'VIR',   # United States Virgin Islands -> Virgin Islands (U.S.)
    133: 'VEN',   # Venezuela (Bolivarian Republic of) -> Venezuela, RB
    141: 'EGY',   # Egypt -> Egypt, Arab Rep.
    142: 'IRN',   # Iran (Islamic Republic of) -> Iran, Islamic Rep.
    149: 'PSE',   # Palestine -> West Bank and Gaza
    155: 'TUR',   # Türkiye -> Turkiye
    157: 'YEM',   # Yemen -> Yemen, Rep.
    7: 'PRK',     # Democratic People's Republic of Korea -> Korea, Dem. People's Rep.
    25: 'FSM',    # Micronesia (Federated States of) -> Micronesia, Fed. Sts.
    369: 'NRU',   # Nauru
    12: 'LAO',    # Lao People's Democratic Republic -> Lao PDR
    170: 'COG',   # Congo -> Congo, Rep.
    171: 'COD',   # Democratic Republic of the Congo -> Congo, Dem. Rep.
    187: 'SOM',   # Somalia -> Somalia, Fed. Rep.
    189: 'TZA',   # United Republic of Tanzania -> Tanzania
    206: 'GMB',   # Gambia -> Gambia, The
    205: 'CIV',   # Côte d'Ivoire -> Cote d'Ivoire
}
NOT_WB = {8: 'Taiwan (Province of China)', 320: 'Cook Islands', 374: 'Niue', 413: 'Tokelau'}


def main():
    h = list(csv.DictReader(open(L3, encoding='utf-8-sig')))
    eco = {c['id']: c for c in json.load(open('data_raw/wb_population/country_list.json', encoding='utf-8'))[1]}
    by_name = {c['name'].lower(): k for k, c in eco.items()}
    pop = {r['iso3']: int(r['population']) for r in csv.DictReader(open(POP, encoding='utf-8'))}
    rows, used = [], set()
    for r in h:
        lid = int(r['location_id'])
        iso = MANUAL.get(lid) or (None if lid in NOT_WB else by_name.get(r['location_name'].lower()))
        if iso:
            assert iso in eco and iso in pop, (lid, iso)
            used.add(iso)
        rows.append((lid, r['location_name'], iso or ''))
    assert len(rows) == 204 and len(MANUAL) + len(NOT_WB) <= 204
    missing = sorted((k, eco[k]['name'], pop[k]) for k in pop if k not in used and pop[k] >= MIN_CHECK)
    assert not missing, f'世行人口 >= {MIN_CHECK:,} 的经济体没有对应到 GBD 地点: {missing}'
    with open(OUT, 'w', encoding='utf-8', newline='') as f:
        f.write('location_id,location_name,iso3\n')
        for row in rows:
            f.write(','.join(str(x) for x in row) + '\n')
    n_auto = sum(1 for row in rows if row[2] and row[0] not in MANUAL)
    print(f'wrote {OUT} | {len(rows)} GBD locations | automatic {n_auto} | manual {len(MANUAL)} | not in World Bank list {len(NOT_WB)}: '
          + ', '.join(NOT_WB.values()))


if __name__ == '__main__':
    sys.stdout.reconfigure(encoding='utf-8')
    main()
