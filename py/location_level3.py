# -*- coding: utf-8 -*-
"""location_level3.py —— 从 GHDx《GBD 2021 location hierarchy》XLSX 提取 GBD 的 204 个国家级单位（level 3）清单。

输入文件由 IHME 发布；其工作表用的是过渡期命名空间（purl.oclc.org/ooxml），openpyxl 读不出工作表，
所以只用标准库直接解析 xl/worksheets/sheet1.xml 与 xl/sharedStrings.xml。
输出列与项目既有的 data_meta/gbd2021_location_hierarchy_level3.csv 一致：location_id, location_name, level, parent_id。
给了第三个参数时，另写一份含全部层级（818 个地点）的同结构清单，供清点暴露档案里的地点用（R/85_archive_location_census.R）。
用法（项目根目录）: python -I -X utf8 py/location_level3.py <hierarchy.XLSX> <level3_csv> [all_levels_csv]
"""
import csv, re, sys, zipfile
import xml.etree.ElementTree as ET

M = '{http://purl.oclc.org/ooxml/spreadsheetml/main}'


def read_rows(z):
    shared = [''.join(t.text or '' for t in si.iter(M + 't')) for si in ET.fromstring(z.read('xl/sharedStrings.xml'))]
    rows = []
    for row in ET.fromstring(z.read('xl/worksheets/sheet1.xml')).iter(M + 'row'):
        cells = {}
        for c in row:
            v = c.find(M + 'v')
            if v is not None:
                cells[re.match(r'[A-Z]+', c.get('r')).group(0)] = shared[int(v.text)] if c.get('t') == 's' else v.text
        rows.append(cells)
    return rows


def col_index(name):
    """列字母 -> 0 起的列号（A=0）。"""
    n = 0
    for ch in name:
        n = n * 26 + (ord(ch) - 64)
    return n - 1


def write_csv(path, recs):
    with open(path, 'w', encoding='utf-8', newline='') as f:
        w = csv.writer(f, lineterminator='\r\n')                   # 与既有文件一致（R 的 fwrite 在 Windows 上的换行）
        w.writerow(['location_id', 'location_name', 'level', 'parent_id'])
        w.writerows(recs)
    print(f'wrote {len(recs)} rows -> {path}')


def main(xlsx, out_csv, all_csv=None):
    z = zipfile.ZipFile(xlsx)
    rows = read_rows(z)
    header = {re.sub(r'\s+', ' ', v).strip().lower(): col_index(k) for k, v in rows[0].items()}
    need = ['location id', 'location name', 'level', 'parent id']
    missing = [h for h in need if h not in header]
    if missing:
        raise SystemExit(f'columns not found in {xlsx}: {missing}; header = {sorted(header)}')
    recs = []                                                   # 保持工作表原顺序（按上级区域分组），与项目既有文件一致
    for r in rows[1:]:
        vals = [r.get(k, '') for k in sorted(r, key=col_index)]
        if vals[header['location id']].strip():
            recs.append((int(vals[header['location id']]), vals[header['location name']], int(vals[header['level']]), int(vals[header['parent id']])))
    print(f'header: {sorted(header)} | data rows: {len(rows) - 1} | locations: {len(recs)}')
    write_csv(out_csv, [x for x in recs if x[2] == 3])
    if all_csv:
        write_csv(all_csv, recs)


if __name__ == '__main__':
    if len(sys.argv) < 3:
        raise SystemExit('usage: python -I -X utf8 py/location_level3.py <hierarchy.XLSX> <level3_csv> [all_levels_csv]')
    main(*sys.argv[1:4])
