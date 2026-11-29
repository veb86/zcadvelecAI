"""Проверка суперлиний и кругов в DXF, выгруженном после e2e_check.mjs (#1482).

python -I verify_dxf.py <draw.dxf> [out.svg]
С вторым аргументом рисует найденные суперлинии и круги в SVG (для отчёта).
Без сторонних библиотек: читает пары «код группы / значение» секции ENTITIES.
Суперлиния сохраняется как LINE с XDATA `_UPGRADE=10` и переменными
`extdrVariables` (строки 1000 вида `#...=имя|тип|значение|...`).
"""
import sys

UPGRADE_SUPERLINE = '_UPGRADE=10'
EXPECTED_NAMES = {
    'ЩР1-Гр1': 2, 'Гр2': 1, 'Гр3': 1, '??': 1, '???': 1, 'Гр9': 2,
}
EXPECTED_CIRCLES = [  # x, y, радиус, цвет (None - не проверяется)
    (10000, 0, 500, None), (12050, 0, 50, None), (14000, 0, 150, '3'),
    (16000, 0, 200, None),
]


def decode_line(raw, codepage):
    """Строка файла: XDATA ZCAD пишет в UTF-8, часть таблиц - в кодовой
    странице чертежа ($DWGCODEPAGE, например ANSI_1251)."""
    try:
        return raw.decode('utf-8')
    except UnicodeDecodeError:
        return raw.decode(codepage, errors='replace')


def read_pairs(path):
    """Пары (код, значение) файла DXF."""
    with open(path, 'rb') as stream:
        raw_lines = stream.read().splitlines()
    codepage = 'cp1251'
    for index, raw in enumerate(raw_lines[:-2]):
        if raw.strip() == b'$DWGCODEPAGE':
            name = raw_lines[index + 2].strip().decode('ascii', errors='replace')
            codepage = 'cp' + name.rsplit('_', 1)[-1] if name.startswith('ANSI_') else codepage
            break
    lines = [decode_line(raw, codepage) for raw in raw_lines]
    return [(lines[i].strip(), lines[i + 1]) for i in range(0, len(lines) - 1, 2)]


def entities(pairs):
    """Примитивы секции ENTITIES: тип, группы и XDATA."""
    start = pairs.index(('2', 'ENTITIES'))
    end = pairs.index(('0', 'ENDSEC'), start)
    result, current = [], None
    for code, value in pairs[start + 1:end]:
        if code == '0':
            current = {'type': value, 'groups': {}, 'xdata': [], 'vars': {}}
            result.append(current)
        elif current is not None:
            add_pair(current, code, value)
    return result


def add_pair(entity, code, value):
    """Разбор одной пары примитива."""
    if code == '1000':
        entity['xdata'].append(value)
        if value.startswith('#') and '=' in value:
            parts = value.split('=', 1)[1].split('|', 3)
            if len(parts) >= 3:
                entity['vars'][parts[0]] = (parts[1], parts[2])
    else:
        entity['groups'].setdefault(code, value)


def num(entity, code):
    """Число группы или 0."""
    return float(entity['groups'].get(code, '0'))


def check_superlines(lines):
    """Проверки суперлиний; возвращает список ошибок."""
    errors = []
    names = {}
    for line in lines:
        name = line['vars'].get('NMO_Name', ('', ''))[1]
        names[name] = names.get(name, 0) + 1
    if names != EXPECTED_NAMES:
        errors.append(f'superline names {names}')
    tray = [l for l in lines if l['vars'].get('NMO_Name', ('', ''))[1] == 'ЩР1-Гр1']
    segments = sorted((num(l, '10'), num(l, '20'), num(l, '11'), num(l, '21')) for l in tray)
    if segments != [(0, 0, 6000, 0), (6000, 0, 6000, 4000)]:
        errors.append(f'tray segments {segments}')
    for line in tray:
        if line['vars'].get('CABLE_MountingMethod', ('', ''))[1] != 'open~inMetalTray':
            errors.append(f'tray method {line["vars"].get("CABLE_MountingMethod")}')
        if line['vars'].get('CABLE_VSLMarking', ('', ''))[1] != 'ВВГнг 3x2.5':
            errors.append(f'tray marking {line["vars"].get("CABLE_VSLMarking")}')
        if line['groups'].get('6', '').lower() != 'cablotok':
            errors.append(f'tray linetype {line["groups"].get("6")}')
    for line in lines:
        if line['vars'].get('NMO_Name', ('', ''))[1] == 'Гр3' and line['groups'].get('62') != '1':
            errors.append(f'Гр3 color {line["groups"].get("62")}')
    return errors


def check_circles(circles):
    """Проверки кругов; возвращает список ошибок."""
    errors = []
    found = sorted((num(c, '10'), num(c, '20'), num(c, '40'), c['groups'].get('62'))
                   for c in circles)
    if len(found) != len(EXPECTED_CIRCLES):
        return [f'circles {found}']
    for actual, expected in zip(found, sorted(EXPECTED_CIRCLES, key=lambda c: c[:3])):
        if any(abs(a - e) > 1e-6 for a, e in zip(actual[:3], expected[:3])):
            errors.append(f'circle {actual} != {expected}')
        if expected[3] is not None and actual[3] != expected[3]:
            errors.append(f'circle color {actual} != {expected}')
    return errors


ACI_COLORS = {'1': 'red', '3': 'green'}


def write_svg(path, lines, circles):
    """Суперлинии (с NMO_Name) и круги из DXF в SVG; ось Y вверх."""
    shapes = []
    for line in lines:
        x1, y1, x2, y2 = (num(line, c) for c in ('10', '20', '11', '21'))
        color = ACI_COLORS.get(line['groups'].get('62'), 'black')
        dash = ' stroke-dasharray="300 150"' if line['groups'].get('6', '').lower() == 'cablotok' else ''
        shapes.append(f'<line x1="{x1}" y1="{-y1}" x2="{x2}" y2="{-y2}" stroke="{color}"'
                      f' stroke-width="60"{dash}/>')
        name = line['vars'].get('NMO_Name', ('', ''))[1]
        shapes.append(f'<text x="{(x1 + x2) / 2}" y="{-(y1 + y2) / 2 - 150}" font-size="400"'
                      f' text-anchor="middle">{name}</text>')
    for circle in circles:
        x, y, r = (num(circle, c) for c in ('10', '20', '40'))
        color = ACI_COLORS.get(circle['groups'].get('62'), 'black')
        shapes.append(f'<circle cx="{x}" cy="{-y}" r="{r}" fill="none" stroke="{color}"'
                      f' stroke-width="60"/>')
    with open(path, 'w', encoding='utf-8') as stream:
        stream.write('<svg xmlns="http://www.w3.org/2000/svg" viewBox="-1000 -11000 23500 12000"'
                     ' width="940" height="480">\n<rect x="-1000" y="-11000" width="23500"'
                     ' height="12000" fill="white"/>\n' + '\n'.join(shapes) + '\n</svg>\n')


def main():
    """Точка входа: печать сводки и код завершения."""
    items = entities(read_pairs(sys.argv[1]))
    lines = [e for e in items if e['type'] == 'LINE' and UPGRADE_SUPERLINE in e['xdata']]
    circles = [e for e in items if e['type'] == 'CIRCLE']
    for entity in lines + circles:
        groups = entity['groups']
        print(entity['type'], 'layer', groups.get('8'), 'linetype', groups.get('6'),
              'color', groups.get('62'), [groups.get(c) for c in ('10', '20', '11', '21', '40')
                                          if c in groups], entity['vars'])
    errors = check_superlines(lines) + check_circles(circles)
    if len(sys.argv) > 2:
        write_svg(sys.argv[2], lines, circles)
    for error in errors:
        print('FAIL', error)
    print('PASS DXF superlines and circles' if not errors else 'FAIL DXF')
    return 1 if errors else 0


if __name__ == '__main__':
    sys.exit(main())
