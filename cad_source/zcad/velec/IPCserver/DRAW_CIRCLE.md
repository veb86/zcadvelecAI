# DRAW_CIRCLE — черчение круга

Команда HTTP-сервера ZCAD (issue #1482). Чертит круг (`GDBObjCircle`)
**так же, как интерактивная команда `Circle`** с операндами `CR`, `CD`,
`2P`, `3P`, но точки и размеры передаются в запросе, а не указываются
мышью. Пара к ней — [DRAW_SUPERLINE](DRAW_SUPERLINE.md).

Старая команда `CIRCLE` (`[x, y, radius]`, ответ `"Circle created"`)
не изменена; `DRAW_CIRCLE` отличается режимами, проверкой аргументов,
слоем/цветом/типом линии, пакетным режимом и подробным JSON-ответом.

## Как работает Circle

`Circle` (`cad_source/zcad/commands/uzccommand_circle.pas`,
манипулятор `InteractiveSmartCircleManipulator`):

| Операнд | Точки | Круг |
|---------|-------|------|
| `CR` (по умолчанию) | центр, точка на окружности | радиус = расстояние |
| `CD` | центр, точка | радиус = расстояние / 2 (задан диаметр) |
| `2P` | две точки | концы диаметра: центр — середина, радиус — половина расстояния |
| `3P` | три точки | окружность через три точки в плоскости XY |

Свойства круга — из текущего чертежа (`zcSetEntPropFromCurrentDrawingProp`:
слой, тип и вес линии, цвет), добавление — одной операцией отмены.
`DRAW_CIRCLE` делает то же самое, затем применяет явные `layer`, `color`,
`linetype` запроса.

## Модули

| Файл | Назначение |
|------|------------|
| `uzvhttpdraw.pas` | Разбор и проверка запроса, режимы, центр и радиус для `2P`/`3P`, JSON ответа и ошибок |
| `uzvhttpcmddraw.pas` | Регистрация команды, создание круга в ZCAD |

## Запрос

```json
{"id": "1", "cmd": "DRAW_CIRCLE", "args": [{ ...параметры... }]}
```

`args[0]` — JSON-объект (или строка с ним). Короткая форма, как у `CIRCLE`:
`"args": [x, y, radius]` (режим `CR`).

| Поле | Тип | Режим | Назначение |
|------|-----|-------|------------|
| `mode` | `CR`, `CD`, `2P`, `3P` | — | Режим, как операнд `Circle` (регистр не важен). Если не задан — по полям: `points` из 3 точек → `3P`, другие `points` → `2P`, только `diameter` → `CD`, иначе `CR` |
| `center` | точка | `CR`, `CD` | Центр: `[x, y]`, `[x, y, z]` или `{"x":..,"y":..,"z":..}` |
| `radius` | число > 0 | `CR` | Радиус |
| `diameter` | число > 0 | `CD` | Диаметр |
| `points` | массив точек | `2P` (2 точки), `3P` (3 точки) | Концы диаметра или три точки окружности |
| `layer` | строка | все | Слой (должен существовать); по умолчанию текущий |
| `color` | целое 0..256 | все | Индекс ACI; 0 — ПоБлоку, 256 — ПоСлою |
| `linetype` | строка | все | Тип линии (копируется из базы dxf при необходимости) |
| `select` | bool | все | Выделить созданный круг (вне пакета) |

Поля чужого режима (например, `radius` в `CD` или `center` в `2P`) —
ошибка `INVALID_MODE`, неизвестные поля — `INVALID_REQUEST`.

## Успешный ответ

`result` конверта — JSON-объект в виде строки (`print_sample.pas`, числа
сокращены):

```json
{
  "ok": true,
  "command": "draw_circle",
  "mode": "2P",
  "center": [50, 0, 0],
  "radius": 50,
  "diameter": 100,
  "circumference": 314.159,
  "area": 7853.98,
  "bbox": { "min": [0, -50, 0], "max": [100, 50, 0] },
  "points": [[0, 0, 0], [100, 0, 0]],
  "layer": "0",
  "linetype": "ByLayer",
  "color": 256,
  "warnings": [],
  "batch": false,
  "message": "Circle created"
}
```

`points` есть только в режимах `2P`/`3P`; `layer`, `linetype`, `color` —
фактически применённые ZCAD. Числа FPC печатает в экспоненциальной форме
(`5.0E+001`), это обычный JSON.

## Ошибка

```json
{
  "ok": false,
  "command": "draw_circle",
  "error": { "code": "COLLINEAR_POINTS", "message": "Mode 3P: the points coincide or lie on one line, no circle passes through them" }
}
```

| Код | Причина |
|-----|---------|
| `INVALID_REQUEST` | `args` пуст, неверный JSON, неизвестное поле, неверный тип поля, короткая форма не из 3 чисел |
| `INVALID_MODE` | Неизвестный `mode`, поля чужого режима |
| `INVALID_POINTS` | Нет `center`, неверная точка, в `points` не 2 (`2P`) или не 3 (`3P`) точки |
| `INVALID_RADIUS` | Нет `radius`/`diameter`, значение не больше нуля или не число, точки `2P` совпадают в XY |
| `COLLINEAR_POINTS` | Точки `3P` совпадают или лежат на одной прямой |
| `INVALID_VALUE` | `color` не 0..256, пустой или многострочный `layer`/`linetype` |
| `LAYER_NOT_FOUND` | `layer` не существует |
| `LINETYPE_NOT_FOUND` | `linetype` не найден ни в чертеже, ни в базе dxf |
| `NO_DOCUMENT` | Нет открытого чертежа |
| `CREATE_FAILED` | ZCAD не смог создать примитив |
| `INTERNAL_ERROR` | Непредвиденное исключение |

## Пакетный режим

Как у `DRAW_SUPERLINE`: между `BEGIN_BATCH` и `END_BATCH` круг попадает
в чертёж при `END_BATCH` (`"batch": true`), вне пакета — одной операцией
отмены `Circle` с перерисовкой.

## Примеры

```bash
# Центр и радиус
curl -s -X POST http://127.0.0.1:5000/ipc -d '{"id":"1","cmd":"DRAW_CIRCLE",
  "args":[{"center":[1000,2000],"radius":500}]}'

# Центр и диаметр, свой слой и цвет
curl -s -X POST http://127.0.0.1:5000/ipc -d '{"id":"2","cmd":"DRAW_CIRCLE",
  "args":[{"mode":"CD","center":{"x":0,"y":0},"diameter":300,"layer":"0","color":3}]}'

# По двум точкам (концы диаметра) и по трём точкам
curl -s -X POST http://127.0.0.1:5000/ipc -d '{"id":"3","cmd":"DRAW_CIRCLE",
  "args":[{"points":[[0,0],[100,0]]}]}'
curl -s -X POST http://127.0.0.1:5000/ipc -d '{"id":"4","cmd":"DRAW_CIRCLE",
  "args":[{"points":[[0,0],[100,0],[50,50]]}]}'

# Короткая форма
curl -s -X POST http://127.0.0.1:5000/ipc -d '{"id":"5","cmd":"DRAW_CIRCLE",
  "args":[1000,2000,500]}'
```

Python — с функцией `zcad_call` из [DRAW_SUPERLINE.md](DRAW_SUPERLINE.md):

```python
circle = zcad_call("DRAW_CIRCLE", {"points": [[0, 0], [100, 0], [50, 50]]})
print(circle["center"], circle["radius"])
```

## Отличия и ограничения

* Круг всегда в плоскости XY (как у `Circle`); для `2P` радиус считается
  по XY, `Circle` берёт полное расстояние между точками — для плоского
  чертежа это одно и то же.
* В `3P` Z центра — среднее Z трёх точек (`Circle` ставит 0), в `2P` —
  среднее Z двух точек (как `Circle`).

## Тесты

См. `experiments/issue1482/README.md`: геометрия режимов, автоопределение
режима и все коды ошибок проверяются в CI.
