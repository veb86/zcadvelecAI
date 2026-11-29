# DRAW_SUPERLINE — черчение суперлинии

Команда HTTP-сервера ZCAD (issue #1482). Позволяет внешнему клиенту (ИИ,
MCP-инструменту, скрипту) начертить суперлинию — трассу кабеля с именем
и методом монтажа — **так же, как это делает пользователь командой
`DrawSuperLine`** (кнопки «Суперлиния», «Суперлиния 1/2/3»). Пара к ней —
[DRAW_CIRCLE](DRAW_CIRCLE.md).

Существующие команды (`LINE`, `CIRCLE`, `SPACE_ADD_ROOM`, …) и интерактивная
`DrawSuperLine` не изменены.

## Как работает DrawSuperLine

`DrawSuperLine` (`cad_source/zcad/commands/uzccommand_drawsuperline.pas`):

1. Находит рантайм-юнит `superline`
   (`data/rtl/objdefunits/superline.pas`) — в нём текущие параметры
   суперлинии: `NMO_Name` (имя, по умолчанию `??`), `CABLE_MountingMethod`
   (метод монтажа, по умолчанию `-`) и другие переменные.
2. С операндом `1`, `2` или `3` (кнопки «Суперлиния 1/2/3») записывает
   в юнит сохранённые имя и метод монтажа `SLSettingN`/`SLSettingTypeLineN`.
3. Пользователь указывает точки; **каждый отрезок — отдельная суперлиния**
   (`GDBObjSuperLine`), конец предыдущего — начало следующего.
4. Для каждого отрезка: копия переменных юнита `superline` в расширение
   `extdrVariables`, свойства текущего чертежа (слой, тип и вес линии, цвет),
   затем
   * если включено «Linetype change» (`ProcessTypeLine`) — тип линии по
     методу монтажа: скрипт `data/preload/scripts/method2lt.sls`;
   * если включено «Layer change» (`ProcessLayer`) — слой
     `<LayerNamePrefix><NMO_Name>` (префикс по умолчанию `SYS_SL_`); если
     такого слоя нет — сообщение `Layer "..." not found`, слой текущий.
5. Все отрезки команды — одна операция отмены `DrawSuperLine`.

Соответствия `method2lt.sls`:

| Метод монтажа | Тип линии |
|---------------|-----------|
| `hidden~inPipeMetal` | `cabtruba` |
| `hidden~underPlaster` | `ByLayer` |
| `open~inMetalTray` | `cablotok` |
| `open~inCableChannel` | `cabkorob` |
| `open~inPipePVC` | `cabtruba` |
| `land~lowCable` | `Cable_N` |
| `land~highCable` | `Cable_W` |
| `land~OutLight` | `Cable_V` |
| `land~inPipeFutlyr` | `Futlyr` |
| `land~lowWire` | `Wire_0.4kV` |
| `land~highWire` | `Wire_10kV` |

`DRAW_SUPERLINE` повторяет шаги 1–5 за один вызов: тот же юнит `superline`,
те же настройки команды (`DrawSuperlineParams`: префикс, выключатели,
сохранённые настройки 1–3), тот же скрипт `method2lt`
(`SuperLineMountingMethodToLineType`), тот же поиск слоя и типа линии.

Отличия от интерактивной команды (сделаны намеренно):

* глобальный юнит `superline` **не меняется** — имя, метод и `values`
  записываются только в переменные созданных суперлиний, поэтому HTTP-вызов
  не сбивает параметры, которые пользователь видит в «Параметрах команды»;
* если `method2lt` не знает метод (например, `-`) или тип линии не найден,
  у суперлинии остаётся тип линии чертежа (интерактивная команда в этом
  случае записывает пустой тип линии), а в ответ добавляется предупреждение
  (для `-` — без предупреждения);
* явные `layer`/`linetype` запроса важнее автоматических и проверяются до
  создания примитивов: несуществующий слой или тип линии — ошибка.

## Модули

| Файл | Назначение |
|------|------------|
| `uzvhttpdraw.pas` | Чистая логика без ZCAD: разбор и проверка запросов `DRAW_SUPERLINE`/`DRAW_CIRCLE`, геометрия, JSON ответа и ошибок |
| `uzvhttpcmddraw.pas` | Регистрация команд в HTTP IPC, создание суперлиний и кругов в ZCAD |
| `../../commands/uzccommand_drawsuperline.pas` | `DrawSuperlineParams`, `SuperLineMountingMethodToLineType` (скрипт `method2lt` без изменения юнита `superline`) |

## Запрос

```json
{"id": "1", "cmd": "DRAW_SUPERLINE", "args": [{ ...параметры... }]}
```

`args[0]` — JSON-объект (или строка с JSON-объектом). Короткая форма для
простых случаев: `"args": [x1, y1, x2, y2, ... , "имя"]` (имя необязательно).

| Поле | Тип | По умолчанию | Назначение |
|------|-----|--------------|------------|
| `points` | массив точек | — (обязательно) | Вершины трассы: `[x, y]`, `[x, y, z]` или `{"x":..,"y":..,"z":..}`. Не меньше 2 и не больше 4096; соседние точки не совпадают. Суперлиния на каждый отрезок |
| `preset` | 1, 2, 3 | — | Сохранённая настройка «Суперлиния 1/2/3»: имя `SLSettingN` и метод `SLSettingTypeLineN` |
| `name` | строка | `preset` или текущее `NMO_Name` юнита `superline` | Имя суперлинии (`NMO_Name`), из него же имя слоя |
| `mounting_method` | строка | `preset` или текущее `CABLE_MountingMethod` | Метод монтажа (`CABLE_MountingMethod`), по нему тип линии |
| `change_layer` | bool | «Layer change» команды | Слой `<layer_prefix><name>` |
| `change_linetype` | bool | «Linetype change» команды | Тип линии по методу монтажа |
| `layer_prefix` | строка | «Layer name prefix» (`SYS_SL_`) | Префикс автоматического слоя |
| `layer` | строка | — | Явный слой (должен существовать), важнее `change_layer` |
| `linetype` | строка | — | Явный тип линии (копируется из базы dxf при необходимости), важнее `change_linetype` |
| `color` | целое 0..256 | цвет чертежа | Индекс ACI; 0 — ПоБлоку, 256 — ПоСлою |
| `values` | объект | — | Другие переменные юнита `superline`, например `{"CABLE_VSLMarking": "ВВГнг 3x2.5"}`. Значения — строка, число или bool; `NMO_Name`/`CABLE_MountingMethod` задаются только полями `name`/`mounting_method` |
| `select` | bool | `false` | Выделить созданные суперлинии (вне пакета) |

Неизвестные поля — ошибка `INVALID_REQUEST`, чтобы опечатка ИИ не
проходила молча.

## Успешный ответ

`result` конверта — JSON-объект в виде строки (`print_sample.pas`, числа
сокращены):

```json
{
  "ok": true,
  "command": "draw_superline",
  "count": 2,
  "points": [[0, 0, 0], [6000, 0, 0], [6000, 4000, 0]],
  "segments": [
    { "start": [0, 0, 0], "end": [6000, 0, 0], "length": 6000 },
    { "start": [6000, 0, 0], "end": [6000, 4000, 0], "length": 4000 }
  ],
  "total_length": 10000,
  "preset": null,
  "name": "ЩР1-Гр1",
  "mounting_method": "open~inMetalTray",
  "change_layer": true,
  "change_linetype": true,
  "layer": "SYS_SL_ЩР1-Гр1",
  "linetype": "cablotok",
  "color": 256,
  "variables": { "NMO_Name": "ЩР1-Гр1", "CABLE_MountingMethod": "open~inMetalTray" },
  "warnings": [],
  "batch": false,
  "message": "Superlines created"
}
```

* `count` — число созданных суперлиний (отрезков);
* `layer`, `linetype`, `color` — фактически применённые ZCAD;
* `variables` — записанные в суперлинии имя, метод монтажа и переменные
  из `values`; остальные переменные — копия юнита `superline`, как у
  интерактивной команды;
* `warnings` — например, `Layer "SYS_SL_Гр2" not found, the current layer is used`:
  суперлиния создана, но на текущем слое (как у `DrawSuperLine`);
* числа FPC печатает в экспоненциальной форме (`6.0E+003`), это обычный JSON.

## Ошибка

`status = "error"`, `error` конверта — JSON-объект в виде строки:

```json
{
  "ok": false,
  "command": "draw_superline",
  "error": { "code": "INVALID_POINTS", "message": "Segment 0 has zero length: points 0 and 1 coincide" }
}
```

| Код | Причина |
|-----|---------|
| `INVALID_REQUEST` | `args` пуст, неверный JSON, неизвестное поле, неверный тип поля, нечётное число координат в короткой форме, `NMO_Name`/`CABLE_MountingMethod` в `values` |
| `INVALID_POINTS` | Нет `points`, координата не число, меньше 2 или больше 4096 точек, отрезок нулевой длины |
| `INVALID_VALUE` | `preset` не 1..3, `color` не 0..256, пустое имя, многострочная строка, имя переменной не латинский идентификатор, переменной нет в юните `superline`, значение не подходит к типу |
| `LAYER_NOT_FOUND` | Явный `layer` не существует |
| `LINETYPE_NOT_FOUND` | Явный `linetype` не найден ни в чертеже, ни в базе dxf |
| `NO_DOCUMENT` | Нет открытого чертежа |
| `CREATE_FAILED` | ZCAD не смог создать примитив, не найден юнит `superline` |
| `INTERNAL_ERROR` | Непредвиденное исключение |

Ошибки не роняют ZCAD: при любой ошибке в чертёж ничего не добавляется
(уже созданные отрезки освобождаются).

## Пакетный режим

Между `BEGIN_BATCH` и `END_BATCH` суперлинии добавляются в `ConstructRoot`
и попадают в чертёж одной операцией отмены при `END_BATCH` (как `LINE`,
`CIRCLE` и т.д.); в ответе `"batch": true`. Вне пакета все отрезки вызова
добавляются одной операцией отмены `DrawSuperLine` (`Ctrl+Z` удаляет всю
трассу) и чертёж перерисовывается.

## Примеры

```bash
# Трасса из двух отрезков в лотке
curl -s -X POST http://127.0.0.1:5000/ipc -d '{"id":"1","cmd":"DRAW_SUPERLINE",
  "args":[{"points":[[0,0],[6000,0],[6000,4000]],"name":"ЩР1-Гр1",
  "mounting_method":"open~inMetalTray"}]}'

# Короткая форма: один отрезок с именем
curl -s -X POST http://127.0.0.1:5000/ipc -d '{"id":"2","cmd":"DRAW_SUPERLINE",
  "args":[0,0,3000,0,"Гр2"]}'

# Сохранённая настройка «Суперлиния 2», выделить
curl -s -X POST http://127.0.0.1:5000/ipc -d '{"id":"3","cmd":"DRAW_SUPERLINE",
  "args":[{"points":[[0,0],[0,5000]],"preset":2,"select":true}]}'

# Свой слой и цвет, марка кабеля
curl -s -X POST http://127.0.0.1:5000/ipc -d '{"id":"4","cmd":"DRAW_SUPERLINE",
  "args":[{"points":[[0,0],[1000,0]],"name":"Гр3","layer":"0","color":1,
  "values":{"CABLE_VSLMarking":"ВВГнг 3x2.5"}}]}'
```

## Python-клиент (MCP-инструмент `zcad_draw_superline`)

```python
import json
import os
import requests

ZCAD_URL = os.environ.get("ZCAD_HTTP_URL", "http://127.0.0.1:5000")


def zcad_call(cmd, args):
    reply = requests.post(f"{ZCAD_URL}/ipc", timeout=30, json={
        "id": cmd.lower(), "cmd": cmd, "args": [args]}).json()
    if reply["status"] != "ok":
        error = json.loads(reply["error"])["error"]
        raise RuntimeError(f'{error["code"]}: {error["message"]}')
    return json.loads(reply["result"])


def zcad_draw_superline(points, name=None, mounting_method=None, **options):
    """Чертит суперлинию по точкам, как DrawSuperLine, и возвращает ответ ZCAD."""
    args = {"points": points, **options}
    if name is not None:
        args["name"] = name
    if mounting_method is not None:
        args["mounting_method"] = mounting_method
    return zcad_call("DRAW_SUPERLINE", args)


line = zcad_draw_superline([[0, 0], [6000, 0], [6000, 4000]], "ЩР1-Гр1",
                           "open~inMetalTray")
print(line["count"], line["total_length"], line["layer"], line["warnings"])
```

## Ограничения

* Как и у `DrawSuperLine`, трасса — набор отдельных отрезков-суперлиний,
  а не полилиния.
* Автоматический слой не создаётся: если `<префикс><имя>` нет, суперлиния
  остаётся на текущем слое с предупреждением (так же у `DrawSuperLine`).
* Если в момент HTTP-вызова в ZCAD выполняется интерактивная команда
  черчения, её завершение очищает стек отмены от своей позиции, и запись
  отмены суперлиний может пропасть (сами суперлинии остаются в чертеже).

## Тесты

См. `experiments/issue1482/README.md`. В CI (`.github/workflows/nodtests.yml`,
шаг «Draw superline/circle regression») выполняются модульные проверки
`uzvhttpdraw`, имён переменных юнита `superline` и соответствий
`method2lt.sls`.
