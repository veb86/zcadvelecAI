# HTTP Server: команды «нарисовать суперлинию» и «круг» (#1482)

Документация команд: `cad_source/zcad/velec/IPCserver/DRAW_SUPERLINE.md`
и `cad_source/zcad/velec/IPCserver/DRAW_CIRCLE.md`.

## Воспроизведение в ZCAD

1. Собрать ZCAD с электротехнической конфигурацией
   (`make cleanzcadelectrotech LP=... PCP=...`), открыть чертёж и запустить
   `HTTPStart` (по умолчанию `127.0.0.1:5000`).
2. Суперлиния:

   ```sh
   curl -s -X POST http://127.0.0.1:5000/ipc -d '{"id":"1","cmd":"DRAW_SUPERLINE",
     "args":[{"points":[[0,0],[6000,0],[6000,4000]],"name":"ЩР1-Гр1",
     "mounting_method":"open~inMetalTray"}]}'
   ```

   До изменения команды не было (`Unknown command`). Теперь ответ содержит
   `"ok":true`, `"count":2`, `"total_length":10000`. В чертеже две
   суперлинии; в инспекторе у них `NMO_Name = ЩР1-Гр1`,
   `CABLE_MountingMethod = open~inMetalTray`, тип линии `cablotok` (если
   включено «Linetype change»), слой `SYS_SL_ЩР1-Гр1`, если он есть, иначе
   текущий и предупреждение в `warnings`. Переменные те же, что у
   суперлинии, начерченной кнопкой «Суперлиния».
3. `Ctrl+Z` удаляет обе суперлинии одной операцией. Параметры команды
   `DrawSuperLine` (имя `??`, метод `-`) не изменились.
4. Круг по трём точкам:

   ```sh
   curl -s -X POST http://127.0.0.1:5000/ipc -d '{"id":"2","cmd":"DRAW_CIRCLE",
     "args":[{"points":[[0,0],[100,0],[50,50]]}]}'
   ```

   Ответ: `"mode":"3P"`, центр `[50, 0, 0]`, радиус `50`; круг на текущем
   слое.
5. Ошибки не меняют чертёж: `{"points":[[0,0],[0,0]]}` для суперлинии —
   `INVALID_POINTS`, `{"points":[[0,0],[1,1],[2,2]]}` для круга —
   `COLLINEAR_POINTS`, `"layer":"нет_такого"` — `LAYER_NOT_FOUND`.
6. Интерактивные `DrawSuperLine`, `Circle` и старые HTTP-команды `LINE`,
   `CIRCLE` работают как прежде.

## Автоматические проверки

Из корня репозитория; нужен FPC 3.2.2 с FCL (fcl-json). Проверка выполняется
в CI (`.github/workflows/nodtests.yml`, шаг «Draw superline/circle regression»).

### Логика команд — `test_draw.pas`

```sh
mkdir -p /tmp/zcad-draw1482
fpc -Fucad_source/zcad/velec/IPCserver -FU/tmp/zcad-draw1482 \
  -FE/tmp/zcad-draw1482 experiments/issue1482/test_draw.pas
/tmp/zcad-draw1482/test_draw
```

Проверяет модуль `uzvhttpdraw` без ZCAD:

* геометрия: длина трассы, круг по 2 и 3 точкам (в том числе на больших
  координатах), коллинеарные точки;
* `DRAW_SUPERLINE`: формы точек, поля объекта и короткая форма, `preset`,
  `values`, все ошибки (неизвестные поля, типы, нулевой отрезок, лимит
  4096 точек, `NMO_Name` в `values`);
* `DRAW_CIRCLE`: режимы `CR`/`CD`/`2P`/`3P`, автоопределение режима,
  короткая форма, все ошибки;
* формат JSON успеха и ошибок, режим пакета, предупреждения;
* переменные `NMO_Name` и `CABLE_MountingMethod` есть в
  `data/rtl/objdefunits/superline.pas` (файл читается тестом);
* соответствия «метод монтажа → тип линии» в
  `data/preload/scripts/method2lt.sls` (файл читается тестом), для `-`
  правила нет.

При любой ошибке процесс завершается с кодом 1.

### Примеры ответов — `print_sample.pas`

```sh
fpc -Fucad_source/zcad/velec/IPCserver -FU/tmp/zcad-draw1482 \
  -FE/tmp/zcad-draw1482 experiments/issue1482/print_sample.pas
/tmp/zcad-draw1482/print_sample
```

Печатает ответы для четырёх суперлиний, пяти кругов и ошибочных запросов
(по ним составлены примеры в `DRAW_SUPERLINE.md` и `DRAW_CIRCLE.md`).
Слой и тип линии, которые в ZCAD берутся из чертежа, здесь заданы вручную.

### Сборка ZCAD и сквозная проверка — `e2e/`

Код на стороне ZCAD (`uzvhttpcmddraw`, `SuperLineMountingMethodToLineType`)
проверен полной сборкой `make zcadelectrotech` (FPC 3.2.2, Lazarus 3.8,
Linux) и сквозным сценарием на запущенном ZCAD: `e2e/README.md`. В CI ZCAD
не собирается. Сборка и прогон нашли две ошибки, обе исправлены:

* `units.findunit(..., InterfaceTranslate, ...)` не компилировался — нужен
  адрес процедуры `@InterfaceTranslate`;
* для несуществующего `linetype` `AddLTStyleFromDBIfNeed` показывал модальное
  окно «Line type not found», главный поток ждал его закрытия, и клиент
  получал `Command timeout` вместо `LINETYPE_NOT_FOUND`. Теперь тип линии
  подгружается из базы, только если он там есть.
