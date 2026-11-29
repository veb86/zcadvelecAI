# Сквозная проверка #1482 на собранном ZCAD (Linux, Xvfb)

Ручной сценарий: настоящий ZCAD (`make zcadelectrotech`), настоящий
HTTP-сервер, команды `DRAW_SUPERLINE` / `DRAW_CIRCLE`, пакетный режим,
выгрузка `EXPORT_SELECTION` и отмена (Undo). Дополняет модульные проверки
`experiments/issue1482/test_draw.pas`, которые выполняются в CI. В CI не
включён: нужна полная сборка ZCAD с LCL/GTK2 и X-сервер.

## Файлы

| Файл | Назначение |
|------|------------|
| `run_e2e.sh` | Поднимает Xvfb (и openbox, если есть), запускает ZCAD (`DWGNew`, `HTTPStart`), фаза `draw`, при наличии `xdotool` — Undo в командной строке и фаза `undo`, затем `verify_dxf.py` |
| `e2e_check.mjs` | HTTP-проверки фазы `draw` (суперлинии, круги, ошибки, пакет, выгрузка) или `undo` (последний `DRAW_SUPERLINE` отменён одним шагом) |
| `verify_dxf.py` | Читает `draw.dxf` без сторонних библиотек: суперлинии (`LINE` с XDATA `_UPGRADE=10`), `NMO_Name`, `CABLE_MountingMethod`, переменные из `values`, тип линии и цвет; круги — центр, радиус, цвет. Строки XDATA ZCAD пишет в UTF-8, остальное — в кодовой странице `$DWGCODEPAGE`, поэтому файл декодируется построчно. Второй аргумент — SVG с найденными примитивами |
| `xwd2png.py` | Снимок экрана без ImageMagick: `xwd -root -silent \| python3 -I xwd2png.py out.png` |
| `requests-sample.txt` | Запросы и ответы успешного прогона фазы `draw` (`<work>/requests.log`) |

## Подготовка

Как в `experiments/issue1478/e2e/README.md`: копия репозитория для сборки, в
ней правки для Linux (в `master` эти места рассчитаны только на Windows):

```sh
git apply experiments/issue1478/e2e/linux-build/velectrnav-linux.patch
cp experiments/issue1478/e2e/linux-build/comobj.pas cad_source/zcad/velec/managerem/
git submodule update --init --recursive   # в т.ч. callstack_memprofiler/source/nodetree
make zcadelectrotech LP=<каталог lazbuild> PCP=/tmp/pcp
```

Если Lazarus собран из исходников (`make lazbuild`), в `PCP` нужен
`environmentoptions.xml` с `LazarusDirectory` и `CompilerFilename`, иначе
`lazbuild` считает каталог Lazarus неверным. Компоновщику нужны
неверсионные `libgtk-x11-2.0.so`, `libGL.so` и т.п. (пакеты `-dev` или
ссылки в каталоге, добавленном в `fpc.cfg` ключом `-Fl`).

Время выполнения: `xvfb`, `libgtk2.0-0`, `libglu1-mesa`, `libopengl0`;
`openbox` (без оконного менеджера GTK2 под Xvfb зависает при запуске),
`xdotool` (фаза `undo`), `imagemagick` или `x11-apps` (`xwd`) для снимков;
Node.js >= 18; Python 3. Если библиотеки распакованы из `.deb` без установки
(`dpkg-deb -x pkg.deb <root>`), перед запуском:

```sh
export LD_LIBRARY_PATH=<root>/usr/lib/x86_64-linux-gnu PATH=<root>/usr/bin:$PATH \
  XDG_CONFIG_DIRS=<root>/etc/xdg XDG_DATA_DIRS=<root>/usr/share:/usr/share
```

## Запуск

```sh
experiments/issue1482/e2e/run_e2e.sh <cad> /tmp/e2e1482 node
```

`<cad>` — каталог `cad` собранной копии (в нём `bin/zcad`). Скрипт задаёт
`ZCAD_EXPORT_DIR=<work>/exports`; запросы и ответы — `<work>/requests.log`,
журнал ZCAD — `<work>/zcad.internal.log`, снимки экрана — `<work>/draw.png`
и `<work>/undo.png`. Перед повторным запуском удалить `<work>` и
`/tmp/zcadcrashreport.txt`.

## Фазы

| Фаза | Проверки |
|------|----------|
| `draw` | суперлиния `ЩР1-Гр1` из 3 точек → 2 отрезка, длина 10000, `open~inMetalTray` → тип линии `cablotok`, слоя `SYS_SL_ЩР1-Гр1` нет → текущий слой и предупреждение; короткая форма `[x1,y1,x2,y2,"Гр2"]`; явный слой и цвет без предупреждений; ошибки `INVALID_POINTS`, `LAYER_NOT_FOUND`, `INVALID_VALUE`, `LINETYPE_NOT_FOUND`; суперлиния без имени → `??` и `-` (глобальный юнит не изменён); круги `CR`, `3P`, `CD` и `COLLINEAR_POINTS`; `BEGIN_BATCH`, суперлиния с `preset: 1` и круг `[x,y,r]`, `END_BATCH`; `EXPORT_SELECTION scope=all` → 10, после последней суперлинии `Гр9` (2 отрезка) → 12 |
| `undo` | после одной команды `Undo` в чертеже 10 объектов: оба отрезка последнего `DRAW_SUPERLINE` отменены одним шагом |
| `verify_dxf.py` | имена суперлиний (`ЩР1-Гр1` ×2, `Гр2`, `Гр3`, `??`, `???` из `preset: 1`, `Гр9` ×2), координаты отрезков трассы, метод монтажа, `CABLE_VSLMarking`, тип линии `cablotok`, цвет `Гр3`; 4 круга с центрами, радиусами 500/50/150/200 и цветом 3 у `CD` |

## Результат

Прогон на собранном ZCAD v0.9.19.0 (FPC 3.2.2, Lazarus 3.8, Linux, Xvfb),
около 25 с:

```
PASS e2e DRAW_SUPERLINE / DRAW_CIRCLE
PASS e2e undo
PASS DXF superlines and circles
```

Примитивы из выгруженного `draw.dxf` (`verify_dxf.py draw.dxf draw.svg`):
пунктир — тип линии `cablotok` трассы `ЩР1-Гр1` в лотке, красная `Гр3`
(`color: 1`), зелёный круг `CD` (`color: 3`):

![DXF](../../../docs/screenshots/issue1482-draw-dxf.png)

Командная строка ZCAD во время прогона (с `noloadlayout` окно чертежа не
показывается):

![ZCAD](../../../docs/screenshots/issue1482-zcad-http-commands.png)
