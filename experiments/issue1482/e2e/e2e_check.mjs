// Сквозная проверка #1482 против настоящего ZCAD: DRAW_SUPERLINE / DRAW_CIRCLE.
// node e2e_check.mjs <port> <workdir> [draw|undo]
//   draw - чертит суперлинии и круги, выгружает чертёж в <work>/exports/draw.dxf;
//   undo - после одной команды Undo (run_e2e.sh) проверяет, что последний
//          вызов DRAW_SUPERLINE (2 отрезка) отменён одним шагом.
import assert from 'node:assert/strict';
import { existsSync, writeFileSync } from 'node:fs';
import path from 'node:path';
import { setTimeout as delay } from 'node:timers/promises';

const [port, work, phase = 'draw'] = process.argv.slice(2);
const base = `http://127.0.0.1:${port}`;
const log = [];
const IPC_RETRIES = 2;

// Отправляет команду в /ipc и возвращает разобранный конверт ответа.
// "Command timeout" значит, что главный поток не взял команду за таймаут
// и она отменена до запуска (uzvhttpipc) - такой запрос повторяется; лишний
// примитив, если команда всё же выполнилась, виден по entity_count.
async function ipc(cmd, args = []) {
  for (let attempt = 0; ; attempt++) {
    const body = { id: String(log.length + 1), cmd, args };
    const response = await fetch(`${base}/ipc`, {
      method: 'POST', body: JSON.stringify(body),
      headers: { 'Content-Type': 'application/json' },
      signal: AbortSignal.timeout(60000),
    });
    const text = await response.text();
    const line = `${cmd} ${JSON.stringify(args)} -> ${response.status} ${text}`;
    console.log(line);
    log.push(line);
    const reply = JSON.parse(text);
    if (reply.error !== 'Command timeout' || attempt >= IPC_RETRIES) return reply;
  }
}

// Ждёт, пока ZCAD поднимет HTTP-сервер.
async function waitForZcad() {
  for (let attempt = 0; attempt < 600; attempt++) {
    try {
      const response = await fetch(`${base}/ipc`, { signal: AbortSignal.timeout(2000) });
      if (response.ok) return;
    } catch { /* ещё не запущен */ }
    await delay(500);
  }
  throw new Error('ZCAD HTTP server did not start');
}

// Ждёт, пока главный поток начнёт выполнять команды очереди IPC.
// Пробный DRAW_CIRCLE без центра - ошибка, чертёж не меняется.
async function waitForMainThread() {
  for (let attempt = 0; attempt < 10; attempt++) {
    const response = await fetch(`${base}/ipc`, {
      method: 'POST',
      body: JSON.stringify({ id: 'warmup', cmd: 'DRAW_CIRCLE', args: [{}] }),
      signal: AbortSignal.timeout(60000),
    });
    const reply = JSON.parse(await response.text());
    if (reply.error !== 'Command timeout') return;
    await delay(2000);
  }
  throw new Error('ZCAD main thread does not process IPC commands');
}

function parse(value) {
  return typeof value === 'string' ? JSON.parse(value) : value;
}

// Результат успешной команды: строка JSON внутри конверта.
function okResult(reply) {
  assert.equal(reply.status, 'ok', JSON.stringify(reply));
  const result = parse(reply.result);
  assert.equal(result.ok, true);
  return result;
}

// Код ошибки неуспешной команды. Ошибка сервера (например "Command
// timeout") - не JSON: возвращается как есть, чтобы assert показал её текст.
function errorCode(reply) {
  assert.notEqual(reply.status, 'ok', JSON.stringify(reply));
  try {
    return parse(reply.error).error.code;
  } catch {
    return String(reply.error);
  }
}

// Количество примитивов чертежа (через выгрузку всего чертежа).
async function exportAll(name) {
  const out = path.join(work, 'exports', name);
  const exported = okResult(await ipc('EXPORT_SELECTION',
    [{ scope: 'all', out_path: out, overwrite: true }]));
  assert.ok(existsSync(out));
  return exported.entity_count;
}

function close(actual, expected, what) {
  assert.ok(Math.abs(actual - expected) < 1e-6, `${what}: ${actual} != ${expected}`);
}

await waitForZcad();
await waitForMainThread();

if (phase === 'undo') {
  const count = await exportAll('undo.dxf');
  writeFileSync(path.join(work, 'requests-undo.log'), log.join('\n') + '\n');
  assert.equal(count, 10, 'Undo removed both segments of the last DRAW_SUPERLINE');
  console.log('PASS e2e undo');
  process.exit(0);
}

// 1. Трасса из двух отрезков в лотке: тип линии по method2lt, слоя
//    SYS_SL_ЩР1-Гр1 нет - предупреждение, текущий слой
const tray = okResult(await ipc('DRAW_SUPERLINE', [{
  points: [[0, 0], [6000, 0], [6000, 4000]], name: 'ЩР1-Гр1',
  mounting_method: 'open~inMetalTray', values: { CABLE_VSLMarking: 'ВВГнг 3x2.5' },
}]));
assert.equal(tray.count, 2);
close(tray.total_length, 10000, 'total_length');
assert.equal(tray.name, 'ЩР1-Гр1');
assert.equal(tray.linetype, 'cablotok');
assert.equal(tray.layer, '0');
assert.equal(tray.batch, false);
assert.ok(tray.warnings.some((w) => w.includes('SYS_SL_ЩР1-Гр1')), JSON.stringify(tray.warnings));

// 2. Короткая форма; явный слой важнее автоматического
const short = okResult(await ipc('DRAW_SUPERLINE', [0, 5000, 3000, 5000, 'Гр2']));
assert.equal(short.count, 1);
assert.equal(short.name, 'Гр2');
const onLayer = okResult(await ipc('DRAW_SUPERLINE', [{
  points: [[0, 6000], [2000, 6000]], name: 'Гр3', layer: '0', color: 1,
  change_linetype: false, select: true,
}]));
assert.equal(onLayer.layer, '0');
assert.equal(onLayer.color, 1);
assert.deepEqual(onLayer.warnings, []);

// 3. Ошибки: чертёж не меняется
assert.equal(errorCode(await ipc('DRAW_SUPERLINE', [{ points: [[0, 0], [0, 0]] }])), 'INVALID_POINTS');
assert.equal(errorCode(await ipc('DRAW_SUPERLINE', [{
  points: [[0, 0], [1, 0]], layer: 'no_such_layer_1482' }])), 'LAYER_NOT_FOUND');
assert.equal(errorCode(await ipc('DRAW_SUPERLINE', [{
  points: [[0, 0], [1, 0]], values: { NoSuchVar1482: 1 } }])), 'INVALID_VALUE');
assert.equal(errorCode(await ipc('DRAW_SUPERLINE', [{
  points: [[0, 0], [1, 0]], linetype: 'no_such_linetype_1482' }])), 'LINETYPE_NOT_FOUND');

// 4. Глобальный юнит superline не изменился: без имени - значение по умолчанию
const plain = okResult(await ipc('DRAW_SUPERLINE', [{ points: [[0, 8000], [1000, 8000]] }]));
assert.equal(plain.name, '??');
assert.equal(plain.mounting_method, '-');

// 5. Круги
const cr = okResult(await ipc('DRAW_CIRCLE', [{ center: [10000, 0], radius: 500 }]));
assert.equal(cr.mode, 'CR');
close(cr.radius, 500, 'CR radius');
const p3 = okResult(await ipc('DRAW_CIRCLE', [{ points: [[12000, 0], [12100, 0], [12050, 50]] }]));
assert.equal(p3.mode, '3P');
close(p3.center[0], 12050, '3P center x');
close(p3.radius, 50, '3P radius');
const cd = okResult(await ipc('DRAW_CIRCLE', [{ mode: 'CD', center: [14000, 0], diameter: 300, color: 3 }]));
close(cd.radius, 150, 'CD radius');
assert.equal(cd.color, 3);
assert.equal(errorCode(await ipc('DRAW_CIRCLE', [{ points: [[0, 0], [1, 1], [2, 2]] }])), 'COLLINEAR_POINTS');

// 6. Пакет: суперлиния по сохранённой настройке и круг в короткой форме
assert.equal((await ipc('BEGIN_BATCH')).status, 'ok');
assert.equal(okResult(await ipc('DRAW_SUPERLINE', [{ points: [[0, 10000], [1000, 10000]], preset: 1 }])).batch, true);
assert.equal(okResult(await ipc('DRAW_CIRCLE', [16000, 0, 200])).batch, true);
assert.equal((await ipc('END_BATCH')).status, 'ok');

// 2 + 1 + 1 + 1 суперлиния, 3 круга, 1 + 1 в пакете = 10
assert.equal(await exportAll('before-last.dxf'), 10);

// 7. Последний вызов: две суперлинии - для проверки Undo одним шагом
const last = okResult(await ipc('DRAW_SUPERLINE', [{
  points: [[20000, 0], [21000, 0], [21000, 1000]], name: 'Гр9' }]));
assert.equal(last.count, 2);
assert.equal(await exportAll('draw.dxf'), 12);

writeFileSync(path.join(work, 'requests.log'), log.join('\n') + '\n');
console.log('PASS e2e DRAW_SUPERLINE / DRAW_CIRCLE');
