// Проверка результата run.sh в штатном просмотрщике Chromium под X11.
const {chromium} = require('playwright');
const {execFileSync} = require('node:child_process');
const {strict: assert} = require('node:assert');
const {pathToFileURL} = require('node:url');
const out = process.argv[2] || '/tmp/pdf1484';

(async () => {
  const browser = await chromium.launch({headless: false, args: ['--disable-gpu']});
  try {
    const page = await browser.newPage({
      viewport: {width: 900, height: 1100},
      permissions: ['clipboard-read', 'clipboard-write']
    });
    await page.goto(pathToFileURL(out + '/test.pdf').href);
    await page.waitForTimeout(1500);
    await page.mouse.move(363, 700);
    await page.mouse.down();
    await page.mouse.move(682, 700, {steps: 16});
    await page.mouse.up();
    await page.keyboard.press('Control+c');
    await page.waitForTimeout(200);
    assert.equal(await page.evaluate(() => navigator.clipboard.readText()), 'Привет Ёё Йй № 125');
    const clip = {x: 300, y: 545, width: 600, height: 355};
    await page.screenshot({path: out + '/selection.png', clip});
    await page.evaluate(() => navigator.clipboard.writeText('Съёмка и'));
    execFileSync('xdotool', ['key', 'ctrl+f', 'sleep', '0.3', 'key', 'ctrl+a', 'ctrl+v']);
    await page.waitForTimeout(600);
    await page.screenshot({path: out + '/search.png', clip});
  } finally {
    await browser.close();
  }
})();
