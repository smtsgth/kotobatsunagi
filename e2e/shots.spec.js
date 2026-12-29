import { test } from "@playwright/test";
import { begin, choose, makeCat, open, press, ready, setRules } from "./helpers.js";
const cats = { letters: ["ね", "こ"], words: ["こねこね", "こねね", "ねこ", "ねねこ"] };
const pick = async (page, c) => { for (const [n, l] of Object.entries(c)) { const p = page.locator(`#display-${n.split("-")[0]}`); if (!(await p.evaluate((e) => e.open))) await p.locator("summary").click(); await page.locator(`#${n}`).getByLabel(l, { exact: true }).check(); } };
const sets = {
  usual: {},
  mixed: { "counts-place": "盤面の下", "score-place": "いちばん上", "score-rows": "2行", "meaning-place": "いちばん下", "hand-place": "盤面の上", "hand-rows": "2行" },
  above: { "counts-place": "盤面の上", "meaning-rows": "6行", "hand-rows": "4行" },
};
for (const [name, set] of Object.entries(sets)) for (const control of ["なぞる", "置く"]) test(`${name} ${control}`, async ({ page }, info) => {
  await open(page, cats);
  await setRules(page, { 操作: control });
  await press(page, "open-prefs"); await pick(page, set);
  if (name === "mixed") { await page.locator("#display").scrollIntoViewIfNeeded(); await page.screenshot({ path: `shots/${info.project.name}-prefs-${control}.png` }); }
  await press(page, "close"); await begin(page); await ready(page);
  if (control === "なぞる") { await makeCat(page); await ready(page); }
  await page.screenshot({ path: `shots/${info.project.name}-${name}-${control}.png` });
});
