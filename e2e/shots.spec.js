import { test } from "@playwright/test";
import { begin, choose, drag, hold, isNext, open, press, readTiles, ready, setRules, settled } from "./helpers.js";
const words = ["くさ", "くら", "こね", "さら", "ねこ"];
for (const surface of ["木目", "蒔絵", "藍染", "紅白市松", "桜"]) test(`写真 ${surface}`, async ({ page }, info) => {
  await open(page, { letters: ["ね", "こ", "さ", "く", "ら", "ぬ", "あ"], words });
  await setRules(page, { つながった駒: "残す" });
  await press(page, "open-prefs"); await choose(page, "盤面の柄", surface);
  if (surface === "桜") await choose(page, "駒の柄", "取り混ぜ");
  await press(page, "close"); await begin(page); await ready(page); await settled(page);
  const pair = async ([a, b]) => { const t = await readTiles(page); for (const f of t) if (f.letter === a) for (const g of t) if (g.letter === b && isNext(f, g)) return [f, g]; };
  for (const w of ["ねこ", "くさ", "さら"]) { const p = await pair([...w]); if (p) { await drag(page, ...p); await page.waitForTimeout(60); if (w === "ねこ") await page.screenshot({ path: `shots/${info.project.name}-${surface}-moment.png` }); await ready(page).catch(() => {}); } }
  await settled(page);
  const p = (await pair(["く", "ら"])) ?? (await pair(["こ", "ね"]));
  if (p) await hold(page, ...p);
  await page.screenshot({ path: `shots/${info.project.name}-${surface}.png` });
});
