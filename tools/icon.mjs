// public/favicon.svg から、SVG を使えない場面のための PNG を作る。絵を変えたら npm run icon で作り直す。
//
// 作る大きさと余白は tools/settings.json の icon にある。filled の絵は、初めの背景の色で塗る。
// スマホのホーム画面に置くアイコンでは、透明な所が黒くなるため。
import { readFile } from "node:fs/promises";
import { chromium } from "@playwright/test";
import settings from "./settings.json" with { type: "json" };

const { source, images } = settings.icon;
const [first] = JSON.parse(await readFile("public/config/backgrounds.json", "utf8"));

const drawing = await readFile(source, "utf8");
const browser = await chromium.launch({ executablePath: process.env.CHROMIUM_PATH });
for (const { file, size, padding, filled } of images) {
  const page = await browser.newPage({ viewport: { width: size, height: size } });
  const background = filled ? first.color : "transparent";
  await page.setContent(
    `<style>body { box-sizing: border-box; height: ${size}px; margin: 0; padding: ${padding}px; background: ${background} }
     svg { display: block; width: 100%; height: 100% }</style>${drawing}`,
  );
  await page.screenshot({ path: file, omitBackground: true });
}
await browser.close();
