import { test } from "@playwright/test";
import { begin, choose, makeCat, open, press, ready, setRules } from "./helpers.js";
const cats = { letters: ["ね", "こ"], words: ["こねこね", "ねこ"] };
const measure = async (page, info, name) => {
  const parts = await page.evaluate(() => [...document.querySelectorAll(".play, .play > *, .play > header *")].map((one) => {
    const { x, y, width, height } = one.getBoundingClientRect();
    return `${one.tagName}#${one.id} ${[x, y, width, height].map((n) => n.toFixed(1)).join(" ")} ${one.children.length ? "" : one.textContent.slice(0, 30)}`;
  }));
  console.log(["MEASURE " + info.project.name + " " + name, ...parts].join("\nM| "));
};
test("大きな盤面", async ({ page }, info) => {
  await open(page, { ...cats, rules: (rules) => ({ ...rules, defaults: { ...rules.defaults, board: { columns: 64, rows: 64 } } }) });
  await begin(page);
  await ready(page);
  await measure(page, info, "large");
});
test("写真", async ({ page }, info) => {
  const shot = (name) => measure(page, info, name);
  await open(page, cats);
  await begin(page);
  await ready(page);
  await shot("solo-start");
  await makeCat(page);
  await ready(page);
  await press(page, "pause", "quit", "yes", "again");
  await ready(page);
  await makeCat(page);
  await ready(page);
  await shot("solo-best");
  await press(page, "pause", "prefs");
  await page.locator("#display-counts summary").click();
  await page.locator("#counts-place").getByLabel("盤面の下", { exact: true }).check();
  await press(page, "close", "back");
  await shot("solo-counts-below");
  await press(page, "pause", "prefs", "reset-display", "close", "back", "pause", "to-title");
  await press(page, "open-versus");
  await choose(page, "2席", "人");
  await press(page, "start-versus", "yes");
  await ready(page);
  await shot("versus");
});
test("写真(時間)", async ({ page }, info) => {
  await open(page, cats);
  await setRules(page, { 制限時間: "3分" });
  await begin(page);
  await makeCat(page);
  await ready(page);
  await press(page, "pause", "quit", "yes", "again");
  await ready(page);
  await makeCat(page);
  await ready(page);
  await measure(page, info, "solo-timed");
});
