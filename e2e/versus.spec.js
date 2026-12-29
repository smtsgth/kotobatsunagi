import { expect, test } from "@playwright/test";
import { choose, makeCat, open, press, ready, withDefaults } from "./helpers.js";

const cats = { letters: ["ね", "こ"], words: ["こねこね", "こねね", "ねこ", "ねねこ"] };

// 1手の考える時間を変える。どの単語を知っているかは乱数で決まるので、すべて知っていることにする。
// changes で、ほかの思考の項目も変えられる
const paced = (page, think, changes = {}) =>
  page.route("**/config/versus.json*", async (route) => {
    const info = await (await route.fetch()).json();
    for (const preset of info.presets) Object.assign(preset.values, { think, sway: 0, vocabulary: 100, longest: 8, ...changes });
    await route.fulfill({ json: { ...info, showMs: { letter: 0, choice: 0 } } });
  });

// 対戦の設定を開き、{ 項目: 選択肢 } のとおりに選んで始める
async function startVersus(page, choices = {}) {
  await press(page, "open-versus");
  for (const [group, label] of Object.entries(choices)) await choose(page, group, label);
  await press(page, "start-versus");
  await page.locator("#close").click();
}

const players = (page) => page.locator("#players li");
const myTurn = (page) => expect(page.locator("#pass")).toBeEnabled();

test("CPU と1手ずつ交代し、それぞれに得点が入る", async ({ page }) => {
  await paced(page, 0);
  await open(page, cats);
  await startVersus(page);
  await expect(players(page)).toHaveText(["1番0点", "まつ0点"]);
  await ready(page);
  await makeCat(page);
  await expect(players(page).nth(0)).toHaveText("1番40点");
  await expect(players(page).nth(1)).toHaveText(/^まつ[1-9]\d+点$/);
  await myTurn(page);
  await expect(players(page).nth(0)).toHaveAttribute("aria-current", "true");
  await press(page, "pause", "quit", "yes");
  await expect(page.locator("#ranking summary")).toHaveCount(2);
  await expect(page.locator("#winner")).toHaveText("まつの勝ち");
  // 対戦の得点は、1人の記録に入らない
  await press(page, "to-title");
  await expect(page.locator("#records li")).toHaveCount(0);
  await expect(page.locator("#resume")).toHaveCount(0);
});

for (const control of ["隣と入替え", "置く"])
  test(`CPU 4人だけでも、最後まで進む(${control})`, async ({ page }) => {
    await paced(page, 0);
    await open(page, { ...cats, rules: withDefaults({ control: control === "置く" ? "place" : "swap" }) });
    await page.emulateMedia({ reducedMotion: "reduce" });
    await startVersus(page, { "1席": "CPU", "3席": "CPU", "4席": "CPU" });
    await expect(page.locator("#winner")).toBeVisible({ timeout: 25000 });
    await expect(page.locator("#ranking summary")).toHaveCount(4);
  });

test("CPU の考え方を細かく変えると、開き直しても残り、性格の値に戻せる", async ({ page }) => {
  await open(page, cats);
  await press(page, "open-versus", "mind-2");
  await choose(page, "性格", "名人");
  await page.locator("#group-ahead summary").click();
  await page.locator("#param-depth").fill("4");
  await expect(page.locator("#group-ahead summary")).toHaveText("先読み(変更1)");
  await press(page, "close-mind");
  await expect(page.locator("#mind-2")).toHaveText("性格 名人(変更1)");
  await page.reload();
  await press(page, "open-versus", "mind-2");
  await expect(page.locator("#param-depth")).toHaveValue("4");
  await press(page, "reset-mind", "close-mind");
  await expect(page.locator("#mind-2")).toHaveText("性格 名人");
});

test("1人では始められない", async ({ page }) => {
  await open(page, cats);
  await press(page, "open-versus");
  await choose(page, "2席", "なし");
  await expect(page.locator("#start-versus")).toBeDisabled();
  await expect(page.getByText("2人以上にしてください")).toBeVisible();
});

test("人どうしで、付けた名前で交代し、全員がパスすると引き分け", async ({ page }) => {
  await open(page, cats);
  await press(page, "open-versus");
  await page.getByLabel("1席 名前").fill("はな");
  await press(page, "close");
  await startVersus(page, { "2席": "人" });
  await expect(page.locator("#message")).toHaveText("はなの番です");
  await press(page, "pass");
  await expect(page.locator("#message")).toContainText("まつの番です");
  await press(page, "pass");
  await expect(page.locator("#winner")).toHaveText("引き分け");
  await press(page, "again");
  await expect(page.locator("#message")).toHaveText("はなの番です");
});

test("パスを「なし」にするとボタンが消え、単語を知らない CPU も手を打ち、開き直しても残る", async ({ page }) => {
  await paced(page, 0, { vocabulary: 0, easyWords: 0 });
  await open(page, cats);
  await startVersus(page, { パス: "なし" });
  await expect(page.locator("#hint")).toBeEnabled();
  await expect(page.locator("#pass")).toHaveCount(0);
  await ready(page);
  await makeCat(page);
  await expect(players(page).nth(1)).toHaveText(/^まつ[1-9]\d+点$/);
  await expect(page.locator("#hint")).toBeEnabled();
  await page.reload();
  await press(page, "resume");
  await expect(page.locator("#hint")).toBeEnabled();
  await expect(page.locator("#pass")).toHaveCount(0);
  await press(page, "pause", "to-title", "open-versus");
  await expect(page.getByRole("group", { name: "パス" }).getByLabel("なし", { exact: true })).toBeChecked();
});

test("CPU が考えている間に中断でき、続きから遊ぶと、その番から始まる", async ({ page }) => {
  await paced(page, 1500);
  await open(page, cats);
  await startVersus(page);
  await press(page, "pass");
  await expect(page.locator("#message")).toContainText("まつが考えています");
  await press(page, "pause");
  await page.waitForTimeout(2000);
  await press(page, "to-title", "resume");
  await expect(players(page).nth(1)).toHaveText("まつ0点");
  await expect(page.locator("#message")).toHaveText("まつが考えています");
  await myTurn(page);
  await expect(players(page).nth(1)).not.toHaveText("まつ0点");
});

test("1手の時間が切れると、次の人に回る", async ({ page }) => {
  await page.route("**/config/versus.json*", async (route) => {
    const info = await (await route.fetch()).json();
    info.defaults.turnSeconds = 1;
    info.choices.turnSeconds = [1];
    await route.fulfill({ json: info });
  });
  await open(page, cats);
  await startVersus(page, { "2席": "人" });
  await ready(page);
  await expect(page.locator("#message")).toContainText("1番は時間切れです");
  await expect(players(page).nth(1)).toHaveAttribute("aria-current", "true");
});

for (const control of ["trace", "swap", "place"])
  test(`いつもの大きさの盤面は、対戦でもスクロールせずに収まる(${control})`, async ({ page }) => {
    await open(page, { ...cats, rules: withDefaults({ control }) });
    await startVersus(page, { "2席": "人", "3席": "人", "4席": "人" });
    const [shown, whole] = await page.locator("#view").evaluate((view) => [view.clientHeight, view.scrollHeight]);
    expect(whole).toBeLessThanOrEqual(shown);
    const { height } = page.viewportSize();
    expect(await page.evaluate(() => document.documentElement.scrollHeight)).toBeLessThanOrEqual(height);
  });

test("語数と補充を得点の段から出し、得点を2行にしても、対戦の画面に収まる", async ({ page }) => {
  await open(page, cats);
  await press(page, "open-prefs");
  for (const [part, name, label] of [["counts", "place", "盤面の下"], ["score", "rows", "2行"]]) {
    await page.locator(`#display-${part} summary`).click();
    await page.locator(`#${part}-${name}`).getByLabel(label, { exact: true }).check();
  }
  await press(page, "close");
  await startVersus(page, { "2席": "人" });
  await expect(page.locator("#message")).toHaveText("1番の番です");
  expect(await page.locator("#message").evaluate((message) => message.offsetHeight)).toBe(66);
  await expect(page.locator("#counts")).toContainText("補充 残り30個");
  expect(await page.evaluate(() => document.documentElement.scrollHeight)).toBeLessThanOrEqual(page.viewportSize().height);
});
