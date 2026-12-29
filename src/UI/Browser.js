// Browser.purs から呼ぶ、ブラウザの機能。
//
// PureScript の Effect は、呼ぶと実行される引数なしの関数になる。そのため、どの関数も
// 引数を1つずつ受け取り、最後に () => { … } を返す。
//
// このファイルは output/UI.Browser/ に写されるので、そこからも届く道筋で書く
import { render } from "../../src/UI/Synth.js";

export const isHidden = () => document.visibilityState === "hidden";

// ------------------------------------------------------------- ファイルの読み込み

// 中身の印。vite.config.js が入れる。ビルドせずに動かすテストにはない
const marks = typeof FILE_MARKS === "undefined" ? {} : FILE_MARKS;

export const marked = (path) => (marks[path] ? `${path}?v=${marks[path]}` : path);

const renewing = "kotobatsunagi.renewing";

export const renew = () => {
  try {
    if (!navigator.onLine || sessionStorage.getItem(renewing)) return false;
    sessionStorage.setItem(renewing, "1");
  } catch {
    return false;
  }
  location.reload();
  return true;
};

export const renewed = () => {
  try {
    sessionStorage.removeItem(renewing);
  } catch {}
};

export const addressOf = (path) => new URL(path, document.baseURI).href;

// 持っている間は、CSS で同じ URL を使っても通信が起きない
const pictures = [];
export const keepPictures = (addresses) => () => {
  for (const address of addresses) {
    const picture = new Image();
    picture.src = address;
    pictures.push(picture);
  }
};

// ------------------------------------------------------------- 意味の欄を測る

// 見えない写しを欄に入れ、はみ出さないかを見る
export const fits = (word) => (lines) => () => {
  const probe = document.createElement("div");
  probe.className = "meaning probe";
  for (const line of lines) probe.appendChild(document.createElement("p")).textContent = line;
  word.append(probe);
  const inside = probe.scrollHeight <= probe.clientHeight;
  probe.remove();
  return inside;
};

export const letterFonts = () => document.fonts;

// ------------------------------------------------------- 盤面を動かす、拡大する

// 2本目より後の指ではないか
export const isPrimary = (event) => event.isPrimary !== false;

// 動いている途中の行き先。続けて押したときに、残りの動きを捨てずに足す
let goal;
const forgetGoal = () => {
  clearTimeout(goal?.timer);
  goal = undefined;
};

// 選びかけの駒を手放させる
const letGo = (view) => view.dispatchEvent(new Event("pointercancel", { bubbles: true }));

// 駒の今の大きさと、拡大と縮小の限り(px)。base は、拡大も縮小もしていないときの大きさ。
// 縮小は、盤面の全体が見えるか、最小の大きさになるまで。始めから全体が見えていれば、それより小さくはしない
const tileSizes = ({ zoomMinTilePx, zoomMaxTilePx }, view) => {
  const style = getComputedStyle(view);
  const columns = Number(style.getPropertyValue("--columns"));
  const rows = Number(style.getPropertyValue("--rows"));
  const now = view.querySelector("#board").getBoundingClientRect().width / columns;
  const base = now / Number(style.getPropertyValue("--zoom"));
  const width = view.offsetWidth - parseFloat(style.paddingLeft) - parseFloat(style.paddingRight);
  const height = view.offsetHeight - parseFloat(style.paddingTop) - parseFloat(style.paddingBottom) + arrowRoom(view)();
  const whole = Math.min(width / columns, height / rows);
  return { now, base, least: Math.min(base, Math.max(zoomMinTilePx, whole)), most: Math.max(base, zoomMaxTilePx) };
};

// 矢印のボタンを出すために、枠を低くしている分(px)
export const arrowRoom = (view) => () => parseFloat(getComputedStyle(view).getPropertyValue("--pan-room"));

// まだ縮小できるか、拡大できるか。1px 未満の違いは、端数の丸め
export const zoomable = (ui) => (view) => () => {
  const { now, least, most } = tileSizes(ui, view);
  return { smaller: now > least + 0.5, larger: now < most - 0.5 };
};

// 駒の大きさを ratio 倍にし、画面の from の下にあった盤面の場所を、to の下へ動かす
const zoomAt = (ui, view, ratio, from, to) => {
  const { now, base, least, most } = tileSizes(ui, view);
  // 画面の向きが変わった後などで限りの外にいるときも、逆の向きへは動かさない
  const size = ratio < 1 ? Math.max(now * ratio, Math.min(now, least)) : Math.min(now * ratio, Math.max(now, most));
  const board = view.querySelector("#board");
  const before = board.getBoundingClientRect();
  forgetGoal();
  view.style.setProperty("--zoom", size / base);
  const after = board.getBoundingClientRect();
  const scale = after.width / before.width;
  view.scrollBy({
    left: after.left + (from.x - before.left) * scale - to.x,
    top: after.top + (from.y - before.top) * scale - to.y,
    behavior: "instant",
  });
  // 枠の中の場所が変わらなくても、見えている範囲は変わる。描き直すよう知らせる
  view.dispatchEvent(new Event("scroll"));
};

// ボタンで、見えている所の真ん中を保って拡大か縮小をする
export const zoomBy = (ui) => (view) => (ratio) => () => {
  const { left, top, width, height } = view.getBoundingClientRect();
  const middle = { x: left + width / 2, y: top + height / 2 };
  letGo(view);
  zoomAt(ui, view, ratio, middle, middle);
};

// 2本の指で、枠の中の盤面を動かし、間を広げるか狭めるかで拡大と縮小をする。1本の指は駒を選ぶのに
// 使うので、ブラウザには任せられない。動かし始めたら、選びかけの駒を手放す
export const followFingers = (ui) => (view) => () => {
  let last;
  const track = (event) => {
    if (event.touches.length < 2) return;
    // ブラウザがページや枠を一緒に動かさないようにする。1本の指でもう動かし始めていると止められない
    const alone = event.cancelable;
    if (alone) event.preventDefault();
    const [a, b] = event.touches;
    const next = {
      x: (a.clientX + b.clientX) / 2,
      y: (a.clientY + b.clientY) / 2,
      // 指が重なっても、割り算ができるようにする
      apart: Math.max(1, Math.hypot(a.clientX - b.clientX, a.clientY - b.clientY)),
    };
    if (last) zoomAt(ui, view, next.apart / last.apart, last, alone ? next : last);
    else letGo(view);
    last = next;
  };
  // 指の数が変わると中点が飛ぶので、測り直す
  const restart = (event) => {
    last = undefined;
    track(event);
  };
  for (const name of ["touchstart", "touchend", "touchcancel"]) view.addEventListener(name, restart, { passive: false });
  view.addEventListener("touchmove", track, { passive: false });
};

// Ctrl(Mac では Command も)を押しながらのホイールで、指している所を保って拡大と縮小をする。
// タッチパッドで2本の指の間を変えたときも、ブラウザは Ctrl とホイールとして知らせる
export const followWheel = (ui) => (view) => () =>
  view.addEventListener(
    "wheel",
    (event) => {
      if (!event.ctrlKey && !event.metaKey) return;
      event.preventDefault();
      // 行の数で知らせるブラウザでは、向きだけを使う
      const amount = event.deltaMode === 0 ? event.deltaY / ui.zoomWheelPx : Math.sign(event.deltaY);
      const pointer = { x: event.clientX, y: event.clientY };
      letGo(view);
      zoomAt(ui, view, ui.zoomStep ** -Math.min(Math.max(amount, -1), 1), pointer, pointer);
    },
    { passive: false },
  );

const smoothly = () => (matchMedia("(prefers-reduced-motion: reduce)").matches ? "auto" : "smooth");

// 見えている幅と高さに対する割合で動かす
export const panBy = (ms) => (view) => (x) => (y) => () => {
  const within = (at, most) => Math.min(Math.max(at, 0), most);
  const from = goal ?? { left: view.scrollLeft, top: view.scrollTop };
  clearTimeout(from.timer);
  goal = {
    left: within(from.left + view.clientWidth * x, view.scrollWidth - view.clientWidth),
    top: within(from.top + view.clientHeight * y, view.scrollHeight - view.clientHeight),
    timer: setTimeout(() => (goal = undefined), ms),
  };
  view.scrollTo({ left: goal.left, top: goal.top, behavior: smoothly() });
};

// 盤面の真ん中を見せる
export const showMiddle = (view) => () =>
  view.scrollTo((view.scrollWidth - view.clientWidth) / 2, (view.scrollHeight - view.clientHeight) / 2);

// 盤面の左上から測った割合(0〜1)の場所が見えていなければ、真ん中に来るように動かす
export const reveal = (view) => (x) => (y) => () => {
  const left = view.scrollWidth * x;
  const top = view.scrollHeight * y;
  const hidden = (at, start, size) => at < start || at > start + size;
  if (hidden(left, view.scrollLeft, view.clientWidth) || hidden(top, view.scrollTop, view.clientHeight))
    view.scrollTo({ left: left - view.clientWidth / 2, top: top - view.clientHeight / 2, behavior: smoothly() });
};

// ---------------------------------------------------------------- 音の準備

let context;
let output;
const buffers = new Map();

// 最初に鳴らすときに用意する。触れられる前に作ると、ブラウザが止めたままにする。
// 音が重なって割れないよう、すべての音を DynamicsCompressor に通す。
const open = () => {
  if (!context) {
    context = new AudioContext();
    output = context.createDynamicsCompressor();
    output.connect(context.destination);
  }
  context.resume();
};

// 同じ音は1度だけ計算し、使い回す。伸ばす長さで波形が変わるのは笛だけ
const bufferOf = ({ instrument, hertz, seconds }) => {
  const length = instrument.kind === "wind" ? seconds : 0;
  const key = `${instrument.id}/${hertz.toFixed(2)}/${length.toFixed(3)}`;
  if (!buffers.has(key)) {
    const samples = render(instrument, hertz, seconds, context.sampleRate);
    const buffer = context.createBuffer(1, samples.length, context.sampleRate);
    buffer.copyToChannel(samples, 0);
    buffers.set(key, buffer);
  }
  return buffers.get(key);
};

// 1音を、when(AudioContext の時刻)に鳴らすよう予約する
const schedule = (target, volume, note, when) => {
  const source = context.createBufferSource();
  const gain = context.createGain();
  source.buffer = bufferOf(note);
  gain.gain.value = volume * note.instrument.gain;
  source.connect(gain).connect(target);
  source.start(when);
};

// 音を出せない環境でも遊べるよう、失敗しても黙って何もしない
const quietly = (run) => () => {
  try {
    run();
  } catch {}
};

// ------------------------------------------------------------------ 効果音

export const playNotes = (playback) => (volume) => (notes) =>
  quietly(() => {
    open();
    const start = context.currentTime + playback.leadSeconds;
    for (const note of notes) schedule(output, volume, note, start + note.at);
  });

// ---------------------------------------------------------------------- 曲

// 流している曲。{ gain: 曲全体の音量, timer: 予約を足すタイマー, playback: 流し方の設定 }
let music;

// 急に切ると雑音が出るので、小さくしてから切り離す
const stop = () => {
  if (!music) return;
  const { gain, timer, playback } = music;
  clearInterval(timer);
  gain.gain.setTargetAtTime(0, context.currentTime, playback.fadeSeconds);
  setTimeout(() => gain.disconnect(), playback.fadeSeconds * playback.fadeTimes * 1000);
  music = undefined;
};

// 曲を順に流し、最後まで行ったら最初に戻る。空の一覧なら止める。
//
// setInterval は遅れることがあり、音を鳴らす時刻には使えない。そこで、少し先までの音を
// 正確な時刻つきで予約しておき、タイマーは予約を足すためだけに使う。
export const playTunes = (playback) => (volume) => (tunes) =>
  quietly(() => {
    stop();
    if (tunes.length === 0) return;
    open();
    const gain = context.createGain();
    gain.gain.value = volume;
    gain.connect(output);
    // 次に予約する音(何曲目の何番目か)と、その曲が始まる時刻
    const next = { tune: 0, note: 0, start: context.currentTime + playback.startSeconds };
    const fill = () => {
      const until = context.currentTime + playback.aheadSeconds;
      for (;;) {
        const { notes, seconds } = tunes[next.tune];
        if (next.note === notes.length) {
          if (next.start + seconds > until) return;
          next.start += seconds;
          next.tune = (next.tune + 1) % tunes.length;
          next.note = 0;
          continue;
        }
        const note = notes[next.note];
        if (next.start + note.at > until) return;
        schedule(gain, 1, note, Math.max(context.currentTime, next.start + note.at));
        next.note++;
      }
    };
    fill();
    music = { gain, playback, timer: setInterval(quietly(fill), playback.checkSeconds * 1000) };
  });

export const setMusicVolume = (volume) => () =>
  music?.gain.gain.setTargetAtTime(volume, context.currentTime, music.playback.changeSeconds);

// 時計ごと止めるので、戻ったときは続きから鳴る
export const followVisibility = () =>
  document.addEventListener("visibilitychange", () => {
    if (!context) return;
    if (document.hidden) context.suspend();
    else context.resume();
  });
