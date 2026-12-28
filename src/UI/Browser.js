// Browser.purs から呼ぶ、ブラウザの機能。
//
// PureScript の Effect は、呼ぶと実行される引数なしの関数になる。そのため、どの関数も
// 引数を1つずつ受け取り、最後に () => { … } を返す。
//
// このファイルは output/UI.Browser/ に写されるので、そこからも届く道筋で書く
import { render } from "../../src/UI/Synth.js";

export const isHidden = () => document.visibilityState === "hidden";

// ------------------------------------------------------------- 絵柄の読み込み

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

// ------------------------------------------------------- 大きな盤面を動かす

// 2本目より後の指ではないか
export const isPrimary = (event) => event.isPrimary !== false;

// 2本の指で、枠の中の盤面を動かす。1本の指は駒を選ぶのに使うので、ブラウザには任せられない。
// 動かし始めたら、選びかけの駒を手放すよう pointercancel を送る
export const panWithTwoFingers = (view) => () => {
  let last;
  const track = ({ touches }) => {
    if (touches.length < 2) return;
    const middle = { x: (touches[0].clientX + touches[1].clientX) / 2, y: (touches[0].clientY + touches[1].clientY) / 2 };
    if (last) view.scrollBy(last.x - middle.x, last.y - middle.y);
    else view.dispatchEvent(new Event("pointercancel", { bubbles: true }));
    last = middle;
  };
  // 指の数が変わると中点が飛ぶので、測り直す
  const restart = (event) => {
    last = undefined;
    track(event);
  };
  for (const name of ["touchstart", "touchend", "touchcancel"]) view.addEventListener(name, restart, { passive: true });
  view.addEventListener("touchmove", track, { passive: true });
};

const smoothly = () => (matchMedia("(prefers-reduced-motion: reduce)").matches ? "auto" : "smooth");

// 動いている途中の行き先。続けて押したときに、残りの動きを捨てずに足す
let goal;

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
