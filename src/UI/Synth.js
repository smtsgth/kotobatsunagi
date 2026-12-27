// 和楽器の音を計算で作る。音のファイルは使わない。
//
// どの関数も (音色, 高さ hertz, 伸ばす秒数 beat, 1秒当たりの点の数 rate) を受け取り、
// 波形(-1〜1)の配列を返すだけで、再生はしない。ブラウザの機能を使わないので Node.js でも動く。
//
// 音色の数値は public/config/sound.json の instruments にある。名前が Time、Delay、Rise で
// 終わるものと、decay、attack、release は秒で書く。seed は、ざらざらした音の種。
// decayRate は、decay 秒の間にどれだけ小さくなるか(5 なら約 1/150)。

import constants from "../constants.json" with { type: "json" };

const { multiplier, increment } = constants.noise;

// ざらざらした音の元。同じ音がいつも同じ波形になるよう、種を決めた乱数を使う
const noise = (seed) => () => {
  seed = (Math.imul(seed, multiplier) + increment) | 0;
  return seed / 2147483648;
};

// 時刻 t(秒)の値を返す関数から、波形を作る
const wave = (rate, seconds, sample) => {
  const out = new Float32Array(Math.ceil(rate * seconds));
  for (let n = 0; n < out.length; n++) out[n] = sample(n / rate, n);
  return out;
};

// 途中で切っても雑音にならないよう、終わりを滑らかに消す
const fadeOut = (out, rate, seconds) => {
  const count = Math.min(out.length, Math.round(rate * seconds));
  for (let n = 0; n < count; n++) out[out.length - 1 - n] *= n / count;
  return out;
};

// 最も大きい所が 1 になるようにそろえる
const normalize = (out) => {
  let peak = 0;
  for (const value of out) peak = Math.max(peak, Math.abs(value));
  if (peak > 0) for (let n = 0; n < out.length; n++) out[n] /= peak;
  return out;
};

// 弦をはじく音(箏、三味線、三線)。Karplus-Strong という方法で、短い雑音を弦の長さの分だけ
// 遅らせて何度も戻すと、弦が震えるように聞こえる。
//   decay: 響く長さ  brightness: 音の明るさ(0〜1)  pluck: はじく位置(弦の端からの割合)
//   drive: 上げると、三味線の「さわり」のように濁る  driveScale: 濁りの効き方  release: 終わりを消す時間
const string = ({ decay, brightness, pluck, drive, driveScale, release, seed }, hertz, _beat, rate) => {
  const period = rate / hertz;
  const random = noise(seed);
  const burst = Math.ceil(period);
  // はじく力。brightness が小さいほど、高い音を丸める
  const excitation = new Float32Array(burst);
  for (let n = 0, last = 0; n < burst; n++) excitation[n] = last += brightness * (random() - last);
  // はじいた位置から弦の端で跳ね返った波が、少し遅れて逆向きに重なる
  const comb = Math.round(period * pluck);
  const out = new Float32Array(Math.ceil(rate * decay));
  // decay 秒で 1/1000(-60dB)になる、1周当たりの減り方
  const loss = 10 ** (-3 / (hertz * decay));
  // 隣と平均する分の遅れ(0.5)を引いて、音の高さを合わせる
  const delay = period - 0.5;
  // 遅れは整数とは限らないので、前後の2点を混ぜて間の値を作る
  const whole = Math.floor(delay);
  const part = delay - whole;
  const at = (n) => (n >= 0 ? out[n] : 0);
  for (let n = 0; n < out.length; n++) {
    const pushed = (excitation[n] ?? 0) - (excitation[n - comb] ?? 0);
    const back = n - whole;
    const early = at(back) * (1 - part) + at(back - 1) * part;
    const late = at(back - 1) * (1 - part) + at(back - 2) * part;
    out[n] = pushed + loss * 0.5 * (early + late);
  }
  normalize(out);
  if (drive > 0) for (let n = 0; n < out.length; n++) out[n] = Math.tanh(out[n] * (1 + drive * driveScale));
  return fadeOut(normalize(out), rate, release);
};

// 息で鳴らす音(尺八、篠笛)。
//   attack、release: 鳴り始めと鳴り終わりの時間  breath: 息の音の大きさ
//   overtone: 2倍音と3倍音の強さ  thirdOvertone: そのうち3倍音の割合
//   vibrato: 揺れの深さ  vibratoHz: 揺れの速さ  vibratoDelay、vibratoRise: 揺れ始めるまでと、深くなるまで
//   scoop、scoopTime: 下からしゃくり上げる深さと時間  puff、puffTime: 吹き始めの強い息とその時間
//   airSmoothing: 息の音の丸め方(0〜1、小さいほど丸い)  toneLevel: 笛の音の大きさ  level: 全体の大きさ
const wind = (
  {
    attack, release, breath, overtone, thirdOvertone, vibrato, vibratoHz, vibratoDelay, vibratoRise,
    scoop, scoopTime, puff, puffTime, airSmoothing, toneLevel, level, seed,
  },
  hertz,
  beat,
  rate,
) => {
  const random = noise(seed);
  let phase = 0;
  let air = 0;
  return wave(rate, beat + release, (t) => {
    const sway = vibrato * Math.min(1, Math.max(0, t - vibratoDelay) / vibratoRise) * Math.sin(2 * Math.PI * vibratoHz * t);
    const bend = -scoop * Math.exp(-t / scoopTime);
    phase += (2 * Math.PI * hertz * (1 + bend + sway)) / rate;
    air += airSmoothing * (random() - air);
    const shape = Math.min(1, t / attack) * (t > beat ? Math.max(0, 1 - (t - beat) / release) : 1);
    const tone = Math.sin(phase) + overtone * Math.sin(2 * phase) + overtone * thirdOvertone * Math.sin(3 * phase);
    return (toneLevel * tone + breath * air * (1 + puff * Math.exp(-t / puffTime))) * shape * level;
  });
};

// 皮を打つ音(太鼓、鼓)。
//   decay: 響く長さ  bend、bendTime: 打った瞬間の高さのずれと、戻る時間。正なら下がり(太鼓)、負なら上がる(鼓)
//   click、clickTime: ばちや手が当たる音の大きさと長さ  release: 終わりを消す時間
const drum = ({ decay, decayRate, bend, bendTime, click, clickTime, release, seed }, hertz, _beat, rate) => {
  const random = noise(seed);
  let phase = 0;
  const out = wave(rate, decay, (t) => {
    phase += (2 * Math.PI * hertz * (1 + bend * Math.exp(-t / bendTime))) / rate;
    return Math.sin(phase) * Math.exp((-decayRate * t) / decay) + click * random() * Math.exp(-t / clickTime);
  });
  return fadeOut(normalize(out), rate, release);
};

// 木や金属を打つ音(拍子木、駒、鈴、鉦)。
//   decay: 響く長さ  partials: 重ねる倍音の数  stretch: 1 から離れるほど、鐘のように濁る
//   click、clickTime: 打った瞬間の音の大きさと長さ  release: 終わりを消す時間
const struck = ({ decay, partials, stretch, decayRate, click, clickTime, release, seed }, hertz, _beat, rate) => {
  const random = noise(seed);
  const out = wave(rate, decay, (t) => {
    let sum = click * random() * Math.exp(-t / clickTime);
    for (let k = 1; k <= partials; k++)
      sum += (Math.sin(2 * Math.PI * hertz * k ** stretch * t) * Math.exp((-decayRate * t * k) / decay)) / k;
    return sum;
  });
  return fadeOut(normalize(out), rate, release);
};

// sound.json の kind と、音を作る関数の対応。足すときは Core/Sound.purs の needed にも足す
const kinds = { string, wind, drum, struck };

// 楽器の1音を波形にする。beat は、音を伸ばす秒数
export const render = ({ kind, params }, hertz, beat, rate) => kinds[kind](params, hertz, beat, rate);
