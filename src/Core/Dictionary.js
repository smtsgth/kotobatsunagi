// 約10万語の一覧を調べる、繰り返しの多い計算。1手ごとに何千回も呼ばれるので、JavaScript で書いて速くする。
//
// 文字列の < は、PureScript の比べ方と同じ文字コード順になる。

// 並べ替え済みの list の中で、word 以上になる最初の位置
export const lowerBoundImpl = (list, word) => {
  let low = 0;
  let high = list.length;
  while (low < high) {
    const middle = (low + high) >>> 1;
    if (list[middle] < word) low = middle + 1;
    else high = middle;
  }
  return low;
};

// 前の行以下になっている、最初の行の位置。正しく並んでいれば -1
export const firstDescent = (list) => {
  for (let n = 1; n < list.length; n++) if (list[n - 1] >= list[n]) return n;
  return -1;
};

// 出てくる文字を、重複なしで並べたもの。UTF-16 で2つに分かれる文字は、分かれたまま並ぶ
export const distinctUnits = (source) => {
  const seen = new Uint8Array(0x10000);
  for (let n = 0; n < source.length; n++) seen[source.charCodeAt(n)] = 1;
  const units = [];
  seen.forEach((found, code) => found && units.push(String.fromCharCode(code)));
  return units;
};
