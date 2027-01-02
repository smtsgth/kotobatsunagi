// 盤面から単語を探す、繰り返しの多い計算。CPU が1手ごとに何万回も使うので、JavaScript で書いて速くする。
//
// 盤面は letterAt(列, 段) で読む。駒のない所と盤面の外は空の文字列になる。
// tree は Core.Dictionary の木を返す関数で、木の根の節は 0。読む向き steps は Core.Words が渡す。

// pos からその向きに、途切れるか most 個になるまで並んだ文字を返す関数。
// 逆向きにも読む設定では同じ所を2度使うので、1度読んだら覚えておく
const runs = (letterAt, pos, most) => {
  const known = [];
  return (column, row) => {
    const key = (column + 1) * 3 + row + 1;
    if (known[key] === undefined) {
      const letters = [];
      for (let n = 1; n <= most; n++) {
        const letter = letterAt(pos.column + column * n, pos.row + row * n);
        if (letter === "") break;
        letters.push(letter);
      }
      known[key] = letters;
    }
    return known[key];
  };
};

// 1つの駒から8方向へ、辞書の語の続きになる間だけ伸ばす深さ優先探索。
// 見つけた順(短いものが先、列と段の小さい隣が先)に並べる
export const searchImpl = (tree, range, accept, letterAt, start) => {
  const { follow, isWord, goesOn } = tree();
  const found = [];
  const path = [];
  const extend = (before, prefix, column, row) => {
    const letter = letterAt(column, row);
    if (letter === "") return;
    const node = follow(before, letter);
    if (node < 0) return;
    for (const passed of path) if (passed.column === column && passed.row === row) return;
    const word = prefix + letter;
    path.push({ column, row });
    if (path.length >= range.min && isWord(node) && accept(word)) found.push({ word, path: path.slice() });
    // 枝のない節からは伸ばさない
    if (path.length < range.max && goesOn(node))
      for (let x = column - 1; x <= column + 1; x++)
        for (let y = row - 1; y <= row + 1; y++) if (x !== column || y !== row) extend(node, word, x, y);
    path.pop();
  };
  extend(0, "", start.column, start.row);
  return found;
};

// step の向きに進むと、along は1マスごとに1ずつ増え、across は変わらない。
// 斜めでは1マス進むと内積が2増えるので、割って1にそろえる
const along = (pos, { column, row }) => (pos.column * column + pos.row * row) / (column * column + row * row);
const across = (pos, { column, row }) => pos.row * column - pos.column * row;

// マスに番号を付ける。盤面の周りにも1マスずつ余分に取るので、並びを1文字分はみ出して読んでも、ほかの列に入らない。
// 列と段の2つの数の代わりに番号1つで動けるので、繰り返しの多い計算が速くなる。
//
// - indexOf: 列と段から番号へ
// - posOf: 番号から列と段へ
// - strideOf: 1文字進むごとに番号がいくつ増えるか
const numbering = ({ columns, rows }) => {
  const height = rows + 2;
  return {
    count: (columns + 2) * height,
    indexOf: ({ column, row }) => (column + 1) * height + row + 1,
    posOf: (index) => ({ column: ((index / height) | 0) - 1, row: (index % height) - 1 }),
    strideOf: ({ column, row }) => column * height + row,
  };
};

// cells のどれかを通る、辞書にある単語を1つずつ visit に渡す。渡すのは、向きの番号、始まりのマス、長さ、木の節。
// マスは numbering の番号で表し、strides は読む向きごとの strideOf。
// 節は単語ごとに1つに決まるので、文字列の代わりに使える。
//
// cells を2つ以上通る単語は、読み始めに最も近いマスの番で1度だけ見つける。
// そのため、cells のマスから手前へさかのぼるときは、touched(cells に含まれるか)のマスの前で止まる。
//
// 手前のマスが前と同じ(still)なら、そこから読んだ単語の続きが cells のマスに届くかは、前に調べた長さ(reach)で分かる。
// 届かない読み始めは、読まずに飛ばす
const crossing = ({ follow, isWord }, { min, max }, strides, { read, still, reach }, cells, touched, visit) => {
  for (let way = 0; way < strides.length; way++) {
    const stride = strides[way];
    for (const cell of cells) {
      if (read(cell) === "") continue;
      // back は、cell の何マス手前から読み始めるか。same は、手前のマスがどれも前と同じか
      let same = true;
      for (let back = 0, start = cell; back < max; back++, start -= stride) {
        if (back > 0) {
          if (touched(start) || read(start) === "") break;
          same = same && still(start);
          if (same && reach(way, start) < back) continue;
        }
        let node = 0;
        for (let length = 1, at = start; length <= max; length++, at += stride) {
          const letter = read(at);
          if (letter === "") break;
          node = follow(node, letter);
          if (node < 0) break;
          // cell まで届かない単語は、cells を通らないので数えない
          if (length > back && length >= min && isWord(node)) visit(way, start, length, node);
        }
      }
    }
  }
};

// 並びの場所。way は向きの番号、track は直線の番号、start はその直線の上での始まり
const located = (way, step, pos, length) => ({ way, track: across(pos, step), start: along(pos, step), length });

// cells のどれかを通る、辞書にある単語と、そのマス。
// steps の向きごとに、段(縦なら列)の小さい順、始まりの早い順、短い順に並べる
export const linesImpl = (tree, { range, steps }, size, letterAt, cells) => {
  const { count, indexOf, posOf, strideOf } = numbering(size);
  const indexes = cells.map(indexOf);
  const touched = new Set(indexes);
  const strides = steps.map(strideOf);
  // 同じマスを何度も読むので、1度読んだら覚えておく
  const letters = new Array(count);
  const read = (index) => {
    if (letters[index] === undefined) {
      const { column, row } = posOf(index);
      letters[index] = letterAt(column, row);
    }
    return letters[index];
  };
  const found = [];
  crossing(tree(), range, strides, { read, still: () => false, reach: () => range.max }, indexes, (index) => touched.has(index), (way, start, length) => {
    const step = steps[way];
    const spots = Array.from({ length }, (_, n) => start + strides[way] * n);
    const path = spots.map(posOf);
    found.push({ ...located(way, step, path[0], length), line: { word: spots.map(read).join(""), path, step } });
  });
  return found
    .sort((a, b) => a.way - b.way || a.track - b.track || a.start - b.start || a.length - b.length)
    .map(({ line }) => line);
};

// 一度に成り立つ並びを選ぶ。lines は located の項目と、単語を見分ける値 word を持つ。
// 並べる順は linesImpl と同じで、長いものを先にする。駒を共有するのは、同じ向きの、同じ直線の上の並びだけ
const choose = (lines) => {
  const chosen = [];
  lines.sort((a, b) => b.length - a.length || a.way - b.way || a.track - b.track || a.start - b.start);
  for (const line of lines) {
    const { word, way, track, start, length } = line;
    const clashes = (one) =>
      one.word === word || (one.way === way && one.track === track && start < one.start + one.length && one.start < start + length);
    if (!chosen.some(clashes)) chosen.push(line);
  }
  return chosen;
};

// 渡された並びから、一度に成り立つものを選ぶ。ways は、読む向きのすべて
export const togetherImpl = (ways, lines) =>
  choose(
    lines.map((line) => {
      const { word, path, step } = line;
      const way = ways.findIndex((one) => one.column === step.column && one.row === step.row);
      return { ...located(way, step, path[0], path.length), word, line };
    }),
  ).map(({ line }) => line);

// 2つのマスを入れ替えたときに、連鎖が止まるまでに起きることを求める関数を、2つ作る。
//
// - made: できる単語を、できる順に並べる
// - left: 連鎖が止まった後の、列ごとの駒の並び。下の段から、そこにある駒が始めにいたマスを並べる。
//   駒のないマスは盤面の外のマス(-1, -1)で表す。何も動かなかった列は空の配列にする
//
// 決まりは Core.Mode.Swap の chain と同じだが、駒の補充はしない。CPU は1手ごとに何千回も試すので、
// 盤面(Board)を作り直さず、「どのマスの駒が、今どこにあるか」の表だけを書き換えて速くする。
//
// - used: もう使えない単語
// - most: 連鎖の回数の上限
// - keep: 単語になった駒を残すか
export const chainedImpl = (tree, { range, steps, most, keep, used }, { size, missing }, letterAt) => {
  const walker = tree();
  const { count, indexOf, posOf, strideOf } = numbering(size);
  const strides = steps.map(strideOf);
  const letters = new Array(count).fill("");
  // 駒のあるマスは自分の番号、ないマスは 0。番号 0 は盤面の外なので、駒とは重ならない
  const start = new Int32Array(count);
  for (let column = 0; column < size.columns; column++)
    for (let row = 0; row < size.rows; row++) {
      const index = indexOf({ column, row });
      letters[index] = letterAt(column, row);
      if (letters[index] !== "") start[index] = index;
    }
  const lacking = new Uint8Array(count);
  for (const pos of missing) lacking[indexOf(pos)] = 1;
  const spent = used.map((word) => walker.follow(0, word));

  // now[マス] は、そこにある駒が始めにいたマス。試すたびに start から写し直す
  const now = new Int32Array(count);
  const read = (index) => letters[now[index]];
  const isMoved = (index) => now[index] !== index;
  // 始めの盤面で、そのマスからその向きに、辞書の語の続きになる間だけ読んだ文字数。0 はまだ調べていないこと。
  // 駒のあるマスなら1文字は必ず読むので、0 とは重ならない
  const reached = new Uint8Array(count * strides.length);
  const reach = (way, index) => {
    const key = way * count + index;
    if (reached[key] === 0) {
      let length = 0;
      for (let node = 0, at = index; length < range.max && letters[at] !== ""; at += strides[way], length++) {
        node = walker.follow(node, letters[at]);
        if (node < 0) break;
      }
      reached[key] = Math.max(1, length);
    }
    return reached[key];
  };
  const grid = { read, still: (index) => now[index] === index, reach };
  // 最後に駒が変わったのは何回目か。turn は試すたびに続きから数えるので、印を消さなくてよい
  const stamps = new Int32Array(count);
  let turn = 0;
  const isTouched = (index) => stamps[index] === turn;

  // 並びのマスと、そのどれかが条件に当てはまるか
  const spotsOf = ({ way, first, length }) => Array.from({ length }, (_, n) => first + strides[way] * n);
  const some = (first, stride, length, test) => {
    for (let n = 0; n < length; n++) if (test(first + stride * n)) return true;
    return false;
  };

  // 単語の駒を消し、その列の上の駒を落とす。駒が変わったマスを返す
  const settle = (cleared) => {
    for (const index of cleared) {
      now[index] = 0;
      stamps[index] = turn;
    }
    const changed = [];
    for (const column of new Set(cleared.map((index) => posOf(index).column))) {
      const bottom = indexOf({ column, row: 0 });
      const top = bottom + size.rows;
      // to は、次の駒が落ち着くマス。欠けは通り抜ける
      let to = bottom;
      for (let from = bottom; from < top; from++) {
        if (now[from] === 0) continue;
        while (lacking[to]) to++;
        if (from !== to) {
          now[to] = now[from];
          now[from] = 0;
          stamps[to] = turn;
          stamps[from] = turn;
        }
        to++;
      }
      for (let index = bottom; index < top; index++) if (isTouched(index)) changed.push(index);
    }
    return changed;
  };

  const made = (a, b) => {
    let cells = [indexOf(a), indexOf(b)];
    const [one, other] = cells;
    now.set(start);
    if (start[one] === 0 || start[other] === 0) return [];
    now[one] = other;
    now[other] = one;
    turn++;
    for (const index of cells) stamps[index] = turn;
    const gone = new Set(spent);
    const words = [];
    // 動いた駒を通る、まだ使える単語の並び。word は木の節、first は始まりのマス
    let lines = [];
    const add = (way, first, length, node) => {
      // 1つも動いていない並びは、手を打つ前からあったものなので数えない
      if (!gone.has(node) && some(first, strides[way], length, isMoved))
        lines.push({ ...located(way, steps[way], posOf(first), length), word: node, first });
    };
    for (let round = 0; round < most; round++) {
      // 駒が変わったマスを通る並びだけを読み直す
      lines = lines.filter(({ word, way, first, length }) => !gone.has(word) && !some(first, strides[way], length, isTouched));
      crossing(walker, range, strides, grid, cells, isTouched, add);
      const chosen = choose(lines);
      if (chosen.length === 0) break;
      const cleared = chosen.flatMap(spotsOf);
      for (const line of chosen) {
        words.push(spotsOf(line).map(read).join(""));
        gone.add(line.word);
      }
      turn++;
      cells = keep ? [] : settle(cleared);
    }
    return words;
  };
  const left = (a, b) => {
    made(a, b);
    return Array.from({ length: size.columns }, (_, column) => {
      const bottom = indexOf({ column, row: 0 });
      const top = bottom + size.rows;
      if (now.subarray(bottom, top).every((from, n) => from === start[bottom + n])) return [];
      return Array.from(now.subarray(bottom, top), posOf);
    });
  };
  return { made, left };
};

// pos に置く文字を受け取り、そこを通る辞書の単語を1つずつ visit に渡す関数を作る。
// 渡すのは、向きの番号、pos より手前の文字数、長さ、木の節、単語を作る関数。
// 単語の文字列は、要らないことも多いので、頼まれてから作る。周りを読むのは、文字を受け取る前の1度だけ
const landing = ({ follow, isWord }, { range, steps }, letterAt, pos) => {
  // 単語の始め方ごとの、文字の手前までの節と文字、後に続く文字
  const starts = [];
  const reach = runs(letterAt, pos, range.max - 1);
  steps.forEach(({ column, row }, way) => {
    const after = reach(column, row);
    const before = reach(-column, -row);
    for (let length = Math.max(0, range.min - 1 - after.length); length <= before.length; length++) {
      let node = 0;
      let prefix = "";
      for (let n = length - 1; n >= 0 && node >= 0; n--) {
        node = follow(node, before[n]);
        prefix += before[n];
      }
      if (node >= 0) starts.push({ way, node, prefix, count: length, after });
    }
  });
  return (letter, visit) => {
    for (const { way, node: before, prefix, count, after } of starts) {
      let node = follow(before, letter);
      for (let length = count + 1, n = 0; node >= 0; length++, n++) {
        if (length >= range.min && isWord(node)) visit(way, count, length, node, () => prefix + letter + after.slice(0, n).join(""));
        if (length >= range.max || n >= after.length) break;
        node = follow(node, after[n]);
      }
    }
  };
};

// pos に letter を置いたときに、そこを通る単語のすべて
export const spelledImpl = (tree, reading, letterAt, pos) => {
  const land = landing(tree(), reading, letterAt, pos);
  return (letter) => {
    const found = [];
    land(letter, (way, before, length, node, spell) => found.push(spell()));
    return found;
  };
};

// pos に letter を置いたときに、一度に成り立つ単語。used は、もう使えない単語。
// fixed は、letter によらず並んでいて、一緒に成り立つ候補になる単語。pos は通らない。
// マスを渡すと周りを読み、文字を受け取る関数を返す
export const landedImpl = (tree, reading, used) => {
  const walker = tree();
  const gone = new Set(used.map((word) => walker.follow(0, word)));
  const { steps } = reading;
  return (letterAt) => (fixed) => (pos) => {
    const land = landing(walker, reading, letterAt, pos);
    const others = fixed
      .map(({ word, path, step }) => {
        const way = steps.findIndex((one) => one.column === step.column && one.row === step.row);
        return { ...located(way, step, path[0], path.length), word: walker.follow(0, word), spell: () => word };
      })
      .filter(({ word }) => !gone.has(word));
    return (letter) => {
      const lines = others.slice();
      land(letter, (way, before, length, node, spell) => {
        if (gone.has(node)) return;
        const step = steps[way];
        const first = { column: pos.column - step.column * before, row: pos.row - step.row * before };
        lines.push({ ...located(way, step, first, length), word: node, spell });
      });
      return choose(lines).map(({ spell }) => spell());
    };
  };
};

// pos に letter を置いたときに、続きを置けば単語になりうる並びの長さ。向きごとの長さを足したもの
export const growingImpl = (tree, steps, letterAt, vacant, pos) => {
  const { follow } = tree();
  const lines = [];
  const reach = runs(letterAt, pos, Infinity);
  for (const { column, row } of steps) {
    const after = reach(column, row);
    const before = reach(-column, -row);
    const length = before.length + 1 + after.length;
    const next = { column: pos.column + column * (after.length + 1), row: pos.row + row * (after.length + 1) };
    if (length < 2 || !vacant(next)) continue;
    let node = 0;
    for (let n = before.length - 1; n >= 0 && node >= 0; n--) node = follow(node, before[n]);
    if (node >= 0) lines.push({ node, after, length });
  }
  return (letter) => {
    let sum = 0;
    for (const { node: before, after, length } of lines) {
      let node = follow(before, letter);
      for (let n = 0; n < after.length && node >= 0; n++) node = follow(node, after[n]);
      if (node >= 0) sum += length;
    }
    return sum;
  };
};
