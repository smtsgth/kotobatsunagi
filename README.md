# ことばつなぎ(letterclear)

盤面のひらがなの駒で単語を作り、得点を競うブラウザゲームです。スマホでも PC でも遊べます。PureScript と Halogen で作っています。

**遊ぶ:** https://smtsgth.github.io/letterclear/

- [遊び方](#遊び方)
- [動かし方](#動かし方)
- [値の調整](#値の調整)
- [仕組み](#仕組み)
- [テスト](#テスト)
- [公開](#公開)
- [単語の一覧](#単語の一覧)
- [使っている素材とライセンス](#使っている素材とライセンス)

## 遊び方

### 操作

「ルールの設定」で、3つから選べます。

| 操作 | 単語の作り方 | 最短の長さ | 終わり |
| --- | --- | --- | --- |
| なぞる | 縦横斜めに隣り合う駒をつなぐ。1つずつタップし、最後の駒をもう一度タップしてもよい | 2か3文字を選ぶ | 作れる単語がなくなったとき |
| 自動判定 | 上下左右の隣の駒と入れ替え、縦か横に並べる。落ちてきた駒で並んでも、続けて消える | 3文字 | 単語ができる入れ替えがなくなったとき |
| 置く | 手持ちから1つ選んで空きマスに置き、縦か横に並べる | 2か3文字を選ぶ(初期値は3文字) | 手持ちか空きマスがなくなったとき |

「置く」の手持ちは、1個から64個まで選べます(初期値は5個)。「全文字を1個ずつ」を選ぶと、ゲームで使う70種類の駒を1個ずつ持って始めます。

「置く」で駒の補充を「なし」にすると、手持ちの代わりに、好きなひらがなを選んで置けます。置ける数は、最初の空きマスと同じです。1個で横と縦の2語を作れます。手持ちが「全文字を1個ずつ」のときは、補充が「なし」でも、持っている駒だけを置きます。

### 共通の決まり

- 得点は「文字数の2乗 × 10点」です。2文字で40点、3文字で90点、4文字で160点になります。
- 同じ単語は、1回のプレイで1度だけ使えます。
- 小さい文字は大きい駒で作ります。「き・や・く」で「きゃく」です。「゛」や「゜」の付く文字は別の駒です。
- 横は左から右、縦は上から下に読みます。なぞる操作では、つないだ順に読みます。
- なぞる操作と自動判定では、消えた駒の上の駒が落ち、補充があれば上から新しい駒が入ります。
- 自動判定で続けて消えるのは、1手につき10回までです。残った並びは、駒が動いて作り直されるまで消えません。
- 「つながった駒」を「残す」にすると、単語になった駒は消えず、次の単語にも使えます。なぞる操作と自動判定では、駒が落ちないので補充も使いません。

### 大きな盤面

盤面は、縦と横をそれぞれ4マスから64マスまで選べます。画面に収まらない盤面は、枠の中で動かして見ます。なぞる操作と自動判定では2本の指か矢印のボタン、「置く」では1本の指、PC ではホイールやスクロールバーでも動かせます。

### 単語の意味

単語ができると、盤面の上の欄(好きな文字を置くときは下の欄)にその意味が出ます。判定は読みだけでするので、「はし」なら橋、箸、端のように、同じ読みの語を3つまで並べます。終わった後の「作った単語」の一覧でも、全部の意味を読めます。意味のデータがない語では、漢字などの書き方だけを出します。

### 選べるもの

- **ルールの設定:** 操作、制限時間、駒の補充、盤面の大きさ、盤面の形(長方形、凸、凹、でこぼこ)、つながった駒が消えるか残るか、「置く」の手持ち、単語の最短の長さ、ヒントの回数。補充の「無制限」は、制限時間があるときだけ選べます。
- **設定:** 効果音の入と切、曲(10曲を順に流す、1曲だけ、切)、それぞれの音量、駒の柄(5種類と取り混ぜ)、盤面の柄(6種類)、背景(濃い色が11種類、明るい色が5種類)、記録の消去。

記録はルールの組み合わせごとに上位5回まで残ります。途中のプレイは、次に開いたときに続けられます。記録、途中のプレイ、設定は、遊んでいる端末のブラウザの中だけに保存し、外には送りません。

## 動かし方

Node.js 22.12 以上が必要です。PureScript のコンパイラーなども `npm ci` で入ります。

```sh
npm ci
npm run dev      # 開発サーバー。表示された URL を開く
npm run build    # dist/ に公開用のファイルを作る
```

`npm run dev` の間に PureScript のファイルを変えたら、別の端末で `npx spago build` を実行すると画面に反映されます。CSS と JSON は保存するだけで反映されます。

| コマンド | すること |
| --- | --- |
| `npm test` | ルール、設定、譜面のテスト |
| `npm run e2e` | 実際のブラウザで動かすテスト。先に `npm run build` が必要 |
| `npm run format` | PureScript の整形。`npm run format:check` は確かめるだけ |
| `npm run simulate -- trace 100` | 自動で100回遊び、手数と得点を測る |
| `npm run dict -- small_lex.csv core_lex.csv` | 単語の一覧を作り直す |
| `npm run meanings -- wnja-2.1.xml small_lex.csv core_lex.csv` | 単語の意味の一覧を作り直す |
| `npm run font` | 画面の文字のフォントを作る。`dev` と `build` の中でも動く |
| `npm run icon` | `favicon.svg` から PNG のアイコンを作り直す |

`npm run simulate` には、続けて最初の種、形、大きさ、補充の数を書けます。形は `shapes` の `id` か `rectangle`、大きさは `choices.board.presets` の番号(0から)です。例: `npm run simulate -- swap 100 1 bumpy 2 30`

## 値の調整

数値、文言、音、絵は、コードから分けて次の場所に置いています。

| 場所 | 入れるもの |
| --- | --- |
| `public/config/*.json` | ルール、駒、動き、文言、音、背景と、盤面と駒の柄の一覧 |
| `public/backgrounds/`、`public/surfaces/`、`public/designs/` | 背景、盤面、駒の柄の絵(SVG) |
| `src/theme.css` | 色、余白、書体 |
| `src/messages.json` | 設定を読めないときに出す文 |
| `src/constants.json` | 乱数の計算に使う数と、保存する場所の名前 |
| `src/decor/` | 題名の木札と組紐、ボタン、盤面の金具の絵(SVG) |
| `public/dict/`、`dict/` | 単語の一覧、除外する語、単語の意味 |

`src/messages.json` と `src/constants.json` は、通信に失敗しても使えるよう、ビルドで中に入れます。**`src/constants.json` は、公開した後は変えないでください。** `random` を変えると途中のプレイの補充が変わり、`noise` を変えると音が変わり、`storage` を変えると、保存してある記録や設定が見つからなくなります。`before` は、後から足したルールの設定の、足す前の値です。古い保存を読むのに使います。

`public/config/` の JSON は、変えても PureScript の再コンパイルが要りません。書き間違えると、ゲームは始まらず、ファイル名と項目名が画面に出ます。

### `rules.json` 遊びの決まり

| 項目 | 意味 |
| --- | --- |
| `defaults` | ルールの設定の初期値。どれも `choices` の中から選ぶ |
| `choices` | ルールの設定で選べる値。`timeLimitSeconds` の `null` は制限なし、`refill` と `hints` の `"unlimited"` は無制限、`shape` の `null` は長方形 |
| `choices.board` | 縦と横のマスの数。`least` から `most` まで選べ、`presets` はすぐに選べる大きさ |
| `choices.place` | 「置く」だけの設定。`minWordLength` は最短の長さ、`mostHand` は手持ちの上限、`hands` はすぐに選べる手持ち(`"all"` は全文字を1個ずつ) |
| `choices.keep` | 単語になった駒を残すか |
| `shapes` | 盤面の形。`drawings` に、上の段から `/` で区切り、マスを `#`、欠けた所を `.` で描く。描いていない大きさは、収まる中で最も大きい絵を引き伸ばす。`choices.board.least` の大きさに収まる絵が1つ要る |
| `modes.trace.hintLetters` | なぞる操作のヒントで光らせる、最初の文字の数 |
| `modes.swap.minWordLength` | 自動判定の最短の長さ |
| `modes.swap.maxChain` | 自動判定で、1手につき続けて消える回数の上限 |
| `modes.place.filledRatio` | 始めに駒が置いてあるマスの割合 |
| `modes.place.lettersPerGap` | 好きな文字を置ける数。最初の空きマス1つ当たり |
| `maxWordLength` | 単語の最長の長さ |
| `score` | 得点。文字数の `exponent` 乗に `coefficient` を掛ける |
| `allowRepeatedWords` | 同じ単語を何度も使えるか |
| `recordCount` | ルールの組み合わせごとに残す記録の数 |
| `dealAttempts` | 自動判定で、条件に合う始めの盤面を探す回数の上限 |
| `countLimit` | 残りの手を数えるのをやめる数。大きな盤面で1手ごとに待たせないため |

### `tiles.json` 駒

| 項目 | 意味 |
| --- | --- |
| `tiles` | 駒の文字と出やすさ。`weight` は、単語の一覧に出てくる回数を使っている |
| `keyboard` | 好きな文字を選ぶ一覧の並び。`・` は何も置かない |
| `enlarge` | 小さい文字から大きい文字への対応 |

### `ui.json` 動きと大きさ

| 項目 | 意味 |
| --- | --- |
| `moveMs`、`vanishMs`、`fallMs`、`shakeMs` | 入れ替えや置いた後の間、消える時間、落ちる時間、震える時間(ミリ秒) |
| `tickMs`、`maxTickMs` | 時計を進める間隔と、1回に進める上限(ミリ秒) |
| `minTilePx`、`maxTilePx` | 駒の大きさの下限と上限 |
| `hitRadius` | なぞるときに反応する、マスの中心からの距離。マスの幅に対する比で、0.5 以下 |
| `tracePointsPerCell` | 速くなぞったときに、1マス当たり何点を調べるか |
| `handColumns`、`handRows` | 手持ちの1段に並べる数と、段の数の上限。収まらない分は横に動かして見る |
| `spareCells` | 大きな盤面で、見えている範囲の外側にも描いておくマスの数 |
| `panRatio` | 矢印のボタンで1度に動かす、見えている幅に対する割合 |

### `text.json` 文言

画面に出す言葉です。`{count}` のような部分は値に置き換わります。`figure` で始まる項目は遊び方の図で、`/` で段を分け、`*` は直前の駒を光らせ、`・` は空きマスにします。

### `backgrounds.json`、`surfaces.json`、`designs.json` 背景、盤面、駒の柄

先頭が初期値です。`color` は地の色、`image` は絵の場所です。

| ファイル | ほかの項目 |
| --- | --- |
| `backgrounds.json` | `panel` 文字をのせる板の色、`ink` 文字の色、`button` ボタンの文字の色。明るい背景では、文字を濃い色にする。`image` が `null` なら無地 |
| `surfaces.json` | `line` マスの境の線の色、`rim` 盤面の外側の縁の色。絵は1マスに1枚ずつ敷くので、上下左右がつながるように描く |

足すときは、絵を置いて1行加えます。`id` は選んだものの保存に使うので、後から変えると選び直しになります。

### `sound.json` 音

曲も効果音も、音のファイルを使わず、譜面と音色から計算で作ります。

| 項目 | 意味 |
| --- | --- |
| `volumeSteps` | 音量のつまみの段の数 |
| `musicVolume`、`effectVolume` | つまみを最大にしたときの大きさ(0〜1) |
| `musicStep`、`effectStep` | つまみの初期値 |
| `playback` | 曲の流し方(秒)。`aheadSeconds` は先に予約しておく長さ、`checkSeconds` は予約を足す間隔、`startSeconds` は鳴り始めるまで、`changeSeconds` と `fadeSeconds` は音量の変わり方と止まり方 |
| `tuningHz` | A4 の高さ |
| `instruments` | 楽器の音色。`gain` は大きさ。`kind` は弦(`string`)、笛(`wind`)、皮(`drum`)、木と金属(`struck`)。`params` の意味は `src/UI/Synth.js` に書いてある |
| `effects` | 場面ごとの効果音。`start` 開始、`place` 駒を動かす、`made` 単語ができる、`rejected` 作れない、`hint` ヒント、`over` 終わり |
| `tunes` | 曲。`tempo` は1分間の拍の数、`repeat` は順に流すときに続けて繰り返す回数 |

譜面(`notes`)の書き方:

- `A4:2` は A4 を2拍。長さを省くと1拍。`C#5` や `Eb4` のように半音も書ける
- `A4+E5` は和音、`-` は休み、`|` は読みやすくするための区切り
- 短いパートは、最も長いパートが終わるまで繰り返す。長さがちょうど割り切れないと誤りになる

### 書体

単語の意味は、出てくる漢字が多いので、端末のゴシック体で出します。駒の文字は明朝体、それ以外は丸ゴシックの Zen Maru Gothic です。フォントは大きいので、`tools/font.mjs` が `public/config/` にある文字だけを取り出し、`src/fonts/` に小さなものを作ります。ビルドした後の `dist/config/` だけを書き換えて新しい漢字を足すと、その字は端末の書体で出ます。

## 仕組み

### 全体の流れ

```text
public/config/*.json ─ App.Load ─ Core.Config.Parse ─┐
public/dict/*.txt ─── App.Load ─ Core.Dictionary ───┤
                                                       ▼
index.html ─ Main ─────────────────────────── UI.App(題名、設定、保存)
                                                       │ 始める、続ける
                                                       ▼
指の動き ─ UI.Gesture ─ 1手 ─ UI.Play ─ Core.Game.play ─ Core.Mode.*
                                 ▲                         │
                                 └── 起きたことの一覧 ─────┘
```

遊びの決まり(`Core`)は、画面、時計、ファイルを使わない純粋な関数だけで作っています。1手を渡すと「駒が動いた」「単語が消えた」「落ちて補充された」という出来事の一覧が返り、画面はそれを順に見せます。同じ関数を、画面、テスト、自動プレイが使います。

乱数も状態の一部です。同じ種と設定なら、必ず同じ盤面と補充になります。

### ファイル

| 場所 | 役割 |
| --- | --- |
| `index.html`、`src/Main.purs` | 始まり。設定を読めなければ理由を出す |
| `src/Core/Config.purs` | 設定の型と、選んだ設定から決まること。`Config/Parse.purs` は JSON の読み込みと検査、`Config/Decode.purs` は JSON を項目の場所つきで読む部品 |
| `src/Core/Bundled.purs`、`Bundled.js` | ビルドで中に入れる `messages.json` と `constants.json` の型と読み込み |
| `src/Core/Sound.purs` | 譜面を、鳴らす時刻と高さの一覧に直す |
| `src/Core/Dictionary.purs` | 単語の一覧の読み込みと検索 |
| `src/Core/Meanings.purs` | 作った単語の意味を引く。ファイルは大きいので、`UI.App` がタイトルを出した後に読む |
| `src/Core/Random.purs` | 種から同じ列を返す乱数 |
| `src/Core/Board.purs` | 盤面と、駒の削除、落下、補充 |
| `src/Core/Words.purs` | 盤面から単語を読む。経路の検査、作れる単語の探索、一直線の並び |
| `src/Core/State.purs` | プレイの状態と、どの操作でも同じ処理(始め方、単語の判定、得点、ヒントの選び方) |
| `src/Core/Mode/` | 操作ごとの決まり。`Trace` なぞる、`Swap` 自動判定、`Place` 置く |
| `src/Core/Game.purs` | 操作に応じて `Mode` を呼び分ける入口 |
| `src/Core/Records.purs` | 得点の記録 |
| `src/App/Load.purs`、`Storage.purs` | ファイルの読み込みと、ブラウザへの保存 |
| `src/App/Prefs.purs` | 「設定」で選んだ値と、そこから決まる音量、曲、柄 |
| `src/UI/App.purs` | タイトル、画面の切り替え、保存 |
| `src/UI/Menu.purs` | 「ルールの設定」と「設定」の中身 |
| `src/UI/Play.purs` | プレイ画面の進行。操作への応答、時計、動きと効果音の順番 |
| `src/UI/Play/View.purs` | プレイ画面と結果の見た目、画面が覚えておく値 |
| `src/UI/Gesture.purs` | 指の位置と動きを、駒の選択に直す |
| `src/UI/Panel.purs`、`Text.purs` | 画面の部品と、文の組み立て |
| `src/UI/Browser.purs`、`Browser.js` | 音を鳴らすなど、JavaScript で補うブラウザの機能 |
| `src/UI/Synth.js` | 楽器の波形の計算 |
| `src/theme.css`、`src/style.css` | 色と書体、部品の並べ方と動き |
| `src/Tools/` | 単語の一覧の作成(`Dict`)と自動プレイ(`Simulate`)。`Files` はファイルの読み込みで、テストでも使う |
| `tools/` | フォント、アイコン、単語の意味の一覧を作る |
| `test/`、`e2e/` | ルールのテストと、画面のテスト。どちらも、くり返し使う部品は `Fixture.purs` と `helpers.js` にある。`test/saved/` は、公開した版が実際に保存した文字列 |

### 変えるとき

- **設定の項目を足す:** `Core/Config.purs` の型、`Core/Config/Parse.purs` の `parse…`、JSON、この README の表を直します。
- **操作を足す:** `Control` に足すと、対応が要る場所をコンパイラーが教えます。決まりは `Core/Mode/` に書きます。
- **ルールの設定の項目を足す:** 古い保存と記録が読めるよう、`src/constants.json` の `before` に足す前の値を書き、`Core/Records.purs` の `keyOf` で、その値のときは鍵に入れないようにします。
- **ルールの設定の項目名を変える:** 記録と途中のプレイは項目名を含む形で保存しているので、それまでの保存が読めなくなります。`test/saved/` を読むテストが失敗したら、ファイルではなく変更のほうを見直します。

## テスト

- `npm test` は、小さな盤面で決まりを1つずつ確かめるほか、探索が総当たりと一致すること、同梱の設定と単語の一覧に誤りがないこと、背景と柄の色で文字が読めることを確かめます。
- `npm run e2e` は、幅360pxのスマホと PC の画面で、操作、中断、保存、音、設定を確かめます。別に用意した Chromium を使うときは `CHROMIUM_PATH` に場所を書きます。
- GitHub では、プルリクエストと main で同じテストを動かします(`.github/workflows/check.yml`)。

`spago build` は、2回目以降は変わっていないファイルの警告を出しません。GitHub で警告が誤りになったときは、`output/` を消してビルドし直すと手元でも出ます。

## 公開

main に入ると、GitHub Actions がテストとビルドをして、`dist/` を GitHub Pages に出します。リポジトリの Settings → Pages → Build and deployment の Source は「GitHub Actions」にしておきます。「Deploy from a branch」では、ビルド前のファイルが出てしまい、ゲームは動きません。

リポジトリ名の下(`/letterclear/`)に置く前提なので、別の場所に置くときは `vite.config.js` の `base` を変えます。

## 単語の一覧

`public/dict/words.txt` は約10万語です。[SudachiDict](https://github.com/WorksApplications/SudachiDict) core の普通名詞の読みから、2〜8文字のひらがなで書けるものを取り出しました。1行に1語で、文字コード順に並べます。

- `public/dict/easy.txt` は、ヒントで先に選ぶやさしい語です。手で選んでいます。
- `dict/exclude.txt` は、一覧に入れない差別的または性的な語です。
- `dict/source.json` は、元の CSV のどの列を見るかの設定です。

除外する語を足したときや、辞書の版を変えるときは、SudachiDict の `small_lex.csv` と `core_lex.csv` を用意して作り直します。

```sh
npm run dict -- small_lex.csv core_lex.csv
```

最後に出る文字ごとの回数は、`tiles.json` の `weight` に使います。続けて、次の意味の一覧も作り直します。

### 単語の意味

`public/dict/meanings.txt` は、1行に1語の「読み 書き方:意味/書き方:意味」です。次の順で決めます。

1. `dict/meanings.txt` に手で書いた意味。やさしい語はすべてここにあります。
2. [日本語 WordNet](https://github.com/bond-lab/wnja) 2.1 の名詞の定義。約2万4千語。英語の辞書からの訳が元なので、不自然なものや、ふつうの意味と違うものもあります。
3. SudachiDict にある書き方だけ。約7万7千語。

意味がおかしい語は、`dict/meanings.txt` に1行足すと、そちらが優先されます。CSV の列、並べる語の数、使わない定義の言葉は `dict/meanings.json` にあります。日本語 WordNet の `wnja-2.1.xml` は、[配布元](https://github.com/bond-lab/wnja/releases)の `wnja-2.1.tar.xz` に入っています。

```sh
npm run meanings -- wnja-2.1.xml small_lex.csv core_lex.csv
```

## 使っている素材とライセンス

- 単語の一覧: SudachiDict(Apache License 2.0)。加工の内容は [NOTICE](NOTICE) にあります。
- 単語の意味: 日本語 WordNet(NICT、Francis Bond ほか。[ライセンス](public/dict/LICENSE-wnja.txt))と、このゲームのために書いたもの
- 画面の書体: Zen Maru Gothic(SIL Open Font License 1.1)
- 曲: 「さくらさくら」は日本古謡、ほかの9曲はこのゲームのために作ったもの
- 絵と効果音: このゲームのために作ったもの

このリポジトリのコードのライセンスは、まだ決めていません。
