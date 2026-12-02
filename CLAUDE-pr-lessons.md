# PR の実例集：まずかった PR と、やり直し後の形

`CLAUDE.md` の「PR と差分の作り方」「テスト」「コミットメッセージ」「設計の原則」の各規則について、実際の PR での例を集めたもの。
やり直しには 2 つの形がある。修正を作り直したもの（#253、#257、#299 / #295 → #338、#334 → #339）と、修正コミットは残して枝を伸ばし、テストやコメントだけを差し替えたもの（#261、#266、#268、#271、#293、#296、#300、#301、#302）。
規則の本体は `CLAUDE.md` にあり、ここは読み物。番号は iijlab/dnsext の PR 番号。
やり直しが進んで「悪い例」の実体が消えたら、該当する項目は削ってよい。

## 差分

### 1 つの PR で 1 つの話題

- #284（DNS-0x20）は「表記を折り畳むサーバへの問い合わせ直し」と「既定値を on にする運用判断」を 1 つの PR にした。「落とせるように別コミットにした」とあるが、運用上の判断は別 PR にする。
- #257（ECDSA の整数を曲線幅に）は、RFC 6605 §4 が対象とする公開鍵と署名に加えて、要求外の秘密鍵ファイルの形式まで変えた。やり直し（bp-rearrange-257）は公開鍵と署名だけ。
- #253 は doctest から外部依存を外す話に、bogus 判定のテスト追加という別の話題を足した。
- #254（ゾーンファイルのパーサの高速化）は、9 つの変更を 10 コミット、+275/-36 で 1 つの PR にした。やり直しは #335（`EString` と `CS'` の除去）、#336（正格化とプラグマ）、#337（字句解析の遅延 IO 化）の 3 本に分けた。

### 差分を最小に

- #253（fillDelegationDS の doctest）は、外部に問い合わせないようにするだけの修正に、応答表を運ぶ ReaderT、noDS / signedDS の 2 表、isBogus 判定を足して +35/-4 になった。やり直し（rearrange-253）は +9/-37。
- #257 は本体 +27 に対しテスト +67（先頭ゼロの鍵 4 本、署名 500 回 × 2 曲線）。やり直しは ECDSA.hs の +10/-3 だけ。
- #254 の `4287b89c` は、`INLINEABLE` に加えて `SPECIALIZE` を 22 行と、そのための `-Wno-orphans` とコメントを足した。PR の説明に「`INLINEABLE` だけの場合と同じ計測値になる」とある。やり直し（#336 の `71ea9b59`）は `INLINEABLE` と `INLINE` だけ。
- scenario-ports（`689974d8`）は、3 回の `freePort` が同じ番号を返すことを直すのに、ポートの範囲と探し方まで変えて +30/-14 になった。やり直し（scenario-ports-redo の `e6e683ec`）は、3 つを同時に bind したまま番号を読む +7/-7。
- #334（捨てた問い合わせの pending を解放する）は、`cacherLogic` と `workerLogic` の本体全体を `flip E.onException (vpDelete inputPendingOp)` で包み、worker の本体 14 行を丸ごとインデントし直して +24/-18 になった。やり直し（#339）は既存の行を動かさず +17/-13。
- #302（NSEC/NSEC3 が証明できないことを証明させない）の修正 2 コミットは、述語 2 つを `NSECxRange` に足して呼ぶだけで、既存コードの差分はエラー文言の 1 行。

### 症状でなく原因を

- #253 の doctest が壊れた原因は、実在ドメイン（mew.org / org.）を例に使い、mew.org が DS を持った日に答えが変わったこと。元の PR は名前を残して応答だけ差し替えた。やり直しは example. / 192.0.2.x に替えて原因を断った。
- #339 は、pending が残る経路を 1 つずつ別コミットにし、本文に「残っていた原因のコミット」を書いた（デコード失敗は `2343e5d1` の受信時登録から、QR ビット付きは `a58950c5`（#275）から、encode 失敗は `c0511701` `1ba282f8` の検査追加から）。#334 は 4 つの経路と例外処理を 1 コミットにし、原因は書いていない。
- #254 の `05b170c8` は、`EString`（バイトごとのエスケープの有無）のメモリを減らすために、リストをフラグに替えた。やり直し（#335）は、`EString` を使う処理そのものが誤り（RFC 9460 Appendix A.1 は、値リストを character-string の復号後に区切る）だったので、`EString` を取り除いた。同じ位置で比べた最大常駐の減少は、17% に対して 30%。

### 例示用の空間

- 上の #253。やり直し後は `example.`、`a.example.`、`192.0.2.1`〜`192.0.2.4`。

### テストのための export と別ファイルのテストを作らない

- #266（RRset の TTL は最小値）は本体 1 行の修正に対して test/RRsetSpec.hs（36 行）を新設し、cabal に追加した。既存の doctest で足りる。
- #303（最上位ビット TTL）と #304（保持上限）は Internal.hs の export を増やし、test/TTLSpec.hs（56 行）と test/MaxCacheTTLSpec.hs（57 行）を新設した。元になった #265 と同じ形。
- #268（verifyRRSIG のワイルドカード）は、使用例として残している API（verifyRRSIG）に 3 件のテストと RSA 鍵定数の括り出しを足した。本体の経路は verifyRRSIGsorted なので意味が薄く、マージ時に全部戻した。
- #293（DS の問い合わせを親へ送る）は、シナリオ `dnsext-scenario/test/parent-ds/` を 7 ファイル新設し、cabal への追加と合わせて 139 行になった。やり直し（fix-parent-ds）は、それを消して `resolveExact` の doctest 11 行に替えた。doctest では見ないこと（応答の AD ビット、キャッシュ後の検証、応答しない委任先）は、消すコミット `126b4f21` の本文に書いてある。
- #295（未署名委任の証明）は、シナリオ `stripped-denial` を 8 ファイル新設し、cabal への追加と合わせて 121 行になった。やり直し（#338）は、`delegationWithCache` の doctest（`ecd2b670`、+24/-1）で見る。
- #300（RSA 公開鍵の大きさ）は `maxRSAKeyBits` を `Internal` から export し、test/RSASpec.hs（64 行、hspec）を新設した。やり直しは export とファイルを外し、`rsaDecodePubKey` の doctest に置いた（`ce3ca190`、`aa143f62`）。
- #301（priming の失敗）は、シナリオ `priming-failed` を 7 ファイル新設した。やり直しは `refreshRoot` の doctest（`aaa3387d`、約 20 行）。全差分 138 → 52。
- #296（ワイルドカードの答えの証拠）は、シナリオ `stripped-proof` を 8 ファイル新設した。やり直しは `cacheAnswer` の doctest（`db3c27fe`、約 30 行）。コード差分 130 → 9。

### 既存モジュールの役割を広げない

- #277（DNS-0x20）は識別子生成のモジュール `DNS.Do53.Id` を「推測されにくい部分の生成元」に広げ、`nextId` を `nextBytes` に一般化して、名前の case を混ぜる処理を同居させた。識別子の話（#274）と 0x20 の話が同じモジュールに混ざった。

### 同じ判定を呼び出し側に散らさない

- #299 と #295 は、「DS が無いことの証明が無ければ bogus」という判定を、呼び出し側の 2 箇所（`ResolveJust.hs` の `queryDS` と、`Delegation.hs` の `delegationWithCache`）に別々に書いた。やり直し（#338）は、どちらも `verifyUnsigned` を通る形に揃えてから、判定を `unsignedDelegationOrNoDataAction` の中の 1 箇所に置いた。
- #334 は、pending からの解放を `logicDenied` の直後に `vpDelete inputPendingOp` として呼び出し側ごとに並べた。やり直し（#339 の `1f486f5a`）は、拒否した問い合わせには応答しないのだから、`logicDenied` の中で pending から外す形にし、呼び出し側の `vpDelete` を消した。

### 部分関数は、その行だけで全域と読める形に

部分関数（`minimum`、`head` など）は、別の行の検査で守られていても、その行だけで全域と読める形に書く。

- #266（RRset の TTL は最小値）の `minimum $ map rrttl rrs` は、数行上の `uncons` による空リストの検査に安全性を頼っていた。マージ時の `f30f2d38` で、`uncons` で得た先頭を初期値にした `foldl' min (rrttl hd) $ map rrttl xs` にした。振る舞いは変わらない。

### 既存の行を動かさない

本体を `do` ブロックや例外処理で包み直してインデントを変える形にせず、足す行と変える行だけが差分に出るようにする。

- #334 は `workerLogic` の本体を `flip E.onException (...) $ do` で包み直し、14 行のインデントが変わった。やり直し（#339）は `logicDenied` の中身と、各経路の 1〜2 行だけを変えた。

## テスト

### doctest への置き換えの型

継続修正で、デーモンを立てるシナリオや別ファイルの hspec を doctest に置き換えた例。どれも「外部テストを落とす → 赤になる doctest → 元の修正」の順に並べ、落とすコミットの本文に、次のコミットで何の doctest に置き換えるかと、シナリオが見ていて doctest では見ないことを書いてある。

- 純粋関数の境界：#300 の `rsaDecodePubKey`。`rsaPubKey eBits nBits` という小さな生成器 1 つで、上限 4096 bit を超える鍵 4 例と、exponent 長に届かない鍵 3 例を作る。hspec（64 行）と export が要らなくなった。
- `ResolveJust` 層：#293 の `resolveExact`（`5d4f08d5`）。`example.` をスタブゾーンに置き、`MonadQuery` の `queryNorec` を差し替えて `a.example.` への委任を返させる。返ってくる委任の `delegationZone` を見るだけで、DS が親に送られることが分かる。11 行。
- `ResolveJust` 層：#301 の `refreshRoot`（`aaa3387d`）。検証済みのルート鍵をキャッシュに置き、`queryNorec` を差し替えて RRSIG の無い `. NS` を返させる。priming だけが失敗し、鍵の生成も署名も要らない。
- `Cache` 層：#296 の `cacheAnswer`（`db3c27fe`）。ED25519 で署名したワイルドカード展開の答えを渡し、NSEC 無しなら ServFail で、その前にキャッシュされないこと（`lookupValidRR` が `Nothing`）、NSEC 付きなら受け入れてキャッシュ、CD なら証拠を求めないことの 3 例。「キャッシュされる前に拒否される」は、シナリオの「2 回目の問い合わせ」より doctest の方が直接見られる。
- 落とすコミットの本文の例（#301 の `bc10e16f`）：

  ```
  次のコミットで refreshRoot の doctest に置き換える。
  clove と bowline を立てて見ていた ". NS" の ServFail と下位ゾーンの AD は、
  その doctest では見ない。
  ```

### 別ファイルのテストが残った例

- #302 の test/NonexistenceSpec.hs（hspec、13 例）は残した。RFC 4035 / 5155 Appendix B の例のビットマップだけを変えて、NSEC/NSEC3 が何を証明できるかを表形式で網羅するもので、関数の使い方を示す doctest とは役割が違う。「別ファイルのテストを新設しない」は、修正箇所の doctest で言えることならそちら、という規則。

## コメントと Haddock

### 経緯はコミットメッセージへ

- #257 の `fixedWidth` の Haddock は、RFC の節、`i2osp` の性質、256 分の 1 の確率、切り詰めが起きない議論で 11 行あった。やり直しは `-- RFC 6605 requires each ECDSA integer to be encoded at curve width.` の 1 行。
- #268 の RFC 4035 §5.3.2 の引用と MUST NOT の説明 6 行は、やり直しで `-- For wildcard case` の 1 行になった。Haddock は「verifyRRSIG は verifyRRSIGsorted の使用例としてのみ存在する」と API の位置づけだけを書く形に。
- #253 の Haddock には「What the parent says is not the internet's to decide any more.」のような段落が 3 つあった。やり直しでは全部無い。
- #277 の `DNS.Do53.Id` 冒頭 Haddock（15 行）、`mixCase`（10 行）、`checkRespM'`（4 行）、#284 の再送箇所（5 行 × 2）。
- #254 の `a85316ed` は、`Control.Monad.Trans.State.Strict` の import に、遅延版でサンクが残る仕組みと実測値（557 MB と 193 MB）を 6 行で書いた。`5b61a11f` は、`parseFile` の Haddock に、遅延させた理由と、エラーの出方の違いを 15 行で書いた。やり直し（#336 の `cf090de0`、#337 の `6fe0295b`）では、どちらも無い。経緯と実測はコミットの本文にある。

### 処理内容ではなく意味を書く

やり直しで直したコメントは、どれも、仕組みや壊れ方の説明をやめて、アプリケーションの言葉での意味を 1〜3 行で書いている。

- どの場合か：#271 の bowline.hs。「`conc []` はすぐ終わるので、monitor 無しで race すると始まる前に終わっていた…」という 7 行は、`c887300a` で次の 2 行になった。分岐が当たる条件を、設定項目の名前で書いている。

  ```haskell
  {- `monitor` is empty,
      when `monitor-stdio` is `False` and `monitor-addrs` is `null`. -}
  ```

- いまの値を選んだ判断：#261 の `maxNSEC3Iterations`。ハッシュの繰り返しの仕組み、実測（860 ms と 0.85 ms）、攻撃の筋書きを書いた 14 行の Haddock は、`2a6bc0a4` で次の 3 行になった（値も 100 から 16 に変えた）。

  ```haskell
  -- | Choose a conservative limit, considering that
  --   <https://datatracker.ietf.org/doc/html/rfc9276#section-3.1>
  --   requires the iteration count to be 0.
  ```

- 何を確かめるか：#261 のテスト。同じ仕組みの説明 6 行は、`dfd7d05b` で `-- Test excessive iteration counts.` の 1 行になった。
- API の位置づけ：#268 の `verifyRRSIG`。ワイルドカードの署名データの組み立て方を説明した Haddock は、`42b77006` で「`verifyRRSIGsorted` の使用例としてのみ存在する。フルリゾルバは正規化済みの RRset を扱うので、その経路には向かない」という位置づけになった。
- 何を求めるか：#338 の `verifyUnsigned`（`926f5b31`）。`-- | Looking for a proof that the delegation to @dom@ has no DS`。`unsignedDelegationOrNoDataAction` を `DS` で呼ぶ、とは書いていない。
- コメントを付けない：#254 の `StateT` の import のコメントは、やり直し（#336）で無くなった。#253 の doctest の段落も、やり直しで無くなった。

- #337 の `refuse`（`DNS.ZoneFile.IO.parseFile`）。下書きのコメントは、壊れ方を順に追い、「ここで force する」という処理内容と、呼び出し側の都合で終わっていた。直した後は、その箇所の意味（エラーを純粋な値に残さず、この関数の IO で上げる）を書いている。

  直す前（下書き）：

  ```haskell
  -- The message can quote tokens of a line not yet lexed, whose lexing
  -- fails: force it here, so the caller catches an exception it can show.
  ```

  直した後（`e1cfd9b1`）：

  ```haskell
  -- When lexing the tokens needed to show a parse error fails, that error is
  -- not left in a pure value: it is raised here, in the IO of this function.
  ```

### 同じコメントを繰り返さない

- #275（応答パケットには答えない）は "A response is not a question, and answering one is how two servers which both do it end up talking to each other..." という段落を、bowline、clove、cacher の 3 箇所にほぼ同文で書いた。1 行で足りる。cacher の 6 行は #339 の `fac4a1fd` で 2 行になった。

### コメントだけの変更は別コミット

コメントだけを直す変更は別のコミットにし、動作が変わらないことを本文に書く。

- #339 の `fac4a1fd`（`shorten the comment on dropping a response`）。本文は「応答を捨てる分岐のコメントを 2 行に縮める。コメントだけの変更で、動作は変わらない。」
- #271 の `c887300a`（`simplify comment.`）、#268 の `42b77006`（`update note for verifyRRSIG`）、#261 の `dfd7d05b`（`simplify note about NSEC3 iterations`）。どれもマージ時に、修正コミットの後ろに積んだ。

## PR の説明

### よい例（人が書いた PR）

- バグの修正：#196（TXT の複数文字列が保たれない）。タイトルが問題そのもので、本文は dig と dug の出力を並べた証拠と、原因になったコミットへのリンクだけ。
- バグの修正：#178（VC の送信スレッドが終わらない）。問題の要約 1 文、`tstats` の出力、終了条件の 3 点。
- バグの修正：#127（DS を補う処理が余計に呼ばれる）。要約、`Fix #126` に当たる 1 行、直ったあとの dug の出力。
- 機能追加：#229（dug の `-f short`）。その機能で動くようになるスクリプトだけ。
- 機能追加：#223（SVCB の表示）。1 行の要約と、Current / New の出力の対比。

### 長すぎた例

- #322、#327（clove の応答の切り詰め）。冒頭 2〜3 行の要約で足りているのに、「どこがどう間違っていたか／どう直したか／どの層／どう確かめたか」の見出しと表が続く。冒頭の要約と、main での再現（`dig` の出力）だけでよい。
- #304（`cache-max-ttl`）。4 点の箇条書きに、変えた関数の一覧と、変えなかったことまで書いてある。要約と、設定の書き方の例だけでよい。

### 根拠の書き方

- #284 のコミット本文に「BIND、NSD、Knot はみな名前をそのまま返す」とあるが、確かめた方法が書かれていない。
- #295 と #299 は、証明が無ければ bogus にする根拠を RFC 4035 Sec 5.2 とした。やり直し（#338 の `b1f6e810`）は、Sec 5.2 が求める DS の問い合わせは行わないことと、bogus にする理由は Sec 3.1.4 に違反した応答であることを、分けて書いている。
- #254 の `668b8344` の本文は、パーサ単体の最大常駐が「327 MB → 189 MB」になるとした。やり直し（#336 の `bb4d56e1`）で同じ順序で計り直すと、240 MB → 232 MB だった。やり直しの本文は、計測環境の違い（Arm の macOS と x86-64 の Linux）と、元の値を「参考」として分けて載せている。

### 積み重ねた PR

- #299（証明の無い DS 不在）の doctest は、#253 のやり直し前の形（`runChild noDS` と ReaderT の応答表）に依存していた。main が rearrange-253 で戻ったあと噛み合わなくなり、やり直し（#338 の `62f67824`）で doctest を作り直した。
- #296 は #295 の上に積んである。概要にその旨と番号を書くのはよい。

## コミットメッセージ

### 件名の接頭辞

- 接頭辞の無い件名：#275 `a response is not a question, and is not answered`、#277 `mixing the case of a query, and checking it comes back (DNS-0x20)`、#285 `read on what somebody typed, and a number which has to fit`。

### 件名の言い回し

- #254 の `4287b89c`：`dnsext-utils: letting the parser combinators be specialised` → やり直し（#336 の `71ea9b59`）：`dnsext-utils: add INLINEABLE to the parser combinators and INLINE to the instance methods`。
- #337 の下書き：`dnsext-utils: parseFile forces what it has to say before failing` → `e1cfd9b1`：`dnsext-utils: evaluate the parse error message before failing in parseFile`。直す前は擬人化した言い回しで、何を評価するのかが件名から分からない。

### 本文

- #257 の本文は英語で、clove での実測ログ、確率計算、無関係な dnsext-do53 のテスト失敗の話まで含む。
- #258 は修正 1 行に対し、実測表とログ付きの英語の本文。
- #271 は修正 1 行に対し、実測ログ付きの英語の本文。コメントはマージ時に `bowline: simplify comment.` で手直しした。
- #337 の `e1cfd9b1` の本文。下書きは、壊れ方の仕組みを順に追っていて、どの変更で生じた問題かが無かった。直した後は、どの変更で生じた問題かと、どう直したかを書いている。

  直す前（下書き）：

  ```
  parse エラーのメッセージは失敗位置から 7 トークンを引用するので、まだ字句解析していない行に届くことがある。その行が字句解析できないと、呼び出し側がメッセージを show した時点で例外が飛び、catch の外に抜ける。
  メッセージを評価してから fail することで、字句解析の例外も parseFile の中で投げられ、呼び出し側は 1 つの例外を捕まえて表示できる。
  ```

  直した後：

  ```
  #254 時点での実装で、遅延 IO のセマンティクスへと変更されたことで、解釈エラー文字列の純粋な文脈で、字句解析エラーが発火してしまう問題が新たに発生した。
  この問題を、字句解析エラーを IO 文脈で発火するようにして修正している。
  ```

### 要求ごとにコミットを分ける

- #302 の修正は、Opus 5 の 1 コミット（英語本文 25 行）だった。マージ時に、RFC 6840 の要求ごとに 2 コミットに分けた。本文はどちらも「無かった検査 / RFC の要求 / 置き場所と使う箇所、通るテスト / 直す検査項目」の 3〜4 行。

  `83c77b5a`（`a NODATA is not proved by an NSEC/NSEC3 with a CNAME or at a delegation`）：

  ```
  NODATA の証明で、問い合わせ型のビットしか見ていなかった。RFC 6840 Sec 4.3 は CNAME ビットの確認を、Sec 4.1 は委任点（NS あり SOA なし）のレコードを DS 以外の不在に使わないことを求めている（どちらも MUST）。
  述語 noDataRefusal を NSECxRange に置き、NSEC と NSEC3 の get_noData と get_wildcardNoData から使う。NonexistenceSpec の NODATA の例がこれで通る。
  F26 F27 F31 F32 を直す。
  ```

  `c82be609`（`a name error is not proved below a delegation point or a DNAME`）：

  ```
  名前不在の証明で、閉包する名前（NSEC では覆うレコードの owner、NSEC3 では closest encloser）のビットマップを見ていなかった。RFC 6840 Sec 4.1 は、委任点（NS あり SOA なし）と DNAME ビットのあるレコードを、その配下の名前の不在に使わないことを求めている（MUST NOT）。
  述語 encloserRefusal を NSECxRange に置き、NSEC の get_nameError と NSEC3 の step_nameError から使う。NonexistenceSpec の名前不在の例がこれで通る。
  F45 F62 を直す。
  ```

### 原因のコミットを書く、到達しない経路を書く

到達しない経路に手を入れるときは、到達しないことと、それでも入れる理由を本文に書く。

- #339 の各コミット。経路ごとに、どの変更から残っていた問題かを書いている。

  `ffad1c0a`（`apply logicDenied to a query that fails to decode`）：

  ```
  応答しない問い合わせを VC セッションの pending に残さないための修正。
  デコードできない問い合わせには応答しないので、拒否した問い合わせとして数え、pending から外す。
  受信した時点で pending に登録するようにした 2343e5d1 から残っていた。
  ```

  `1f486f5a`（`release the pending in logicDenied`）は、到達しない経路に入れる理由を書いている：

  ```
  応答しない問い合わせを VC セッションの pending に残さないための修正。
  拒否した問い合わせには応答しないので、logicDenied で pending から外す。
  workerLogic では拒否の場合には到達しない(API の整理が足りない)が、見た目の違和感を無くすために logicDenied を適用したままにする。
  ```

- #266 の `f30f2d38` は、動作が変わらない書き換えの本文の例。何に頼っていたか、どう書き換えたか、振る舞いは変わらないこと、何が通るか、の 4 点。

### 本文をアプリケーションの言葉で書く

#338 の準備と修正の 4 コミットは、本文を書き直してある。直す前は、関数の引数、戻り値、呼び出し元といった実装の細部と、壊れ方の説明を書いていた。直した後は、コミットの目的、DNS の上での決まり、何に対して何をするかを書いている。

- `b59e9505`（`unsignedDelegationOrNoDataAction does not look at NSEC/NSEC3 without DNSKEY`）

  直す前：

  ```
  DNSKEY が無い（未署名の）ゾーンの応答に NSEC/NSEC3 が付いていると、署名を検証できずに ServerFailure になっていた。
  DNSKEY が無ければ NSEC/NSEC3 を見ずに空のリストを返す。
  ```

  直した後：

  ```
  未署名委任の証明を厳密化する準備。
  厳密化するときのロジックを単純にするために、署名されていないゾーンの場合を分けておく。
  ```

- `926f5b31`（`verifyUnsigned asks for a proof of no DS at a delegation`）

  直す前：

  ```
  参照応答に DS が無いとき、不在の証明を求める型に A を渡していた。型を DS に固定した verifyUnsigned を足して、delegationWithCache から呼ぶ。
  委任点の NSEC/NSEC3 が NODATA を示せるのは DS だけなので、A のままでは正当な未署名の委任でも証明が成り立たない。
  証明が無くても空のリストを返して続けるのは変わらない。失敗にするのは後のコミットで行う。
  ```

  直した後：

  ```
  未署名委任の証明を厳密化する準備。
  OptOutでないゾーンからの未署名委任を証明するときは、DS の不在を証明する。
  証明の厳密化の前に対象を DS へと固定した verifyUnsigned アクションを準備し、委任情報の検査に適用する。
  ```

- `99592839`（`queryDS looks for a proof when the answer has no DS`）

  直す前：

  ```
  queryDS は、親に DS を問い合わせて DS の無い応答が返ると、証明の有無を見ずに子を insecure としていた。
  Delegation の verifyUnsigned を export して呼ぶ。
  証明が無くても空のリストを返して続けるので、この時点では挙動は変わらない。失敗にするのは後のコミットで行う。
  ```

  直した後：

  ```
  未署名委任の証明を厳密化する準備。
  OptOutでないゾーンからの未署名委任を証明するときは、DS の不在を証明する。
  証明の厳密化の前に、TTL 切れの DS を取得し直した結果の検査に verifyUnsigned を適用する。
  ```

- `b1f6e810`（`unsignedDelegationOrNoDataAction is bogus without a proof in a signed zone`）

  直す前：

  ```
  NSEC/NSEC3 が無いときも証明が見つからないときも空のリストを返していたので、DS を抜かれた応答でも子を未署名として受け入れていた。
  署名ゾーン（DNSKEY がある）ではどちらも bogus にし、署名の検証の失敗も ServerFailure から bogus に揃える。
  RFC 4035 Sec 5.2 が求める DS の問い合わせは行わず、Sec 3.1.4 に違反している応答であることを理由に bogus にする。
  ```

  直した後：

  ```
  未署名委任の証明の厳密化のために、OptOutでないゾーンから場合に DS の不在を検査する。
  RFC 4035 Sec 5.2 が求める DS の問い合わせは行わず、Sec 3.1.4 に違反している応答であることを理由に bogus にする。
  NSEC/NSEC3 の署名検証エラーの場合も bogusError に合わせる。
  ```

- 言い換えの対応：「型に A を渡していた／型を DS に固定」→「対象を DS へと固定」、「delegationWithCache から呼ぶ」→「委任情報の検査に適用する」、「queryDS は、親に DS を問い合わせて…」→「TTL 切れの DS を取得し直した結果の検査」、「DNSKEY が無ければ…空のリストを返す」→「署名されていないゾーンの場合を分けておく」。
- doctest を足す 2 コミット（`62f67824`、`ecd2b670`）の本文は直していない。何を見るテストかを DNS の言葉で書いてあり、「この時点では赤になり、次の修正コミットで緑になる」で終わる。

### やり直しの分け方

- rearrange-253 の 3 コミット：`doctest: fillDelecationDS: revert #253 to rearrange` → `doctest: fillDelegationDS: minimum fix for dummy parent` → `doctest: fillDelegationDS: switch to example data`。件名だけで本文なし。
- #338（#299 と #295 のやり直し）の 7 コミット：`revert #299 to rearrange`（本文に、どういう形でやり直すかを 1 行）→ 準備の 3 コミット（本文の 1 行目は「未署名委任の証明を厳密化する準備。」）→ doctest の 2 コミット（本文に「この時点では赤になり、次の修正コミットで緑になる」）→ 修正の 1 コミット。
- fix-parent-ds（#293 のやり直し）：シナリオを消す → doctest を足す（この時点では赤）→ 修正（緑）。
- scenario-ports-redo：`Revert "..."`（本文に、差分が大きすぎたという理由）→ 小さい修正の 1 コミット。
- #339（#334 のやり直し）の 5 コミット：解放を `logicDenied` に移す → デコード失敗の経路 → コメント短縮（動作不変）→ QR ビット付きの経路 → encode 失敗の経路。経路ごとに 1 コミットで、本文に原因のコミットを書く。

### 継続修正の分け方（修正コミットは残す）

修正そのものの形がよく、テストやコメントだけを差し替えた例。元の修正コミットは残し、その前にテストを置き換えるコミットを入れる。

- #293：シナリオ追加（元）→ `drop parent-ds, a doctest takes its place` → `a doctest for which zone a DS query is sent to`（赤）→ 修正（元）。
- #301：シナリオ追加（元）→ `drop priming-failed, a doctest takes its place` → `a doctest for what refreshRoot keeps when priming fails`（赤）→ 修正（元）。
- #296：シナリオ追加（元）→ `verify with a doctest instead of the external test` → `a doctest for a wildcard answer without its witness`（赤）→ 修正 2 本（元の 1 コミットを `nullK` とキャッシュ順序の 2 つに分けた）。
- #300：hspec 追加（元）→ `drop the hspec test ...` → `a doctest for ...`（赤）→ 修正（元）、を 2 つの修正それぞれについて繰り返した 8 コミット。
- #302：hspec 追加（元、残す）→ 修正 2 本（元の 1 コミットを RFC の要求ごとに分けた）。
- #261、#268、#271：修正（元）→ コメントとテストの手直し（1〜2 コミット、本文なしか 1 行）。

## 設計の原則：Norec 以下は「1 回送って 1 回受け取る」だけ

DNS-0x20（#277、#284）は、この原則からずれていたので、巻き戻して作り直した。

元の PR がずれていた点

- `Norec` でクエリ（名前の表記）を書き換えていた。`norec_` が `mixCase_` で名前を混ぜてから Question を組んだ。表記を決めるのは `Norec` を呼ぶ側の役目。
- `Do53Stub` が応答を見て、クエリを変えて同じサーバに送り直していた（#284 の `udpResolver1` / `vcResolver1`）。許されている例外は「同じクエリの TCP フォールバック 1 回」で、クエリを変える再送は当たらない。表記を畳んだ偽の応答 1 つで、同じソケットから小文字の名前で問い合わせ直させることもできた。
- `checkResp` に `mixed :: Bool` を足し、`isJust ractionMixCase` を各所で見ていた。`Do53Stub` が上位の方針を知っていた。
- UDP の `recvAnswer` の「照合に通らないパケットを捨てて受信を続ける」ループ（当時の既知の逸脱で、今は無い）に、`foldedTheCase` の分岐を 1 本足して複雑にした。
- 反復検索のための実装とテスト（`mixCase`、`sameCase`、`newConcurrentMixCase`、`ractionMixCase`、test/MixCaseSpec.hs）を `dnsext-do53` に置いた。do53 はスタブ、DoX、clove でも使われる。
- 根拠の RFC の節を誤っていた。RFC 4343 が出力で名前の表記を保つことを求めているのは 4 節で、#277 と #255 が挙げた 3 節は、比較が大文字小文字を区別しないことを述べている。RFC 5452 に表記を混ぜる話は無い。「表記を保たないサーバの応答を信用しない」のは実装の選択で、DNS-0x20 自体は draft が失効していて RFC ではない。#277 の説明とコメントはその区別を付けていなかった。

やり直しの形

- `revert #284 to rearrange` と `revert #277 to rearrange` で巻き戻してから、3 コミットで作り直した。`dnsext-do53` には手を入れていない。
- `dnsext-iterative: pass an additional condition of TCP fallback to Do53Stub`：準備。TCP に切り替える条件を足す判定関数を、`Norec` を呼ぶ側から `Do53Stub` まで渡す。足す条件はまだ無く、動作は変わらない。
- `dnsext-iterative: mix the letter case of names in queries to authoritative servers`：`queryNorec` の実装（`MonadQuery DNSQuery` のインスタンス）が、`Env` の `mixedCaseQuery_` から質問の名前の表記（`QNameCase`）と判定関数を決めて `Norec` に渡す。足す条件は「応答の質問の名前が送った表記と違う」である。`queryNorec` の引数は増やさない。`Norec` は渡されたものを下に渡すだけで、`Do53Stub` は、渡された表記でクエリを書き、足された条件が真なら同じクエリを同じサーバへ TCP で 1 回送るだけで、条件の意味を知らない。TC ビットの判定と、ID や質問が合わない UDP 応答で TCP に切り替える判定（`casesResp`）は、上から渡さずに `Do53Stub` の中に残した。渡し忘れで抜けてはならない判定だからである。TCP の応答は表記が違っても受け入れる。
- `bowline: add mixed-case-query`：設定項目。既定値は `no` で、`yes` にする運用上の判断は別の PR にする。

### 必要な場所だけに情報を持たせる

- #255 は、質問の名前を受け取った表記のまま応答に書くために、`Domain` に元の表記のラベルの配列を足した。表記が要るのは wire 上の質問の名前だけなのに、全ての名前が表記を持ち、rdata やキャッシュにも表記が残る形になった。#277 は、その `Domain` に混ぜた表記を入れて運んだ。
- やり直しは、`Domain` と `Question` を小文字のままにして、`DNSMessage` に質問の名前の表記（`questionCase`）だけを持たせた。デコードで wire から読み、エンコードで質問の名前に適用する。clove は応答をクエリから作るので変更が無く、bowline は応答にクエリの表記を写す 2 行で済んだ。

## 設計の原則：純粋な値にエラーを残さない

- #254 の `5b61a11f` は、字句解析を遅延させるために、字句解析の失敗を純粋な値の中から `E.throw . userError` で投げた。失敗が型に表れない。やり直し（#337 の `6fe0295b`）は、`unsafeInterleaveIO` の中で `fail` する形にして、字句列が遅延 IO で得られることを明示した。
- #334 は `cacherLogic` と `workerLogic` の本体全体を `E.onException` で包んだ。どの例外を想定しているかが読めない。やり直し（#339 の `0d84351c`）は、起こりうる例外を解析して、応答の encode の純粋エラーだけを `evaluateEncoded` で `E.evaluate` し、`logicDenied` を適用する形にした。他の例外の経路は見つかっていないので捕まえず、PR の説明に「起きた場合は管理していない状態に遷移する。そのログ出力は別で修正する」と残した。encode がエラーを返すように直すまでの暫定であることも、コメントと本文に書いてある。
- 同じ変更で、解釈エラーのメッセージ（純粋な文字列）の中に、字句解析エラーが残るようになった。メッセージを表示する側で例外が飛び、`parseFile` を囲む catch では捕まらない。`e1cfd9b1` は、`refuse` でメッセージを `E.evaluate` してから `fail` し、`parseFile` の IO 文脈でのエラーにした。
