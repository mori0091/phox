# 手続き機構の実装計画

## ゴールと調査範囲

[仕様](spec.md)を PR #44 後の通常のコンパイル経路で実現する。定義の登録からモジュール間の呼び出し、型推論・特殊化、評価までを同じ経路で扱う。調査した現行 HEAD は `fc5bcf09e49b767e36da9efaa8886b0ab89e7cf3`、旧 PR #43 の先端は `81fded897817d31898fa72f69cb1458c938c77bf`、共通祖先は `cbe1a78599375f19c352930835d240c8fd841aa0`。旧実装の差分は共通祖先からの変更と、現行コードとの対応を調べた。

## 現行コードの経路と統合箇所

| 段階 | コードで確認した事実 | 実装案 |
| --- | --- | --- |
| 字句・構文 | [token.rs](../../../src/syntax/token.rs) は Logos を使い、`!` と `!=` が既存トークン。 [grammar.lalrpop](../../../src/grammar.lalrpop) の `DeclStarlet`、`Atom0`、`ExprBlock`、`PathGlobLeaf` が主な入口。ユニットは専用の `()` トークン。 | `proc` と末尾 `!` の識別子、手続き専用の名前パスを追加。定義は `RawStarlet` と既存ブロック、呼び出しは既存式と共通の引数リストを使う。連続した `x!=y` の tokenization を先に試験し、必要なら識別子トークンの境界処理で既存の演算子を優先する。 |
| submission | [api.rs](../../../src/api.rs) の `run` → `run_mod` → `run_items`。事前検査と [discovery](../../../src/api/discovery.rs) 後に索引と import を組み立てる。discovery は inline AST の複製とファイル由来の AST を収集し、子は [compile_module](../../../src/api/module_compilation.rs) から `run_prepared_items` に進む。公開の式推論入口も `run_items` を呼ぶ。 | ルートと実際に使用する全 discovered AST を索引構築・キャッシュ変更前に検査して属性を付ける。inline の採用側 AST を見落とさない。AST からの入力にも同じ入口の検査を適用する。 |
| 参照解決と登録 | [lexical.rs](../../../src/reference_resolution/lexical.rs) がスコープと候補を、[items.rs](../../../src/reference_resolution/items.rs) と [types.rs](../../../src/reference_resolution/types.rs) が項目・型参照を扱う。[compilation.rs](../../../src/api/compilation.rs) の `source_starlet_ids` と `record_starlet_template` は同名の宣言を occurrence ごとに扱う。 | `Starlet` namespace と既存の import／provider 経路を利用。呼び出しの callee を既存の候補表現に解決し、引数は通常の式として走査。手続き引数のパターンを同一スコープに束縛してから本体を解決する。既存の `*let` の可視性・コンパイル順を基準にする。 |
| 推論から特殊化 | `compile_prepared_items` は resolve／infer／register、solve、`freeze_overload_items`、apply の順。選択の一時状態は `OverloadSiteId` にひも付き、freeze は必要な method head を具象化して保持する。特殊化では [candidate_application.rs](../../../src/api/candidate_application.rs) が候補を照合する。 | `ProcCall` の呼び出し先と全引数、および `Proc` の本体を既存の選択結果の走査へ追加する。callee と呼び出し結果の型を別々に保持し、選択時の候補集合と method head の扱いを継承する。 |
| lowering | [coreir.rs](../../../src/coreir.rs) が式と局所ブロックを変換し、[vmir.rs](../../../src/vmir.rs) が既存 VM コードを生成する。グローバルの値束縛はアクセス時評価。Starlet は推論・特殊化の経路に載る。 | `Proc`／`ProcCall` を特殊化後の AST から Core IR に変換する。定義の登録だけで本体を評価しない。下記の順序を検証する。 |
| ホスト | [repl.rs](../../../src/repl.rs) は入力バッファと EOF 継続判定を持ち、`:load` はソースを通常入力に渡す。[main.rs](../../../src/main.rs) はファイルまたは `-` から読み込み `api::eval` に渡す。 | `:run` は式パーサーを使い、入力の残りを改行も含め保持する。通常 submission とホスト実行は AST で区別し、静的検査とコンパイルを共有する。 |

## 旧 PR #43 の扱い

- `src/syntax/token.rs` の `Proc`／`ProcIdent`、`src/grammar.lalrpop` の手続き識別子パス、import leaf と alias、引数パターンと引数リストは参照できる。旧文法には通常式を右辺に取る `*let foo!` の選択肢と、手続き型の生成規則もある。移植範囲は現行仕様に合う規則に絞る。
- `ExprBody::Proc(Vec<Pat>, Box<Expr>)`／`ProcCall(Box<Expr>, Vec<Expr>)` とその補助処理を参照する。callee を専用の名前に制限する表現も候補。子の `Expr` として保持する場合は、submission で callee の形を制限し、既存の型・オーバーロード属性がその子に残るようにする。
- 旧 `RawType::Proc`／`Type::Proc` と `type_.rs`、`type_context.rs`、`infer.rs` の処理を参照する。引数パターンを局所環境で単相に束縛し、定義型は引数型列と本体の型から組み立てる。呼び出しでは callee の型を `Proc(引数型列, 新しい結果型変数)` と等置する。同アリティのときだけ対応する型を単一化する。現行の型の kind、型変数走査、repr・代入・表示、一般化・具体化、候補照合の全分岐を確認する。
- 旧 `src/resolve/` と旧特殊化の直接移植は対象外。PR #44 後の索引、provider、解決結果の freeze、候補照合とキャッシュへ組み込む。旧 `PureExpr`／`PureStmt`、`ProcBlock`、`proc!` ブロック、`TypeConstraint::Pure`、`Type::is_pure()`、`UnexpectedImpureType`、DynArray と VM・バッファ変更も対象外。

## AST 検査と属性の保持案

- 通常のトップレベル項目は呼び出し禁止で始める。合法な `*let name! = proc(…) {…}` の本体でのみ許容に切り替える。ブロックの文と式、全引数、条件・全分岐、match の全腕、複合式の子は継承し、`Abs` の本体で禁止に戻す。条件付きで実行される枝も静的に検査する。
- 直接 AST では定義名、`Proc` の位置、ブロック本体、callee の識別子パスを検査する。普通の `Var` やパターンとしての手続き名、通常 `let`／`*let`・trait／impl member でのすり抜け、import alias の種別不一致、型注釈・型宣言・trait 型・impl 型に埋め込んだ内部 `Proc` 型を拒否する。型の解析を伴う検査は不要で、入力の名前・ノード形状を確認する。現行 API の parser-equivalent 契約に沿って、解決済みシンボル・候補・型メタデータで規則を迂回できる入力を境界で扱う。bootstrap の内部入力は呼び出し元を監査する。
- 一回の走査でトップダウンの検査、ボトムアップの `Pure`／`Impure` の付与を行う案とする。初期値は未解析を区別し、入力側で与えられた属性を初期検査の根拠にしない。合法な定義の本体の属性は定義を準備する処理と区別する。評価する子が impure なら親も impure とし、`ProcCall` は本体の内容によらず impure とする。
- [expr.rs](../../../src/syntax/ast/expr.rs) の `Clone`、`Repr`、`ApplySubst`、`RenameForPretty` と構造体リテラル、文・宣言の visitor を点検する。現行の `Expr` は `Eq`／`Hash` を derive している。属性を追加した際の等価性・ハッシュの使用先を監査し、異なる解析結果を持つ式の扱いと既存の比較の要件を確認する。新規 AST の初期化と既存 AST の再構築を区別する。
- [apply_trait_impls.rs](../../../src/typesys/apply_trait_impls.rs) はキャッシュヒット時もミス時も `expr.body` を置換する。置換元の属性と置換先のルート属性を合成し、既存の impure と子の属性を維持する。通常の呼び出し先の展開と、呼び出し式全体の属性を区別する。
- [specialization_cache.rs](../../../src/typesys/specialization_cache.rs) のキーは宣言 ID・型、および該当時の trait head。キーは `Expr` のハッシュを利用していない。既存キーを維持し、保存される式が呼び出し場所固有の属性を取り込まないことを確認する。`closed_expr` に手続き引数の束縛スコープと callee／全引数の検査を追加し、型変数・注釈・候補と自由な局所参照の現行条件を維持する。ヒット時の候補と制約の検査、宣言追加時の無効化も維持する。

## 評価順と lowering 案

[VM の run_app](../../../src/vm.rs) は `App f x` で `x` を先に評価する。旧 PR #43 の call は左畳み込みの `App` なので、実引数が右から評価される。旧定義の lambda 生成と call の application 生成はゼロ引数だと両方とも空ループになり、定義が本体そのもの、呼び出しが参照だけになる。旧コードは参照の評価で本体を得る場合があり、空引数でも明示的に起動する境界が表現されない。

提案は Core IR で手続きを既存の lambda の列へ変換し、ゼロ引数を `Lam(_, body)` と `App(callee, ())` で表す方法。複数引数の call は、捕捉を避けた新鮮な局所名を用いて `let t0 = a0 in let t1 = a1 in App(App(callee, t0), t1)` に相当する形にする。全引数を一度ずつ評価した後、引数パターンの照合と本体の評価を行う。既存の `Lam`・`App`・`Let` の lowering を利用し、VM IR／VM に命令を追加しない。Core IR の局所名と VM IR の de Bruijn index の対応は入れ子・シャドーイングのテストで検証する。

### 現行コードから導出した順序

以下の `e1`、`e2` はソースの左から右の順、直接の `Con` では入力ベクタの先頭からの順を表す。`C(T, e1, e2)` は `Code::clo(T, [e1, e2])` の略記で、結果は `App(App(Lam(Lam(T)), e1), e2)` になる。[Code::clo](../../../src/vm.rs#L130) は渡された順に `App` を外側に積み、[run_app](../../../src/vm.rs#L879) は外側の実引数から評価する。`App(App(Lam(Lam(Tuple(2))), e2), e1)` なら評価は `e1 → e2` になるが、現行のタプル lowering が生成する構造では実引数の位置が逆になる。

| 式 | ソース → AST → Core IR | VM コードと評価順 |
| --- | --- | --- |
| 通常適用 `f e1 e2` | `ExprApp` の左結合により `App(App(f, e1), e2)`。Core IR も同じ木。 | VM IR は直接 `App(App(f, e1), e2)` を作る。評価は `e2 → e1 → f`、その後に一段目、二段目の適用。 |
| タプル `(e1, e2)` | `SepByComma` がソース順を収集し、AST `Tuple([e1, e2])` と Core IR がこの順を保つ。 | `C(Tuple(2), e1, e2)`。評価は `e2 → e1`、結果の要素は `[v1, v2]`。 |
| レコード `@{z = e1, a = e2}` | `SepByComma0` で得たフィールド列を AST と Core IR が保持する。ラベルによる並べ替えはない。 | VM IR はラベルと式を同じループで積み、`C(Record([z, a]), e1, e2)` を作る。評価は `e2 → e1`、各値は元のラベルに対応する。 |
| 配列 `@[e1, e2]` | `SepByComma0` がソース順を収集し、AST から Core IR の汎用配列または型別配列へ同じ順で渡す。 | `C(Array*(2), e1, e2)`。汎用、I64、U8、U16、U32、U64 の各分岐で評価は `e2 → e1`、結果の添字順は `[v1, v2]`。 |
| ソースの ADT 適用 `Pair e1 e2` | `Pair` は名前参照。実引数は通常の適用として AST と Core IR に左結合で載る。宣言時に `make_con` が `Lam(p1, Lam(p2, Con(Pair, [p1, p2])))` を登録する。 | `App(App(GlobalVar(Pair), e1), e2)` なので `e2 → e1 →` コンストラクタ参照。内側の `Con` が読むのは束縛済みの値であり、元の実引数式の再評価はない。ADT のフィールド順は `[v1, v2]`。 |
| 直接の `CoreExpr::Con(name, [e1, e2])` | 順序の基準は Core IR の入力ベクタ。AST の直接構築 `ExprBody::Con` を経由する場合も子ベクタの順を保つ。 | `C(Con(name, 2), e1, e2)`。評価は `e2 → e1`、結果のフィールド順は `[v1, v2]`。 |

根拠は [構文規則](../../../src/grammar.lalrpop#L533) と [リスト生成](../../../src/grammar.lalrpop#L858)、[AST コンストラクタ](../../../src/syntax/ast/expr.rs#L162)、[Core IR の式変換](../../../src/coreir.rs#L281) と [コンストラクタ生成](../../../src/coreir.rs#L211)、[VM IR の構築式](../../../src/vmir.rs#L164) と [lower_expr_vec](../../../src/vmir.rs#L218)。名前解決、型付け、特殊化は対象の子ベクタの位置を保つ。レコード型を照合する処理と、実行時に評価するフィールド式の列は別である。VM では適用で値を環境の末尾に追加し、構築命令は [env_values](../../../src/vm.rs#L626) で追加順に取り出す。

条件と match は対象の評価が先で、選ばれた分岐のみを評価する。添字は `Code::index_access` の `CSeq` で基底から添字へ進む。ブロックは `lower_local_items` と `let_p0` により、途中の式や未使用の束縛の右辺も順に評価する。

### 現行 HEAD での実測

`cargo build -r --offline` でビルドした CLI に `target/release/phox -` でソースを渡した。`mark` は `let _ = ::std::io::print s;` を評価してから値を返す。各式の左・右のマーカーを下表のとおりに置き、通常適用の関数式にも `F` を置いた。全結果を局所変数に順に束縛し、最後にまとめて表示した。

| 式 | 記述順の引数・要素マーカー | 実測の出力 | 返却値 |
| --- | --- | --- | --- |
| 通常適用 | A, B | BAF | `(1, 2)` |
| タプル | C, D | DC | `(3, 4)` |
| レコード | E, G | GE | `@{ z = 5, a = 6 }` |
| Int 配列 | H, I | IH | `@[7, 8]` |
| Bool 配列 | J, K | KJ | `@[true, false]` |
| ADT 適用 | L, M | ML | `Pair 9 10` |

標準出力のマーカー全体は `BAFDCGEIHKJML`。型別配列のうち I64 の経路を実測し、U8、U16、U32、U64 の順序は上記のコード追跡で確認した。直接の `CoreExpr::Con` は、一時的な Rust プログラムから既存の `VMIR::lower` と `VM::run` を呼び、`Builtin::Write` で左に `L`、右に `R` を出力する子を渡した。出力は `RL`、返却値は `Probe 11 22`。いずれも処理系ソースと既存テストを編集せずに実施した。

## マイルストーンと完了条件

| Stage | 依存 | 作業とレビュー可能な完了条件 |
| --- | --- | --- |
| 0 設計 | PR #44 マージ後の HEAD | 現行・旧コードの比較、仕様、計画、引き継ぎを揃え、レビューへ渡す。 |
| 1 表現と構文 | 0 の承認 | token、手続き名・import・定義・call のパーサー、AST、内部型を追加。exhaustive match を整備し、未対応の公開経路には診断を返す暫定ガードを入れる。構文テスト、型の表示・単一化、既存の build／test が通る。 |
| 2 submission 検査 | 1 | ルートと子モジュール、直接 AST の検査と属性の付与を追加。未対応の実行箇所は引き続き診断を返す。コンテキストの正負両系統、属性の伝播、検査失敗時の環境維持をテストする。 |
| 3 解決・推論・特殊化 | 2 | 既存候補解決、provider、推論、freeze、適用・キャッシュを接続する。lowering 前までの内部テストで多相性、引数と結果型でのオーバーロード、trait とモジュール参照、属性の保存を確認する。未対応の実行には診断を維持する。 |
| 4 lowering と実行 | 3 | Core IR 変換を実装。Stage 5 と共有する起動 AST の表現と submission 境界を検討し、内部起動のテストで引数順、ゼロ引数、未使用束縛、複合式の既存順を検証する。通常 submission で定義をロードできる状態にし、暫定ガードを除去する。 |
| 5 ホストと REPL | 4 | ホストの AST 起動口と `:run` を接続し、複数行入力、結果・エラー表示、成功・失敗・反復後の状態を確認する。通常入力、`:l`／`:load`、既存 CLI のスクリプト実行が従来どおり動作すれば完了とする。 |
| 6 統合と文書 | 5 | 全テスト、実 boot、REPL、CLI、examples の回帰確認を行い、利用文書と handoff を更新する。 |

Stage 1 から公開経路を途中状態のまま実行させない。Stage 2 を型推論への統合より前に置き、検査済み AST が後続段階の前提になるようにする。Stage 3 は現行の推論を観測するテスト方式を参考に、lowering と切り離して検証する。Stage 4 と 5 は起動 AST の内側の表現を共有し、Stage 4 で内部テストに必要な範囲を決める。実装は各 Stage の目的別に小さなコミットへ分け、ビルドと関連テストが通る単位でレビューする。計画変更は理由と影響範囲を本書に、検証と次の作業は [handoff](handoff.md) に残す。

## ホスト実行の要件と実装候補

- 共通 submission にホスト専用の内部起動項目を渡す方式を、レビューで合意した有力候補とする。具体的な AST 表現、submission インターフェース、一時エントリの管理は Stage 4〜5 で決定する。
- 現在のモジュールのスコープでコンパイルし、通常の手続き本体と同じ AST validation、purity analysis、名前解決、型推論、制約解決、特殊化、lowering を共有する。通常の言語入力にはホスト専用の起動権限を与えない。
- `:run` の成功、失敗、繰り返し実行で、宣言索引、型環境、特殊化キャッシュなどに一時エントリ由来の不要な状態を蓄積させない。現行の仕組みの範囲で寿命を管理し、汎用的な rollback を要する設計は避ける。
- ホスト用 AST submission と REPL の `:run` を今回の実装範囲とする。CLI は既存スクリプト実行の回帰確認を対象とする。

## 互換性と後続の確認事項

- [仕様の暫定 I/O 方針](spec.md#暫定-io-との互換性)に従い、現行の `::std::io` を維持し、評価順テストの観測にも使う。手続き機構の完成後に別作業で I/O を改訂し、purity 属性を静的評価・最適化に利用する前に不整合を解消する。
- `proc` の予約語化と末尾 `!` の字句境界、空白ありの括弧と既存の `()` の扱いを Stage 1 で確認する。自己再帰、相互再帰、前方参照は既存の Starlet の可視性と特殊化の制約を調べ、追加の対応が必要なら仕様判断を得る。AST の公開入力契約と purity の比較・ハッシュ上の扱いも実装レビューで確定する。

## テスト計画

| 観点 | 判定内容 |
| --- | --- |
| 構文・非第一級性 | 通常／ゼロ／複数引数の定義・call、修飾名と alias。bare `foo!`、値の束縛・渡し・格納、普通の関数としての適用、部分適用と過剰引数、trait member、ソースの手続き型を拒否。直接 AST でも対応する不正形を検査で拒否する。 |
| コンテキストと purity | 普通のトップレベルと普通の関数本体で拒否し、手続き中の通常関数も同じ。先に実行した結果の捕捉は成功。引数、適用、タプル、配列、レコード、ADT、if、match、アクセス式とブロックの中で許容コンテキストが継承される。属性は pure/impure の混在、型代入、特殊化とキャッシュのヒット／ミス、構造が置換される場合まで確認する。 |
| 型・候補と module | パターン引数、多相的手続きの具体化、trait 制約・同名 overload・戻り値による絞り込み、曖昧／候補なしを検証。修飾名・import・alias・再公開と inline／file-backed の両方を通し、不正な子モジュールが事前検査の段階で失敗することを確認する。 |
| 評価順 | 既存 `::std::io::print` で区別可能な短いマーカーを出す手続きと、起動プロセスの標準出力の捕捉を使う。 `foo!(a!(), b!())` は `a b foo`、通常適用・タプル・ラベル順と記述順が異なるレコード・汎用配列・型別配列・ADT 適用では上表の順を検証する。直接の `CoreExpr::Con` は Core IR からのテストで確認する。出力順と返却値の要素順をそれぞれ照合する。通常の順序と手続き引数の順序が混在する入れ子、分岐の未選択枝、添字、未使用の束縛、引数評価中の失敗、繰り返すゼロ引数呼び出し、ロード時の出力なしも対象。早期の内部テストでは、既存の Core／VM の形の検査や既存の異なる実行時エラーも利用する。 |
| ホスト・回帰 | 通常入力で定義と純粋式の評価、通常入力の call 拒否、`:run` の単行・複数行・任意式・失敗後の継続、反復時の一時状態を確認する。`:l`／`:load` と CLI のファイル・標準入力の評価を確認する。 |

CI と同じ `cargo build -r`、`cargo test -r --features test-fixtures --lib --test regression-suite --no-fail-fast`、`cargo test -r --doc`、`examples/*.phx` の通常実行を最終確認に用いる。既存の型推論、trait、候補解決、module discovery・索引、特殊化キャッシュ、block、VM 配列の回帰を含める。観測には既存 I/O とテストハーネスを利用し、言語機能や VM 命令の追加を必要としない。
