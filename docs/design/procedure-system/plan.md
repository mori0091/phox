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

### フェーズ間の不変条件

- 前段で確定し、後段で変化する余地のない不変条件は、特段の理由がある場合を除き再検証しない。各フェーズは前段の保証を前提として処理し、既存の不変条件を保ち、自身の責務に応じた保証を次段に渡す。
- AST validation は手続きの構造、非第一級性、呼び出し文脈を保証する。名前解決・型推論は参照先・型など自身で新たに確定する情報を検査する。名前解決、型推論、特殊化では式全体の purity analysis を繰り返さず、式の生成・置換で必要な属性を保存・伝播する。Lowering は確定済みの構造、参照先、型を前提とする。
- 公開の途中フェーズ入口では、その API が要求する前提と、入力が実際に経由したフェーズの保証を考慮する。通常パイプラインでの重複検査とは区別する。フェーズが新たに確定する情報や、変換によって変化し得る条件は、その処理に必要な箇所で扱う。

### Stage 1 の実装判断

- `proc` は予約語とした。識別子の字句コールバックは後続の `!` を既存の Logos 規則で先読みし、単独の `!` の場合に取り込む。呼び出しと引数パターンは空白なしの `()` トークンと空の括弧リストの両方を扱う。定義は既存の `RawStarlet` と `ExprBlock` に載せ、呼び出しと import の専用名は通常の値の構文から分ける。
- `ProcCall` の callee は、構文上は手続き名のパスに制限した `Expr` とする。callee の span、型、候補情報を呼び出し全体の属性から独立して保持できる。AST の構造変換では callee と引数を走査する。手続き型の正規化・代入・一般化・具体化は既存の型操作を再利用する。通常のソース型解決では `RawType::Proc` を拒否する。
- 暫定ガードは discovery 後、索引構築・キャッシュ変更前の `run_items` に置いた。ルートと発見済みの全モジュールの AST を検査し、手続き定義・呼び出し・明示 import に未対応診断を返す。Stage 2 でこの事前走査を正式な AST 検査の入口に置き換え、通常の実行経路は後続処理が揃うまで未対応診断を維持する。低レベルの名前解決、推論、特殊化、lowering の暫定分岐は各処理を実装する Stage で置き換える。

### Stage 1 レビューでの再調査

**S1-R1 字句規則。** Stage 0 のトークン定義、旧 PR #43 の独立規則、Stage 1 の共通処理を、ローカルの Logos 0.14.4 で比較した。Logos は同じ開始位置から読める長いトークンを選び、同じ長さで重なる候補には priority を使う。例えば単独の `!` と `!=` は個別トークンになり、より長い `!==` は `InfixOp` になる。旧方式では識別子の開始位置で `x!` が `x` より長いため、次の位置から始まる `!=` や `!+` には priority で譲れない。共通方式では識別子が決まったあと、コールバックで次のトークンを確認してから `bump(1)` で末尾を取り込める。

| 入力 | Stage 0 | 独立規則（旧 PR #43） | 共通方式 |
| --- | --- | --- | --- |
| `foo!()`、`foo!(1, 2)`、`::m::foo!()` | `Ident(foo)`、`!`、引数 | `ProcIdent(foo!)`、引数 | 同左。修飾パスと引数を含め parse 成功 |
| `x!=y` | `Ident(x)`, `Neq`, `Ident(y)` | `ProcIdent(x!)`, `Assign`, `Ident(y)` | Stage 0 と同じ。parse 成功 |
| `x!+y`、`x!!y`、`x!==y`、`x!&&y` など | 間の演算子は `InfixOp` | `ProcIdent(x!)` が先頭の `!` を消費 | Stage 0 と同じ。parse 成功 |
| `!x`、`(!) x`、`f (!x)`、`x + !y` | 単独の `!` | 同左 | 同左。parse 成功 |
| `x!y` | `Ident(x)`, `!`, `Ident(y)` | `ProcIdent(x!)`, `Ident(y)` | 独立規則と同じ列。Stage 0 と同様、構文として不成立 |

Stage 0 形式と独立規則のトークン列を現行式パーサーにも渡した。`x!=y` と `x!+y` は Stage 0 形式だけが受理され、`x!y` は両方とも拒否された。先読み方式への変更前後では、検証入力のトークン列と parse の成否は一致した。また `x!…y` の `!` の後に演算子構成文字を 1 文字または 2 文字置いた全 182 通りで、採用方式のトークン列が Stage 0 と一致した。

独立規則は宣言的だが識別子の正規表現が重複し、既存演算子との衝突を解消するには別の字句補正が必要。使用中の Logos では正規表現の look-around は使えない。共通方式では識別子の正規表現を共有できる。当初の共通方式で手書きした集合は `InfixOp` の文字クラス `*+-/!$%&=^?<>` と一致するものの、演算子の追加時に二箇所を更新する必要があった。採用方式は直後が `!` のときだけ Logos で一トークン先読みし、既存の単独 `!` が返る場合だけ消費する。先読みのコストと引き換えに、文字集合・個別の優先順位の重複をなくす。暫定ガードの名前判定では、既存の `(!!)` や `(+!)` を識別子形の手続き名と区別し、定義・参照・import alias に対する互換性を回帰テストする。

**S1-R2 暫定ガード。** `run`、`run_mod`、公開の式推論入口は `run_items` を経由し、discovery のルート、inline、file-backed の採用 AST を索引更新前に走査する。直接入力した `Var` も、手続き名であれば一時的に拒否する。未解決・局所・正準の名前および候補付きシンボルを扱い、演算子名には既存経路を使う。任意の解決済み候補や型メタデータを信頼できる形式かどうか検証することは、従来の parser-equivalent 入力契約の外であり Stage 2 で扱う。既存の `RawType::Proc` 注釈はソース型解決で拒否する。

低レベル公開 `infer_expr` は解決済み・整合するメタデータを前提とする。型付き `ProcCall` が早期 return で成功することと、直接の `CoreIR::lower` が `Expr.ty = Some(Type::Proc(..))` を持つ配列で panic することを再現した。手続きノードと、その式に直接設定された `Type::Proc` に絞って前者の早期 return を防ぐ。直接の手続き型は公開 submission の事前検査と lowering の入口でも診断する。低レベルの `infer_item` に渡した未解決の手続き定義にも専用診断を返す。型・注釈の入れ子、`TypeAnnotation::Named`、既存の推論結果や候補情報の妥当性を一律に検査することは Stage 2 の範囲とする。手続きの実行処理はこの時点では導入していない。

### Stage 2 の実装判断

- `run_items` は discovery 後、宣言索引の登録・更新、特殊化キャッシュの変更、名前解決・型推論、評価より前に `validation::analyze_submission` を呼ぶ。ルートと discovery が返した子モジュールの実体を直接解析する。inline 宣言に残る元のコピーを別途解析せず、`compile_module` が採用した AST をコンパイル後に元の宣言へ戻す。子モジュールごとの初期文脈は通常文脈。検査に失敗したとき、エンジンは変更されない。呼び出し元の AST は、失敗するまでに付与された属性を保持する場合がある。
- 一回の走査で、呼び出しの許可文脈をトップダウンに伝え、評価する子の純粋性をボトムアップに集約する。普通のラムダの本体は通常文脈へ切り替わる。ブロックの全項目、条件式の両分岐、match の全腕を解析する。不要な束縛や実行されない可能性のある枝にも同じ規則を適用する。
- `Expr.purity` は `Option<Purity>` とし、生成時は `None`。評価対象を `Some(Pure)` または `Some(Impure)` とし、呼び出しは常に `Some(Impure)`。定義の `Proc` と呼び出し先の参照は実行される値式ではないため `None` とする。定義本体と引数の式は独立に解析する。入力側で指定した属性は判定に使わず、検査したノードの属性を付け直す。
- parser-equivalent 入力として推論済み型、解決済み型注釈、overload、候補付き参照、推論済みの項目制約および解決済み宣言を拒否する。これらの項目の拒否によって内側に埋め込んだ `Type::Proc` も通さない。raw 型は型注釈・ADT・trait／impl・trait record の中まで再帰的に検査する。Unicode 構築子等の parser desugaring で既に正準化された通常名は許容する。直接 AST でも定義位置・callee の未解決手続き名・引数パターン・通常名・import alias の非第一級性を検査する。bootstrap の組み込み登録は内部経路を使用し、標準ライブラリのソースは通常の submission を通る。
- `Clone`、`Repr`、`ApplySubst`、`RenameForPretty` と解決・推論に伴う AST の再構築で purity を保持する。構造の等価性とハッシュには他の式属性と同様に含める。式を直接キーにする既存キャッシュはなく、特殊化キーは宣言 ID・型・trait head のまま。置換前の解析結果を保持し、置換側の既知の impure を反映する。置換前が未解析なら置換側の既知の属性を引き継ぐ。特殊化キャッシュにはテンプレート側のルート属性を保存し、ヒット時も呼び出し側の属性と合成する。既存の trait record 特殊化が合成するレコードの属性は、そのフィールドから求める。
- 構造不正には `InvalidAst` を返し、合法な手続き AST は解析完了後に `ProceduresUnavailable` を返す。暫定ゲートは discovery 済みの全 AST の検査が成功した後に適用する。Stage 3 以降で名前解決・推論・特殊化・lowering の暫定診断を順に置き換え、呼び出し構造が変換されても impure 属性を保持する。

### S2-R1 で確認した属性保存

- `Clone`、`Repr`、`ApplySubst`、`RenameForPretty` は式ごとの属性を保存する。名前解決の `RawTraitRecord` から `TraitRecord` への置換は `Expr.body` だけを更新し、型推論は型と overload 属性を更新する。添字・タプル・フィールドアクセス推論が作る一時ブロックは型と制約を求めたあと破棄する。solver の `Expr { purity: None, … }` は `NoMatchingOverload` の診断用で、コンパイル対象の AST には戻らない。
- ソース由来の Starlet・impl テンプレートは初期解析済み。低レベルで直接登録された実装では、評価するフィールドが未解析のことがある。その場合、生成した trait record のテンプレート純粋性は未解析であり、従来の `combine(Pure, None)` は呼び出し位置の解析済み pure まで失わせる。ここでは式の置換に専用の合成を使い、既知の impure を保持しつつ、置換側の属性が未解析でも元の解析結果を維持する。生成するレコード自体のフィールド集約は従来どおりで、他に impure がなく未解析フィールドがあればテンプレート側は未解析とする。
- キャッシュのミス・ヒットとも同じ置換規則を使う。ミスでは呼び出し側と合成する前の置換ルート属性をキャッシュに保存する。定義ラッパーと callee の `None` は評価対象外を示し、フィールド集約にも置換対象へ渡す属性にも使わない。
- Stage 3 以降では、手続き呼び出しの参照解決、型・候補の確定、特殊化で、callee の情報と呼び出し式の impure をそれぞれ保持する。手続きの実際の変換を導入する Stage では、入れ子の impure、構造から呼び出しが消えた場合の属性、キャッシュを挟んだ場合の呼び出し位置ごとの属性をテストする。

### S2-R2 と S2-R3 の残存レビュー

**S2-R2 の入力契約。** Stage 0・1 の API コメントとモジュール解決リファクタリングの E6d AST preflight follow-up の承認記録が、公開 AST 入力を parser-equivalent と定めている。`run`／`run_mod`／`eval` はソースをパースし、エンジンの `infer_expr_scheme` は入力式を複製して `run_items` に渡す。自由関数の `infer_expr_scheme` と `infer_expr_type`、ソースを受ける `check_expr_*` も同じ入口を使う。既存の直接入力テストはパース済み項目または未推論の式・パターンを供給している。

- `Expr.ty`、`Expr.overload`、`TypeAnnotation::Named`、`Item.constraints`、解決済み宣言、`Symbol::Method`／`WithCandidates`、解決済み trait record はフェーズ内部の情報で、公開 submission の入力契約外。Stage 1 では、型の早期 return、解決済み情報を通す処理、項目制約の上書きなどにより一部を受理できた。コンパイル済み宣言については Stage 1 から拒否する経路があり、通常の式が再 submission できる場合も、書き換え済み AST をソース入力として受け付ける契約はない。
- Stage 1 を別ディレクトリでビルドし、同じ直接 AST を Stage 2 と比較した。Stage 1 は `Expr::int(7)` に `ty = Bool` を設定すると `7: Bool` を返し、`Named(Int)` 注釈、リテラルに付けた overload、項目制約も受理した。偽の項目制約は推論結果で上書きされた。登録済み Starlet の候補付き参照と解決済み trait record も受理したが、単独で渡した `Symbol::Method` は未束縛で失敗した。コンパイル済みの `42` は再 submission でき、コンパイル済み型宣言は `unsupported resolved declarations` で拒否された。Stage 2 はこれらの契約外入力を境界で拒否する。
- 正当な直接 AST の局所束縛とその `Symbol::Local` 参照、通常名の `Symbol::Unique` 参照は引き続き扱う。後者は Unicode リテラルの parser desugaring でも使う。両版で局所束縛は `8: Int`、正準参照は `9: Int`、Unicode 構築子は `'A': ScalarValue` を返した。途中フェーズの `resolve_expression`／`TypeResolver`、`infer_expr`／`infer_item`、`register_item`、Core IR／VM IR の lowering は自身の入力契約に従い、submission 検査を再実行しない。候補を扱う公開 `constrain_overload_candidates`／`apply_overload_candidates` も専用の引数とチェックを持つ。コンパイル済みの式の Core IR lowering と、型付きリテラルの低レベル `infer_expr` は両版で成功した。
- bootstrap は既知の正準名と組み込み型を索引・型環境に直接登録し、標準ライブラリのソースは `run_mod` を通る。test fixture はこの実 boot のエンジン状態を複製し、解析済み AST をソース submission に入力し直す処理はない。現行の境界検査は既存契約と整合するため、コード変更は不要と判断した。

**S2-R3 の識別子の責務。** Logos が出す `ProcIdent` は識別子規則から始まり、単独の `!` を取り込む。したがってすべての `ProcIdent` は `procedure_shaped` の先頭・末尾条件を満たす。`!`、`!!`、`+!` 等はその条件に当たらない。普通の値・束縛・名前パスではこの簡易判定で手続き名の使用を拒否する。手続き定義、手続き import と alias、`ProcCall` の callee は、手続き名として扱うので `procedure_name` で先頭から末尾まで単独の `ProcIdent` かを確認する。callee では未解決の名前パスとその構造も検査する。

直接構築した AST には lexer／parser の保証がないため、境界で字句上の種類を確認する。通常のソースと共通の入口を使い、後段で名前を字句解析し直さない。例えば `foo!`、`_op!`、`with-dash?!`、`foo'!` は手続き名として受理し、`proc!` や `foo!!` はそれらしい形でも手続き名としては拒否する。有効な四つの名前を直接 callee として submit すると暫定の未対応診断になり、無効な名前を使う callee は字句診断になった。既存の `(!)`、`!!`、`+!` を含む式は両版で `(true, 1, 2)` を返した。字句の外側の空白はソースをパースする際に除かれる。直接 AST のパス要素は保存された文字列で照合され、空白付きの別名が正当な手続き名に正規化されることはない。参照先の存在・候補・アリティは後段の責務とし、任意の異常な AST の一般検査は加えない。手続き名の見落としや演算子・正準名の誤拒否は確認されず、コード変更は不要と判断した。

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

## Stage 3a の調査と Stage 3b の実装案

### 宣言索引と参照解決

- 現行の `src/api/discovery.rs` の `index_source_items` は `RawStarlet` を名前と出現位置ごとに索引化する。`src/api/compilation.rs` の `source_starlet_ids` と `record_starlet_template` が source occurrence と推論済み scheme を同じ `DeclarationId` で結ぶ。手続きも末尾の `!` を含む名前で既存の `Starlet` 名前空間に登録する。新しい宣言種別や索引は不要。
- `src/reference_resolution/lexical.rs` の `Resolver::expr` に定義と呼び出しの分岐を追加する。定義の引数パターンは一つの局所スコープで既存のパターン解決を共有し、構築子の provider も収集する。呼び出しの callee は同ファイルの `reference` に `[Ns::Starlet]` と局所変数検索なしで渡し、引数は通常の式として解決する。単独候補でも Starlet の `WithCandidates` 経路を使う。callee が参照形であることは validation の保証を使う。
- `src/reference_resolution/types.rs` の `expression_types` では本体・callee・引数を既存の型注釈・trait record 解決へ通す。ソースの `RawType::Proc` を拒否する境界は維持する。修飾・明示 import・alias・ワイルドカード・再公開は既存の import index の経路を使い、別名や経路が異なっても同じ provider ID に到達することを確認する。実際の import 登録は `module_compilation.rs` の既存 Starlet 転送とモジュール処理順に従う。
- 公開の途中フェーズ入口は、それぞれの入力契約を明示する。手続き対応の内部コアを共有する場合も、validation 相当の前提がない入口から、検査済み構造への依存を理由に panic しないようにする。通常のパイプラインに構造検査を追加する必要はない。

### 型推論と制約解決

- `src/typesys/infer.rs` の `infer_expr` に PR #43 の型等式を移植する。定義では `Abs` と同じ `fresh_type_for_pattern` と `match_pattern` で、複製した一つの推論環境に全パラメータを単相束縛する。本体の型と制約から `Type::Proc(params, result)` を構成する。ゼロ引数は空ベクタとして扱う。
- 呼び出しでは callee の `WithCandidates` が生成する fresh 型と制約、各引数の型と制約を取得する。fresh な結果型を返し、callee 型と `Type::Proc(arg_types, result)` の等式を追加する。手続き型の既存単一化がアリティを比較し、引数・戻り値の文脈を候補の絞り込みに反映する。部分適用も候補不一致となる。診断には呼び出し名と型またはアリティが分かる情報を使い、別の候補探索は追加しない。既存の推論済み型の早期 return と暫定拒否は、途中フェーズの入力契約に合わせて見直す。
- `infer_decl_named_starlet` の solve／残余 trait 制約／一般化を共有する。`solver.rs` の `solve_resolved_overloaded` は候補を複製した型環境で試し、選んだ scheme を実環境で具体化する。手続きが呼ぶ通常の trait member も同じ経路を通る。複数候補が絞れない場合は既存 Starlet と同様に診断する。曖昧な overload 自体を残余として一般化する規則は追加しない。
- `freeze_expression_selections` は既に `Proc`／`ProcCall` の子を走査する。現行の通常 Starlet は freeze 後も候補列を保持し、`prepare_reference` が具体化後の型で候補を選び直す。手続きでもこの経路を共有する。選択の整合性が成立する条件と、その範囲は下記の S3-R1 に記す。選択状態が確定する前にインライン展開しない。

### 特殊化、キャッシュと purity

- `src/typesys/apply_trait_impls.rs` の `apply_expr_cached` で `ProcCall` の callee と引数を処理し、既存の `apply_overloaded_expr`／`prepare_reference` を通して callee を特殊化済みの `Proc` に置換する。その本体を再帰的に特殊化する。呼び出しノードは評価順を表すため保持する。`apply_item_cached` は宣言を処理しないため、未使用の宣言や登録済みの多相テンプレートの具体化は不要。
- キーは `CacheKey::Starlet(DeclarationId, 正規化済みの手続き型)` を使う。引数型と戻り値型の両方がキーに含まれる。`specialization_cache.rs` の `closed_expr` は `Proc` のパターン全体を束縛として本体を判定し、`ProcCall` の callee と全引数を判定する。解決済み候補や開いた型メタデータの取り扱いは既存の安全条件を維持する。保存可否を判断する時点と、保存する特殊化済み本体の双方を確認する。
- 名前解決・推論は解析済み `Expr` の属性を保持する。定義ラッパーと置換後の callee の `None` は評価対象外、呼び出しとその評価を含む式は `Some(Impure)` のままとする。本体と引数の属性は個別に保つ。cache hit と miss の双方で、保存する属性はテンプレートに由来し、呼び出し箇所の属性を保存前に混入させない。後段で式全体の purity analysis を再実行する必要はない。

### 再帰と前方参照

- 現行の `infer_module_items` は索引で名前を事前に知っていても、`record_starlet_template` は各宣言の推論後にのみ呼ぶ。`overload_candidates` は候補 ID 全体に対して登録済みのテンプレートを要求し、未登録 ID を `MissingStarlet` とする。後続オーバーロードが候補に含まれるだけでも影響する。普通の `let rec` 用の例外は Starlet に適用されない。モジュールと import の準備にもソース順がある。
- Stage 2 の release ライブラリを使い、一時的な Rust プローブから `PhoxEngine::with_boot_fixture().run(source)` を実行した。`*let f = \x. x; f 1` は `1`。自己再帰、先の定義を呼ぶ前方参照、相互再帰、既存定義と同名の二つ目の定義からの自己参照は、いずれも `MissingStarlet` だった。`f` の登録後に `g` から `f` を呼ぶと成功し、その後ろに二つ目の `f` を追加すると、`g` の推論でその未登録 ID を報告した。モジュール `b` で `::__main__::a::f as g` を import し、ルートで `b::g as h` として呼び出す再公開例も成功した。
- S3-R2 で、手続きにも現行の `*let` と同じ可用性を適用する方針が正式に承認された。自己再帰、相互再帰、前方参照、未登録の後続オーバーロードを含む候補集合に対する既存の制限を維持する。依存順の再編、再帰群の推論・特殊化、および後続候補の除外による可視性の変更は今回の範囲外。

### 境界と実装順序

1. 参照解決と型推論を追加し、宣言 ID、単相パターン束縛、アリティと結果型を検証する。
2. 既存 solver と Starlet scheme の登録・選択・特殊化に接続する。用例に対する特殊化済み AST は、型が正規化され、呼び出し結果は値型、callee は選択済みの具体化された `Proc`、パラメータは解決済み、実行位置に `Pending` 選択はない状態とする。宣言側の scheme には一般化変数と許容された trait 制約が残り得る。Stage 4 はこの区別を前提として lowering する。
3. 公開 submission と Core IR の暫定ゲートを維持する。テスト用入口から共通の submission を通し、特殊化後の AST を調べる。具体的な停止点は下記の S3-R3 に記す。

### Stage 3b の検証

- 参照解決の検査では、相対・絶対修飾、inline／file-backed、明示 import・alias・ワイルドカード・再公開で選択した provider ID と引数パターンの束縛を確認する。未定義、既存 Starlet と同じ先行登録制限、自己・相互再帰、前方参照と後続オーバーロードを個別に確認する。
- 推論結果は `SchStarlet` と呼び出しの型を直接検査する。ゼロ・複数引数、構築子を含むパターン、型多相な手続きの異なる型での利用、誤った引数型・アリティ、部分適用、引数または結果の文脈で決まるオーバーロード、曖昧性、trait 制約の伝播と実装欠落を含める。
- 特殊化結果は具体化済みの callee、本体、入れ子呼び出し、trait 実装の選択、purity を AST 上で比較する。キャッシュ無効時・miss・hit の等価性、別の具体型・宣言 ID の分離、閉包性による保存可否を確認する。ヒット検証では同一の型で二度呼び出し、宣言を含む submission の一時キャッシュの寿命を考慮する。
- 公開経路では合法な手続き AST の未対応診断と状態の非変更、不正な AST の validation 診断を維持する。既存の release build、unit／回帰、doc test と `git diff --check` を実行する。評価順とランタイム結果のテストは Stage 4 で追加する。

### S3-R1 の確認結果

- `overload_candidates.rs` の `resolved_constraint` は、Starlet の各宣言 ID と、そのテンプレートの量化変数・制約・シグネチャを一対一で渡す。solver の `matching_overloads` は量化変数を fresh にした候補を複製型環境で単一化する。`solve_resolved_overloaded` が残す候補は、その時点の期待型と単一化できた候補の部分集合。唯一になったとき、同じシグネチャを実環境でも単一化し、宣言 ID を選択として記録する。trait 制約はその後の解決に渡され、候補の型だけでは曖昧な場合の優先順位には使われない。
- `freeze_expression_selections` は `Pending` を解消するが、Starlet の参照に元の候補 ID 列を残す。`prepare_reference` はその列から登録済みテンプレートを引き、`constrain_overload_candidates` が同じシグネチャ投影と solver で正規化後の型を照合する。候補列は名前で再検索しない。登録済みテンプレートの上書きは `StarletCandidates::register` が拒否する。通常の submission で同名の Starlet を追加しても、既存参照の列に新しい ID は入らない。
- 同一の候補 ID とシグネチャが有効で、callee 型が解決時の型をさらに具体化したものであることが、再選択の条件になる。候補を落とした時点で単一化解がなければ、型変数に追加の等式を課した後も解はない。選んだ候補は実環境で単一化済みなので、後段でその等式が保存される限り適合する。scheme の fresh 化は量化変数の改名と具体化で、元の等式を保存する。したがって、元の候補列を再入力しても同じ候補だけが適合する。制約の充足やキャッシュの利用可否はこの宣言 ID の一致とは別条件。
- `Type::Proc` は双方で同じ `TypeContext::unify` を使い、固定アリティ、全引数、結果型の等式を課す。`Repr`・`ApplySubst`・`FreeVars`・occurs check は引数と結果を再帰的に扱う。手続きの選択に使う型は `ProcCall` の結果型に切り替えず、callee の全シグネチャを保持する。Stage 3b で共有する処理に、選択 ID の二重保存や再検査は不要。検証では、異なるアリティ、引数型、結果型による選択と、多相テンプレートを具体化した前後を比較する。
- 候補の寿命は別の前提になる。ホストが公開の `roots.add` で同名ルートを差し替え、その子を再登録すると、`retire_module_tree` が古い ID を非アクティブ化する。既に保持した Starlet テンプレートには古い ID が残り、`prepare_reference` は候補の取得時に失敗し得る。Stage 2 の release ライブラリを使う一時プローブで、`mod a { *let f = \x. x + 1; *let f = \x. if (x) false else true; }; *let keep = \_. a::f 1; keep ()` は `2`。同じ engine で `roots.add(Module::new_root("__main__"))` の後に `mod a { 0 }; keep ()` を submit すると `resolved application: NoMatchingCandidate` になった。候補が失効した場合に別の宣言を選ぶ挙動は確認されていない。通常の submission は既存の同名子モジュールを拒否する。言語設計者は現行挙動の維持を承認した。今回の変更や暫定回避はなく、オブジェクトファイルへの成果物の永続化、差分コンパイル、リンカ／ローダの将来設計で扱う。
- この根拠は Starlet 宣言選択に限定する。通常の trait member では solver が impl の scheme を候補とし、特殊化は確定した trait head から impl を適用する。手続き本体内の既存 trait member はその経路を使う。

### S3-R3 の停止点

- `InferenceOverloads` に `#[cfg(test)]` の停止点を持たせる案とする。値は通常実行、選択確定後、特殊化後。既存の `inspection` は候補の観測用として維持し、`inspect_indexed` は選択確定後を指定する。`compile_prepared_items` の solve／freeze 後の早期 return は選択確定後にだけ使い、特殊化後を指定した場合には通常の `apply_items` と結果型の一般化を通す。
- `run_prepared_items` の既存 `inspect_only` 判定を、両方の停止点で真になる判定にする。この関数は `compile_prepared_items` が返った直後に停止し、内部の戻り値型を維持するため従来の Unit プレースホルダーを返す。テストは VM 戻り値を捨て、渡した `Vec<Item>` と結果型を調べる。
- `run_items` の処理を小さな private 共通関数に切り出し、既存の discovery・validation・索引・import・型環境・キャッシュ準備を共有する。公開 `run_items` は従来どおり合法な手続き AST にも索引更新前に `ProceduresUnavailable` を返す。単体テスト専用の private helper だけが、一時的に特殊化後の停止点を設定し、validation に成功した手続き AST のゲートを通す。`#[cfg(test)]` の許可引数を使う場合は、公開入口からは常に false、テスト入口からは停止点を設定して true を渡す。helper は既存の `inspect_indexed` と同様に終了時に以前の推論状態を復元する。コンパイルが更新する宣言、モジュール、キャッシュは検証ごとに隔離した engine に留める。
- `discover_module_items` は inline を複製し、ファイル由来のものを読み込んで解析し、共通のマップに入れる。どちらも `infer_module_items` → `compile_module` → `run_prepared_items` を通る。設定は root と子で共有するため、各呼び出しで `lower_items` と `eval_code` より先に停止する。子が返した AST は `Decl::Mod` に戻されるので、入れ子を含めてルートの AST から確認できる。選択の隔離は impl の試行推論だけに使われ、モジュールのコンパイルには入らない。
- root、inline と file-backed の子に VM 上でのみ観測可能な式を置き、評価が起きないことと AST が特殊化済みであることを確認する。既存の選択確定後テストは停止位置を維持する。通常の経路と公開シグネチャに停止モードを追加せず、`compile_module`・lowering・VM の変更は不要。

### Stage 3b の実装記録

- 既存 Starlet の候補列に手続き名を載せ、callee を Starlet 名前空間で解決する。引数パターンを一つのスコープで解決し、本体を既存の参照・型注釈解決へ通す。定義と呼び出しの型等式は既存 solver に渡す。候補 ID の追加保存は不要だった。手続きから呼ぶ Starlet の残余 trait 制約は呼び出し側へ伝播する。具象型の未充足制約も既存のテンプレート処理では scheme に残り得るため、対応する impl がない場合の失敗は実際に特殊化して検証する。
- 特殊化は既存の Starlet 適用で callee を具体化済みの `Proc` に置換し、引数と本体を特殊化する。`ProcCall` とその型および purity を残す。`CacheKey::Starlet` に既存の正規化済みシグネチャを使い、閉包性ではパラメータ束縛、本体、callee、引数を扱う。
- 索引更新前の公開ゲートを残し、テストビルドでのみ private の共通 submission に検査済み手続きの通過を指定できる。選択確定後と特殊化後の停止点は `InferenceOverloads` で管理し、モジュールの既存経路を共有する。
- 合法なソースのモジュール項目に評価対象の `ProcCall` は現れず、宣言の scheme は既存設計どおり遅延特殊化される。特殊化の検査では、submission が登録した手続きの型付きテンプレートを複製し、既存 `apply_items` に渡して本体の呼び出しを特殊化する。テスト用の起動 AST は導入しない。別のテストで root と inline／file-backed の子を通し、通常の評価対象式が特殊化され、lowering と評価が行われずに停止することを検証する。

### Stage 3b のレビュー対応

- **S3b-R1。** `infer.rs` の `FieldAccess`、`IndexAccess`、`TupleAccess` は基底式を推論してから、単一フィールド構築子で包まれた値を処理する分岐で、推論済み基底式を一時ブロックへ複製して再度 `infer_expr` に渡す。基底式が `ProcCall` の場合も同じ経路を通り、`IndexAccess` は推論済み添字も複製する。定義の `Proc` は Starlet の推論で型が付き、呼び出し位置に具体化済みの `Proc` が現れるのは apply 段階である。通常の処理でその定義ノードを再推論する経路は確認されなかった。
- Stage 1 より前から、低レベル `infer_expr` は解決済み式を受け取り、`Expr.ty` があれば制約を再生成せずに返す。`has_inference_overloads` は `solver.rs` の選択追跡用で、検査済み AST を示す情報は持たない。Stage 1 の暫定拒否から引き継いだ分岐を撤去し、既存の早期 return に統一した。型付き手続き AST を低レベル推論へ再入力するテストと、ラップ型への三種のアクセスを検証するテストを追加・更新した。公開 submission の入力契約と索引更新前のゲート、Core IR の暫定拒否は維持する。
- **S3b-R2。** 多相な `relay!` が多相な `id!` を呼ぶテンプレートを既存のテスト用入口で推論し、`Int` と `Bool` の両方で特殊化した。各階層で本体の由来、パターン、引数・戻り値型、overload の確定、pure／impure／評価対象外の属性を検証する。キャッシュ無効時、4 件の miss 時、具体化済みの入れ子ごと再利用する 2 件の外側 hit 時の AST が等価であることも確認する。この検証に伴う特殊化処理の変更はない。

Stage 3b と S3b-R1・R2 は正式承認済み。Stage 3 は完了した。
