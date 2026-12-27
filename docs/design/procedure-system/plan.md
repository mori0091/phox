# 手続き機構の実装計画

## ゴールと調査範囲

[仕様](spec.md)を PR #44 後の通常のコンパイル経路で実現する。定義の登録からモジュール間の呼び出し、型推論・特殊化、評価までを同じ経路で扱う。調査の基準コミットは `fc5bcf09e49b767e36da9efaa8886b0ab89e7cf3`、旧 PR #43 の先端は `81fded897817d31898fa72f69cb1458c938c77bf`、共通祖先は `cbe1a78599375f19c352930835d240c8fd841aa0`。旧実装の差分は共通祖先からの変更と、基準コードとの対応を調べた。各段階の設計案と判断の経緯を本文に記録し、最終的な実装と検証の対応は [Stage 6 の仕様照合](#stage-6-の仕様照合) にまとめる。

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

### 基準コミットでの実測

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

## Stage 4a の調査と Stage 4b の実装案

### 現行経路と責務

- `src/api.rs` の `run_prepared_items` は、`compile_prepared_items` で名前解決・型推論・制約解決・選択確定・特殊化を完了し、`lower_items` で `CoreIR::lower` と `VMIR::lower` を呼ぶ。生成されたグローバル定義を engine に加え、`eval_code` が `VM::run` にトップレベルのコードを渡す。`module_compilation.rs::compile_module` も子に同じ処理を使う。
- `src/coreir.rs::lower_global_item` は `NamedType` から構築子グローバルを生成し、トップレベルの束縛をグローバルに、評価項目を `expressions` に置く。`SchStarlet` は遅延特殊化用の宣言なのでコードを生成しない。これは手続き定義にも適用し、手続きが使われる位置でのみ特殊化済みの定義を変換する。`lower_expr` が `Abs`、`App`、`Match` を対応する Core IR に写し、`lower_local_items` がブロックを `Let`／`LetRec` の列にする。
- `src/vmir.rs::lower_expr` は `Local` を環境末尾から検索して de Bruijn index にする。パターンは `lower_pat` が走査し、VM の `match_pat` が同じパターン順で束縛を追加する。変数パターンの `Lam` は引数アドレスを束縛し、複合パターンの `Lam` は `Code::lam_p1` で受け取った値を `Match` する。`Let` は RHS を外側環境で lower してから本体側に束縛を足し、`Code::let_p0` が単一 arm の `Match` を作る。
- `src/vm.rs::run_app` は引数を先に評価する。`run_whnf` が値またはラムダのクロージャを保持し、`run_kapp`／`apply` がクロージャの捕捉環境に引数を追加する。`run_kmatch` は評価済みの値を照合し、選ばれた本体でのみ束縛を有効にする。未照合なら `NonExhaustiveMatch` を返す。`GlobalVar` は `run_global_access` が正準名からグローバルのコードを空の局所環境で開く。正準なグローバル参照はインライン化した手続きでも呼び出し側の同名局所変数に捕捉されない。
- Core IR の既存 lowering で AST の型を使うのは主に配列の型別表現の選択。`Proc` 型の引数・結果や purity を VMIR／VM に持ち込む必要はない。`ProcCall` 固有の規則はその構造から lowering し、通常の `App`、構築式、条件、添字、ブロックの処理と Stage 0 の評価順を保つ。purity は AST の情報として保持し、IR の並べ替えや最適化には使わない。

### 呼び出しとスコープ

複数・単一引数では、引数式を Core IR に再帰的に変換してソース順に保持する。callee の本体を一つの Core IR にし、パラメータ列の逆順に `Lam` を巻く。元の順序で一時変数を左から適用し、適用の外側に一時束縛を逆順に巻いて、最外の `Let` が第一引数を評価する形にする。さらに、この束縛列全体を既存の Unit 適用で閉じる。

```text
App(
  Lam(_, Let(Var(t0), e0,
         Let(Var(t1), e1,
           App(App(Lam(p0, Lam(p1, body)), Var(t0)), Var(t1))))),
  Unit
)
```

- 外側の `App` は Unit とクロージャを評価し、呼び出し内部に入る。各 `Let` の `let_p0` は RHS を WHNF まで一度だけ評価し、一時変数に束縛して次の `Let` へ進む。末尾のカリー適用が先に読むのは右側の一時変数で、値は評価済みである。パラメータパターンは先頭から照合され、最終照合の成功時だけ本体が一度評価される。先頭で失敗しても全実引数の先行評価は済んでいる。途中の実引数自体が失敗した場合、後続束縛と本体には到達しない。
- Unit 適用を加える理由は局所環境の隔離にある。現行 VMIR の `Let` は渡されたシンボル列に束縛を足し、`Match` の対象式などは親のシンボル列をそのまま使う。呼び出しを裸の `Let` として挿入すると、対象式内部の一時束縛が後続の arm の de Bruijn index に混入する。一方、`App` の関数側は環境を複製して lower され、引数側の Unit は束縛を作らない。既存の VMIR・VM を変更せず、合成した局所束縛を呼び出し内部に閉じられる。既存式のスコープ処理全体の修正は今回の対象外。
- 一時変数は既存の `Symbol::Local` を使う。`?globalN` と VMIR の `?` とは別の、lexer の識別子開始文字に含まれない `?proc_argN` を専用の内部接頭辞とする。各呼び出しの引数番号で区別する。同じ名前は呼び出し間で再利用できる。ネストした呼び出しが外側の合成一時名を参照することはなく、内側の束縛は前述の境界から漏れない。外部 AST の局所束縛と局所参照には、後述の S4a-R2 に従って予約名の検査を加える。公開の低レベル `CoreIR::lower` でも、この接頭辞を局所束縛・局所参照に使わない入力契約を明記する。名前空間、全 AST の使用名収集、新しい VM 側識別子は不要。
- パラメータ束縛は既存の `Pat` をそのまま使う。タプル、ADT、レコード、配列の複数束縛も既存のパターン変換と照合が扱う。各実引数はパラメータのスコープ外にあり、同名の呼び出し側変数を参照できる。戻り値は通常の `Term` であり、本体が返すラムダも実行時に必要な局所値を捕捉する。
- ゼロ引数では `App(Lam(_, body), Unit)` 一段で起動と隔離の両方を行い、一時変数や二重の Unit 適用は不要。Unit は Core IR 内部だけに存在し、AST の `Type::Proc([], result)` とソースのアリティは変更しない。単独の `Proc` は値として lower せず、具体化済み callee の構築子として呼び出し分岐で消費する。

### 内部起動項目と submission

- `api.rs` に非公開の submission 入力の区別を用意する。通常モードは既存のモジュール項目列、ホストモードは現在の `RefModule` と本体の未解析 `Expr` 一つを受け取る。後者を `Item::expr(ProcCall(Proc([], Block([Expr(body)])), []))` 一件に正規化する。もともと `Block` ならそのまま本体に使う。専用の公開実行 API や AST の公開ノード種別を増やさない。Stage 5 の REPL は式をパースしてこの内部 submission を使う。
- `validation.rs` の非公開入り口で、生成した `Proc([], body)` を既存の `procedure` で検査してから外側の call にする。callee の purity は `None`、生成した call は `Some(Impure)`。本体に適用する規則は普通の手続き本体と同じで、追加の権限を持たせない。詳細は後述の S4a-R3 を参照。
- 非公開の起動項目をルートで処理するときだけ、生成した callee の `Proc` を既存の式解決に渡し、解決済み callee を call に戻す。通常の `Resolver::expr` の call 分岐は名前参照を要求する。生成項目は `Expr` なので、provider 準備と解決後の `infer_module_items` の通常式経路を共有する。既存の `Proc` 推論が空のパラメータと局所ブロックを扱い、`ProcCall` の型等式が値の結果型を返す。solve／freeze／apply を通常どおり通し、内側の名前付き呼び出しを特殊化する。外側 callee 自身には登録済み候補がなく、既存の apply がその本体を走査する。
- ホスト submission は宣言を持たないため、採用済みモジュールの既存の宣言索引・import index・型環境を使い、子の discovery・宣言登録や import の再構築は必要ない。共通 submission の準備で入力形を区別し、`with_compilation_state`、`run_prepared_items` とその後の処理は共有する。通常の式と同様、`visit_source_declarations`、`source_starlet_ids`、`register_item` の登録対象に起動項目は入らない。ブロック内の束縛は `InferCtx::duplicate` の局所環境と VM の局所環境に閉じる。既存の provider 情報の参照・転送は通常の式と同じ。
- `CoreIR::lower_global_item` は起動項目を `expressions` に置く。予約された起動名、Starlet テンプレート、グローバル束縛は作らない。通常の `CoreIR::new` が準備する組み込みグローバルは既存経路と同じで、起動による新しいキーは追加されない。`run_prepared_items` の既存の `(vm::Term, TypeScheme)` を返し、外側の内部 Unit ではなく本体の値と推論済み結果型を返す。
- 推論サイトと保留型の状態は `with_compilation_state` で成功／エラーの双方から復元する。宣言のない普通の式と同様、成功時に保持できるキャッシュは正規化済みの型と既存の宣言 ID に紐づくものだけとし、起動項目固有のキャッシュキーは作らない。検査失敗は engine の更新前、後続処理の失敗は共通 submission の既存のキャッシュ消去方針を適用する。推論用 ID や既存 provider の情報まで巻き戻す必要はない。VM の実行エラーでも起動宣言や束縛の後処理は不要であり、既に起きた I/O はそのまま観測される。

### 暫定拒否の整理と実装順

| 箇所 | Stage 4b の扱い |
| --- | --- |
| `api.rs::submit_items` の `has_procedures` と `allow_procedures` | lowering と実行テストが揃った時点で暫定拒否とテスト専用許可を外す。定義と import は通常 submission で受け入れる。通常／ホストの区別は validation の入口に残す。 |
| `validation.rs` の定義位置・呼び出し文脈・callee・入力メタデータ・型注釈 | 言語仕様と公開の parser-equivalent 契約に由来する検査として維持する。ホストの一件だけを検査する経路を追加する。 |
| `coreir.rs::lower_expr` の `ProcCall`／`Proc` と型ベースの一律拒否 | `ProcCall` は具体化済み callee の構造を消費する。アリティ、解決済み選択、purity を再検査しない。低レベル公開入口から来た単独 `Proc` や具体化されていない callee は、実装状況ではなく lowering の入力契約を示す診断にする。型ベースの一律拒否は用途を終える。不正な直接 AST の配列型は、型を必要とする既存の配列分岐で診断する。 |
| `typesys/infer.rs` の `RawStarlet(Proc)` と `reference_resolution/types.rs` の `RawType::Proc` | 前者は解決済み宣言を要求する低レベル契約の診断に更新。後者はソース注釈に内部手続き型を使えないという検査なので維持し、未実装という診断から入力不正の診断に切り替える。 |
| テストの `CompilationStop` | 選択確定後／特殊化後の AST 観測は保持する。正規の通常 submission で合法な手続き宣言のテストを行い、実行テストは停止点を指定せずホスト submission を使う。既存の拒否テストは、引き続き不合法な入力と、今回受理する合法な定義とを個別に検査する。 |

1. `coreir.rs` で呼び出しの lowering と一時束縛の範囲を実装し、直接の Core IR／VM テストで順序とスコープを確認する。既存の VMIR、VM の変更は不要。
2. `api.rs`、`api/validation.rs`、`api/compilation.rs` と `reference_resolution/types.rs` の既存式解決を使い、非公開のホスト入力を既存の処理へ接続する。入力診断とフェーズ境界を整え、`api/compilation/procedure_tests.rs` と `tests/procedure_system.rs` の検証を更新する。
3. 合法な定義とホストの起動に対する暫定ゲートを外し、通常の呼び出し拒否、ホストの状態管理、全回帰を確認する。完了条件は、特殊化済み AST の構造が既存 Core IR に変換され、両 submission 経路の入力契約と承認済みの評価規則が実行テストで成立すること。

### 実験とテスト計画

Stage 3b の既存 release ライブラリにリンクした一時 Rust プログラムから、合成した `CoreExpr` を `VMIR::lower` → `VM::run` に渡した。観測は既存の `Builtin::Write` を使用した。これは候補 Core IR の検証であり、手続き構文を実行した結果ではない。

| 実験 | 結果 |
| --- | --- |
| 二つの引数、先頭引数を本体で二度参照 | マーカー `01B`、戻り値 `(10, 10, 20)`。各引数と本体のマーカーは一回ずつ。 |
| 第一パラメータのリテラル照合が失敗 | マーカー `01` の後に `NonExhaustiveMatch(Val(I64(1)))`。本体のマーカーなし。 |
| Unit 起動の本体がラムダを返す | マーカー `Z` が一回。返したラムダの適用結果は `7`。 |
| `match` の対象式として呼び出しを挿入 | 裸の `Let` は arm の外側変数参照で `VariableNotFound(2)`。Unit 適用で囲むと `42`。 |
| 入れ子と、呼び出し側とパラメータの同名局所変数 | マーカー `IO`、戻り値 `(1, 42)`。 |

- 実行テストは、ゼロ・単一・複数引数、リテラルと複合パターン、スコープを閉じた入れ子と未使用の引数・束縛、通常値・ADT・配列・レコード・捕捉するラムダの返却を含める。多相・オーバーロード・trait 制約、Stage 3b の `relay!` → `id!`、モジュール間の import・alias・re-export も VM の値と型で確認する。
- Stage 0 の `::std::io::print` または既存 `Builtin::Write` で短いマーカーを出し、テスト subprocess の出力と戻り値を別々に照合する。左から右、一度限り、先頭の照合失敗前に後続引数を完了、本体を一度だけ、引数評価自体が失敗した場合の停止、入れ子の評価順を検査する。同じ入力でキャッシュ無効・miss・hit の出力と値を比較する。
- 通常適用、タプル、ラベル順が記述順と異なるレコード、汎用・各型別配列、ADT 適用、直接の `Con` は [既存順序](#現行コードから導出した順序) を期待値にする。条件と match は対象式の後に選択枝だけを評価し、ブロックでは未使用の束縛も実行されることを確認する。特に `match` の対象式や通常適用の引数に手続き呼び出しを置き、その周囲の局所参照が正しいことを確認する。
- ホストテストは現在のモジュール・子モジュールの名前解決、任意の式とブロック、値と型、同一 engine での反復、宣言 ID・型環境・グローバルに起動用の名前／束縛が増えないことを確認する。名前解決、型推論、特殊化、パターン失敗による実行エラーのそれぞれの後で正常な起動を行い、通常 submission でのトップレベル呼び出し・偽装匿名 callee の拒否も検証する。純粋式と `use`、合法な手続き定義のロードに副作用がないことを確認する。
- AST 観測テストを維持し、Core IR の形が既存のノードだけで構成されることと、不正な直接 lowering 入力への診断を検査する。release build、unit／回帰、doc test、`git diff --check` を実行する。VM の仕様変更、REPL の接続、新しい設定や仕様判断は本案に含まない。

### S4a-R1 の確認結果

`vm.rs::Code` のファクトリが生成するコードと、外側の環境に対する本体側の追加スロットを以下に示す。`b(p)` はパターン `p` が束縛する変数の数。VMIR は `lower_pat` の走査順で名前を積み、VM は `match_pat`／`run_kmatch` で対応する値を積む。

| ファクトリ | 変換と本体の環境 | 現行の使用箇所 |
| --- | --- | --- |
| `lam(e)` | `Lam(e)`。適用で捕捉環境に実引数のスロットを一つ追加する。 | `vmir::lower_expr` の変数パターンと builtin、下記ファクトリ |
| `app(f,x)` | strict `App(f,x)`。引数 `x`、関数 `f` の順に評価し、関数の環境に引数を一つ追加する。 | `vmir::lower_expr` の `App`、`let_`、`clo` |
| `let_(x,e)` | `app(lam(e),x)`。`e` は RHS の値を一つ追加した環境で実行する。 | `block`、`let_p1` |
| `letrec(x,e)` | `LetRec(x,e)`。予約スロットを一つ追加して RHS を評価し、そのスロットを埋めて本体へ進む。 | `vmir::lower_expr` の `LetRec`、VM の `run_letrec`／`run_kletrec` |
| `block(xs)` | 空なら Unit。末尾を結果とし、先行式を `let_` で順に評価する。各先行値は一つのスロットに入る。 | `VMIR::lower` のトップレベル式列。ソースの局所ブロックは Core IR の `Let` 列を使う |
| `clo(t,args)` | 引数数の `lam` を巻き、引数列順に左畳み込みで `app` を作る。引数評価は逆順で、各適用で一つずつ積むため、構築命令が受け取る値の並びは元の順序。 | `vmir::lower_expr` のタプル、レコード、配列、直接の `Con` |
| `lam_p1(p,e)` | `lam(match_(Var(0),[(p,e)]))`。引数スロット一つと `b(p)` を追加する。 | `vmir::lower_expr` の変数以外のラムダパターン。`?` は先行する引数スロットの場所取り |
| `let_p1(p,x,e)` | `let_(x,match_(Var(0),[(p,e)]))`。RHS 用の一つと `b(p)` を追加する。 | 現行ツリーに呼び出し元なし |
| `let_p0(p,x,e)` | `match_(x,[(p,e)])`。本体の環境に入るのは `b(p)` だけ。対象値を保持する継続用領域は局所環境のスロットと別。 | `vmir::lower_expr` の `Let` |
| `match_(x,arms)` | `CSeq(x,KMatch(arms))`。対象式を評価し、選択 arm に `b(p)` だけ追加する。 | `vmir::lower_expr` の `Match`、パターン用ファクトリ、`Code::if_` |

- `lexical.rs::Resolver::expr` は局所ブロックのスコープを push/pop する。`coreir.rs::lower_local_items` はブロックを `Let`／`LetRec` に展開し、名前の可視範囲は各本体の木構造で表す。ここに独立したブロックノードはない。裸の `Let` を式位置に置くことを禁じる Core IR の契約は確認できず、通常のソースから実際に生成される。
- `vmir.rs::lower_expr` の `Match` は対象式を親の環境に直接 lower し、その後で arm 用に複製する。対象式が `Let` の場合、そこで増えた名前が arm の添字計算に残る。一方、実行時の `run_cont_with` は対象式の評価前に環境を捕捉し、`run_kmatch` は対象内の束縛を arm に引き継がない。通常のソースの `match` と、Core IR で `Match` に展開される `if` で、対象内の `Let` と arm の外側変数が組み合わさると同じ問題が起こり得る。直接の問題は VMIR の環境を共有する境界であり、`let_p0` 自体のスロット数は正しい。
- 実験した通常ソースと結果は下記のとおり。いずれも期待値は `42`。Stage 3b の release ライブラリにリンクした一時プローブから `PhoxEngine::with_boot_fixture().run` で実行した。

| ソース | 現行結果 |
| --- | --- |
| `{ let x = 42; match ({ let y = 1; y }) { _ => x } }` | `runtime error: local variable not found: ?1` |
| `{ let x = 42; let z = { let y = 1; y }; match (z) { _ => x } }` | `42` |
| `{ let x = 42; match ((\_. { let y = 1; y }) ()) { _ => x } }` | `42` |

- VM コードの実験では、外側を `Code::let_(Code::int(42), inner)` とし、`inner` を `let_p0(Pat::Var, int(7), Var(1))` と `let_p1(Pat::Var, int(7), Var(2))` にすると両方 `42`。`let_p1` で同じ `Var(1)` を使うと RHS の `7` になった。工場関数だけ差し替える案は VMIR の添字と一致せず、親の環境が共有される問題も解かない。
- 合成した一時束縛には隔離が必要なので、既存案の `App(Lam(_, chain), Unit)` を採用する。`App` の関数側を別環境で lower する既存規則を利用し、新しい VMIR 経路を作らずに既存不具合を回避できる。ゼロ引数は同じ構造で直接本体を起動する。代わりに非ゼロ引数の chain を `Match(Unit,[(Wildcard,chain)])` の arm に入れても、arm の環境が複製され、追加の束縛なしで隔離できる。Stage 4a の Core IR プローブでこの一行を置き換え、`01B → (10, 10, 20)`、第一パターン失敗時の `01`、対象式の外側参照の `42`、入れ子の `IO → (1, 42)` が同じになることを確認した。採用案では引数の有無で別の隔離構造を増やさない。
- Stage 4b では `Let` が VMIR の既存 `let_p0` に下がること、合成内外の添字が一致することを `match`／`if` の対象式、複数束縛、入れ子の実行テストで確認する。通常ソースで再現した既存の VMIR の問題は別件とし、今回の変更や回帰テストで失敗を仕様化しない。

### S4a-R2 の確認結果

- lexer の通常識別子は ASCII 小文字または `_` から始まる。`?proc_argN` を一つのソース識別子として生成できない。一方、現行の直接 AST の `binding` は `ordinary_symbol` を呼んだ後、`Local` または単一成分の相対未解決名を許す。`ordinary_name` は手続き名の形を判定し、`?proc_arg` は検査しない。従って、予約名の束縛を既に拒否している根拠はない。
- 普通の `ExprBody::Var` は `Resolver::reference(..., lexical = true)` を経由する。入力が `Symbol::Local` でも、現在の局所スコープ列に名前がなければ `Unknown` となり、グローバル候補へフォールバックしない。束縛がある場合は `Resolver::bind`／`reference` が同じ局所名を後段へ渡す。`lexical = false` の呼び出しでは既成の `Local` が早期 return し得るが、通常の値参照の分岐ではない。名前付き手続きの callee は submission で `Unresolved(Path)` を要求し、構築子位置は値参照 `CoreExpr::Var` への変換に使われない。
- 一時プローブで `run_items` に `Item::expr(Expr::expr(ExprBody::Var(Symbol::local("?proc_arg0"))))` を渡すと `unbound variable` になった。同じ参照を `Expr::block` に入れ、前に `Stmt::Let(Pat::Var(Symbol::local("?proc_arg0")), Expr::int(17))` を置くと `17` になった。つまり通常の名前解決は未束縛参照を防ぐが、直接 AST で実際に束縛された同名局所を後段で一時変数が隠す可能性がある。直接の Core IR プローブでも `Let(Var(?proc_arg0), 1, Var(?proc_arg0))` は `1`。外側に `Let(Var(?proc_arg0), 17, App(Lam(_, ...), Unit))` を置いても結果は `1` で、元の `17` を参照すべき場合に生成名が衝突することを再現した。名前解決を省いた低レベル入力では、束縛のない参照も同じ生成名を参照し得る。
- Stage 4b では予約接頭辞の判定を既存の validation に追加する。`ordinary_symbol` の `Local` と単一成分の相対 `Unresolved` に適用し、局所の変数参照と `binding` の双方を拒否する。`binding` を通るパラメータや配列 rest も対象に含まれる。通常 submission とホストの本体は同じ検査を使う。正準グローバルは局所参照と別であり、検査を一律にラベルや修飾済みグローバルへ広げない。公開 `CoreIR::lower` は予約接頭辞を局所束縛／局所参照に使わない、解決済み・特殊化済み AST を要求する。前段で確定した条件の再検査や使用名の全体収集は追加しない。
- 通常 submission とホスト本体に対して、裸の予約名参照と、同名を束縛してから参照する直接 AST を、それぞれ `Local` と単一成分相対名で拒否する。パラメータおよび配列 rest の予約名も検査し、有効な局所名のシャドーイングと入れ子の一時名再利用は実行テストで確認する。

### S4a-R3 の確認結果

- ホスト入力が渡すのは本体式だけ。非公開の起動準備がこれをブロックと空パラメータの `Proc` に包み、`Validator::procedure` を一度呼ぶ。再帰的な `Validator::expression` へ渡るのは既存の `Context::Procedure` のみ。匿名 callee を許可するフラグやホスト用文脈を渡さない。検査が成功してから処理系が一件だけ `ProcCall(callee, [])` を作り、`Some(Impure)` を設定する。
- 内部起動項目の区別はルートの非公開 submission 入力に保持する。名前解決時には、生成済みの一件の callee を `TypeResolver` の既存式解決で処理して call に戻す。通常の `Resolver::expr` を匿名 callee に対して再帰的に緩めない。子モジュールは既存の通常項目経路を使う。その後の provider 準備、型推論、選択確定、特殊化、lowering、VM 実行は共通。
- 通常の `validate_callee` は `Var(Unresolved(path))` を要求し、`Validator::expression` は評価対象位置の単独 `Proc` を拒否する。`Abs` の本体は `Ordinary` に切り替わる。`validate_expr_metadata` は推論型・overload・解決済み注釈を拒否し、入力の purity 値は導出し直す。入力 AST の構造やメタデータが起動権限を与えることはない。
- ホスト本体の直下とブロック／引数の子で、手作りの `ProcCall(Proc([], ...), [])` と単独の `Proc` を拒否する。通常ラムダ内の名前付き手続き呼び出しも拒否する。偽装した `ty`／`overload`／`purity` でこの検査が迂回されないこと、合法な名前付き呼び出しを含む本体は生成した最外側の一件から実行できることを確認する。

Stage 4a と S4a-R1〜R3 の設計は正式承認済み。Stage 4a は完了した。

### Stage 4b の実装記録

- `coreir.rs::lower_procedure_call` は具体化済みの callee からパターンと本体を取り出し、`?proc_argN` の局所束縛を外側から実引数の順で評価する。元のパラメータへの適用は実引数の評価後に行い、Unit 適用で一時束縛を囲む。ゼロ引数では Unit 適用がそのまま本体の起動になる。VMIR・VM は変更せず、purity は AST に留める。
- `validation.rs` で、局所名または単一成分の相対名として受け取った予約接頭辞を、既存の参照・束縛検査で拒否する。ホスト起動は `prepare_host_entry` が手続き本体を先に検査してから、一件だけ匿名 call を作る。通常の名前解決は名前付き callee を引き続き要求する。
- `Submission::Host` は既存モジュールの索引を使い、ルートで生成した一件の callee だけを既存の式解決へ渡す。その後は通常の型推論・制約解決・特殊化・lowering・実行を共有する。起動用の宣言やグローバル、キャッシュキーは生成しない。状態の復元とエラー時のキャッシュ消去は通常 submission と共通。
- 未実装を示す暫定拒否とテスト専用許可を撤去した。通常の定義と import は受理し、呼び出し文脈、入力メタデータ、内部型の検査は維持する。低レベルの lowering は具体化された callee と解決済み AST を前提とし、単独 `Proc`、具体化されていない callee、型情報の不正な配列を診断する。`CompilationStop` は AST の観測に利用する。
- 手続きとは独立した [VMIR の局所環境の問題](https://github.com/mori0091/phox/issues/45) を GitHub Issue に記録した。手続き側は合成した呼び出しスコープを隔離し、既存の VMIR には変更を加えない。
- 実行テストの作成中、[括弧内の型注釈が失われる既存の構文解析不具合](https://github.com/mori0091/phox/issues/47) も再現した。独立した GitHub Issue に記録し、テストでは固定シグネチャの既存組み込み整数演算を使った。

### Stage 4b のレビュー対応

- S4b-R1 は、実引数のブロックが後続引数と手続き本体の添字計算に与える影響を確認した。`lower_procedure_call` は各引数を `Let` の RHS に置く。`vmir.rs::lower_expr` は RHS を環境の複製で lower してから、元の環境に一時変数だけを加える。引数内の束縛は後続引数や本体へ漏れない。既存の `Match` の対象式はこの複製を行わないため、同じ種類のブロックでも扱いが異なる。内部起動の `pair!({ let y = 1; y }, x)` と、通常の `Let` の RHS に同じブロックを置く対照例は期待どおり `(1, 42)` だった。RHS 内に問題の `Match` を置くと従来の `?1` エラーが再現した。実測と再現コードは [VMIR の GitHub Issue](https://github.com/mori0091/phox/issues/45) に追記した。
- S4b-R2 は、局所束縛を含むホスト起動の前と成功直後に非永続化を検査する。現在のモジュールの宣言索引と import index は件数に加えて内容を比較し、グローバル環境と `temporary4` の型スキームの不在も調べる。別の起動から `temporary4` を参照できないことの検査は維持する。

Stage 4b と S4b-R1・R2 は正式承認済み。Stage 4 は完了した。

### Stage 5 の実装記録

- REPL の通常式とロードしたファイルは既存のモジュールパーサーを通り、得た項目を `run_items` に渡す。`:run` はコマンド語の直後で切り分けた式を、既存の `ExprParser` で一度解析する。`UnrecognizedEof` は通常入力と同じ継続プロンプトで処理し、式がない場合は使用法を表示する。ロードしたファイルの内容は REPL コマンドとして解釈しない。
- `PhoxEngine::run_host_expression` は crate 内の橋渡しで、現在のモジュールと式を `Submission::Host` に渡す。REPL は起動用 AST を生成せず、既存の実行結果とエラー表示を共有する。Stage 4b の未使用属性を撤去した。
- REPL の subprocess を使う回帰テストは、定義、import・alias、単行と複数行の起動、値と型、手続き呼び出しの文脈制約、エラーからの復帰、局所束縛の非永続化、ヘルプ、ロードとコマンドの境界を検証する。

Stage 5 は正式承認済み。実装とレビュー結果は `03a40ac610e9ed960515a4225792cf263b38520a` に収録した。

## Stage 6 の仕様照合

| フェーズ | 入力と引き渡す保証 | 主な検証 |
| --- | --- | --- |
| 字句・構文 | `token.rs` と `grammar.lalrpop` が既存の演算子境界を保ち、モジュールレベルの手続き定義と名前による呼び出しを AST にする。引数には既存のパターン構文を使用する。 | `tests/procedure_system.rs` の字句・構文・演算子テスト。ゼロ・複数引数、修飾名、import、alias、値としての参照、trait／impl メンバー、手続き型構文を確認する。 |
| Submission と純粋性 | `api/validation.rs` がルートと discovery が採用した子 AST を索引更新前に検査する。手続きの構造、非第一級性、呼び出し文脈を確定し、評価対象式に属性を付ける。直接 AST も同じ入口を通る。ホストの最外起動式は入力本体の検査後に生成する。 | `api/validation/tests.rs` と `tests/procedure_system.rs` で通常ラムダ、偽装メタデータ、inline／file-backed モジュール、分岐と入れ子、属性保存、失敗時の索引・状態を確認する。 |
| 参照解決 | `reference_resolution/lexical.rs` が検査済みの呼び出しを Starlet 候補集合に解決する。既存の宣言 ID と import index を共有し、修飾名、explicit／wildcard import、alias、再公開を扱う。 | `procedure_calls_use_the_resolved_import_provider` で直接名・修飾名・再公開経由の候補 ID を照合し、`host_executes_specialized_types_and_resolves_the_current_module` で値と型まで確認する。 |
| 推論と制約解決 | `typesys/infer.rs` がパターン・本体を推論し、callee の型を引数列と結果から作る `Type::Proc` と単一化する。`api/compilation.rs` の既存フローが制約を解決して候補を確定する。通常コンパイルで構文、文脈、purity を再検査しない。 | `tests/procedure_system.rs` の内部型テストおよび `api/compilation/procedure_tests.rs` で部分適用、アリティ、引数型・結果型、trait 制約、曖昧性、既存の `*let` と同じ登録順の制限を確認する。 |
| 特殊化 | `typesys/apply_trait_impls.rs` が確定した型と保持された候補集合を使い、実行位置の callee を具体化した `Proc` に置換する。呼び出し自体と impure 属性を保持し、キャッシュには呼び出し箇所との合成前の属性を保存する。 | `polymorphic_procedure_bodies_specialize_nested_calls` が各階層の型・本体・purity と選択の解消を確認する。キャッシュの無効・miss・hit、型別の分離、閉包性も検証する。 |
| Lowering と実行 | `coreir.rs` が特殊化済みの呼び出しを、Unit 適用で隔離した `Let` 列と既存の `Lam`／`App` に変換する。引数を左から一度ずつ評価し、全引数の完了後に照合し、本体を実行する。IR は purity を参照せず、VMIR と VM は既存の処理を使う。 | `specialized_calls_lower_to_scoped_strict_bindings` と `api/compilation/procedure_execution.rs` で引数・照合失敗、本体の実行回数、局所環境、クロージャ、通常式の既存順、キャッシュ間での出力と結果の一致を確認する。 |
| ホストと REPL | `repl.rs` が `:run` の式を現在モジュールの非公開のホスト submission に渡し、`api.rs` が共通のコンパイルと実行を行う。起動名やグローバル束縛を登録せず、値と型を返す。 | 実行テストが失敗・反復後の状態を、`repl_runs_procedure_bodies_and_recovers_after_errors` がバイナリで異常系からの復帰、通常入力、ロード、単行・複数行起動を検証する。 |

Stage 1〜3 の `ProceduresUnavailable`、公開 submission の暫定拒否、テスト用の許可ゲートは撤去済み。Stage 4b のホスト起動に付けた `allow(dead_code)` は Stage 5 で撤去済み。名前付き callee の構造診断と `CoreIR::lower` の未特殊化 callee・単独の `Proc` に対する診断は、独自に呼べる低レベル API の入力契約を維持する。テストビルドの `CompilationStop` は選択後・特殊化後の保証を評価前に観測するために使用する。旧 PR #43 の専用ブロック、pure／impure の文法分離、型ベースの purity 制約、DynArray は導入されていない。VMIR、VM、CLI のエントリポイントに基準コミットからの差分はない。

既存テストとこの対応表を照合し、Stage 6 での処理系変更や同じ検証を繰り返すテストの追加は不要と判断した。基準コミットとのテスト差分は新規テストと、既存の AST／型走査で新しい variant を扱う分岐の追加だった。既存テストの削除、期待値の弱体化、新規の ignore はない。

### 残存課題

- VMIR の局所環境と括弧内の型注釈に関する既存不具合は [VMIR の局所環境](https://github.com/mori0091/phox/issues/45) と [括弧内の型注釈の消失](https://github.com/mori0091/phox/issues/47) に記録済み。
- S6-R1 で確認した [推論失敗後の Starlet 宣言 ID の残留](https://github.com/mori0091/phox/issues/46) は導入前の通常の `*let` と手続きで再現する。修正は別工程とする。
- `::std::io` の改訂後に purity に基づく静的評価・最適化を検討する。RTE／RTS、CLI の新しい起動方式、および宣言 ID の寿命と関連するオブジェクトファイル・差分コンパイル・リンカ／ローダは別工程。
