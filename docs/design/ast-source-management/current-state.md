# AST・ソース管理基盤の現状

調査基準は PR #53 マージ直後の `fa3400beea86764958d575d552b5006896c12f0f`。この文書は基準コミットの実装を記録する。レビューで確定した方針と Stage 1 の実装は [設計](spec.md) を参照。

## 入力と所有

| 入口 | 現在の経路と所有者 |
| --- | --- |
| CLI のファイルと標準入力 | [main.rs](../../../src/main.rs) がバッファを所有し、テキストを API に渡す。入力ファイル名は読み込み側にある。 |
| 公開 API | [api.rs](../../../src/api.rs) の `eval → run → run_mod` が借用した文字列を `parse → parse_items` に渡し、所有する `Vec<Item>` を得る。`run_items` は呼び出し元が構築した AST も受け取り、成功時にコンパイル済み AST を書き戻す。 |
| REPL | [repl.rs](../../../src/repl.rs) が入力バッファを組み立てて `parse` と `run_items` を呼ぶ。`UnrecognizedEof` で同じバッファに続きの行を追加し、再パースする。`:run` はコマンドを除いた式を `parse_expression` してホスト式の提出経路へ渡す。`:load` はファイルの本文でバッファを置き換え、ファイル名を後段に渡さない。バッファと AST の寿命は独立している。 |
| モジュール | [loader.rs](../../../src/api/loader.rs) が論理パスをロードパス上の実ファイルへ解決し、`(PathBuf, String)` を返す。[discovery.rs](../../../src/api/discovery.rs) の `discover_children` が親から再帰探索し、インライン本体を複製する。外部宣言の本体は読み込んだファイルから新たに parse する。結果は論理パスをキーとする所有 AST の表で、外部ファイルのパスは parse エラー文には使われるが AST に残らない。 |
| 起動時 | `boot` と `new_core` が core、prelude、std をファイルからロードし、現在は返されたファイル名を捨てる。利用者ルートの暗黙 import は固定文字列。[bootstrap.rs](../../../src/api/bootstrap.rs) では builtin ごとの署名を `parse_type` で解析する。プリミティブ宣言は構文入力なしで登録する。 |
| 単独パースと AST 入力 | `parse_items`、`parse`、`parse_expr`、`parse_type` と公開生成文法が利用可能。テスト、standalone resolver、候補適用のテストはこれらの AST を直接利用する。`infer_expr_scheme` などは AST 入力を受ける。 |
| 起動 fixture | [boot_fixture.rs](../../../src/api/boot_fixture.rs) は起動済みの環境、index、テンプレート等を保存して別の engine へ復元する。プロセス共通の `OnceLock<BootFixture>` で共有し、復元先で独立の engine 状態を作る。基準時点の fixture はソーステキストを保存しない。 |

Lexer だけが解析中の `&str` を借用する。AST、モジュール探索結果、登録済みテンプレート、キャッシュは構文データを所有し、元テキストを借用する型は持たない。相対位置を読み戻せる期間は、呼び出し元が元のテキストを保持する期間に依存する。

`submit` は宣言検証、探索、AST 複製と純粋性等の検査を行ってから、状態保存下で index と import を準備してコンパイル・評価する。[SubmissionSnapshot](../../../src/api/submission_snapshot.rs) はモジュール、共有シンボル環境、推論コンテキスト、宣言、impl、starlet、候補、VM globals を復元する。探索表、import、特殊化キャッシュについても API 側に復元処理がある。探索・parse の失敗は状態保存前に起こり得る。状態保存が失敗入力のソースの生存期間を決める構成では、どちらの失敗も扱えない。

## パーサーと位置

[build.rs](../../../build.rs) が LALRPOP を生成し、[lib.rs](../../../src/lib.rs) が `grammar` を公開する。[grammar.lalrpop](../../../src/grammar.lalrpop) は現在 `grammar;` で、`@L`、`@R` と手書きの組み合わせで範囲を組み立てる。リポジトリ内の生成パーサー呼び出しは API の ItemList、Expr、Type が中心。Program、Item、LocalItemList、LocalItem にも公開ルールがあり、grammar parameter の追加は直接利用者にも影響する。

[Lexer](../../../src/syntax/lexer.rs) は Logos のバイト範囲を `(start, Token, end)` として渡す。Logos が失敗したときは `token?` で範囲を落とす。LALRPOP のエラーは相対位置を持つ `ParseError<usize, Token, LexicalError>`。重複型注釈のように文法アクションが返すユーザーエラーにも相対範囲がある。公開の項目 parse は生のエラーを返し、`run_mod`、`parse_expr`、`parse_type` はメッセージ化する。外部モジュール探索はファイル名を付けてメッセージ化する。[error.rs](../../../src/error.rs) の一般エラーにソース管理への参照はない。

| 位置を保持する構造 | 主な範囲 |
| --- | --- |
| [Item と宣言](../../../src/syntax/ast/item.rs) | 項目全体。モジュールの名前と任意の本体、import の各枝や別名、宣言名。外部宣言と外部本体は異なるテキストに属する。 |
| [式](../../../src/syntax/ast/expr.rs) | 式、注釈、match arm、レコードのフィールド全体と名前、フィールド・タプル selector、`NameOccurrence` による名前参照。演算子の出現位置と糖衣展開した式全体の位置を区別する。 |
| [パターン](../../../src/syntax/ast/pat.rs) | パターン全体、配列の rest、レコードフィールド全体と名前、構築子の名前出現。 |
| [Raw 宣言と型](../../../src/syntax/ast/decl/raw.rs) | 型構文、型パラメータ、variant 全体と名前、レコード型フィールド全体と名前、trait head 全体と名前および各引数（各 RawType）、trait と impl のメンバー全体と名前、starlet 名。 |
| [解決済み宣言](../../../src/syntax/ast/decl/resolved.rs) | 型・trait・impl・starlet の名前や構成要素。解決済み trait head は全体、名前、意味上の引数に対応する `arg_spans` を保持する。standalone の `ResolvedItem` も項目・モジュール位置を保持する。 |

多くは `(usize, usize)` の組で、`ModuleDecl::body_span` はすでに `Option`。コンストラクター由来の式、注釈、名前、項目、パターン、型、フィールド、メンバー、解決済み trait head 等には `(0, 0)` が入り得る。文法の暗黙 unit、文字列の内部ノード、演算子 section の暗黙の束縛も確認対象。推論が合成するレコードメンバーの名前や solver 内で作る名前出現にも番兵値がある。範囲を持つ親と範囲のない子が共存する。相対オフセットにはソースの識別子がなく、型としては逆順、範囲外、UTF-8 途中を表現できる。

## コンパイル経路

| 処理 | 入力、結果、依存 |
| --- | --- |
| 探索・宣言 index・import index | parse 相当の項目と既存モジュールから子を探索し、宣言を先に index 化して import 経路を準備する。宣言 ID は論理パス上の宣言出現を識別する。前方参照や複数のオーバーロード候補にはこの段階の情報が必要。 |
| 宣言準備・名前解決・推論 | [compilation.rs](../../../src/api/compilation.rs) の `prepare_providers`、`infer_module_items` が provider のスキームや kind を準備し、子モジュールを必要な箇所でコンパイルする。型、trait、impl、starlet と通常項目に対応する resolver を呼び、項目を解決、登録、推論する。ローカル束縛の導入順や再帰宣言の可視性は維持する必要がある。 |
| 型推論・制約解決 | [infer.rs](../../../src/typesys/infer.rs) と [solver.rs](../../../src/typesys/solver.rs) は解決済みの名前と provider を使い、型、制約、選択状態を得る。汎用テンプレートは一般化できる制約を保持し、実行される参照は具体的な適用に進める必要がある。`solve_items` の後で `freeze_overload_items` が選択を AST に反映する。 |
| 適用・特殊化 | [apply_trait_impls.rs](../../../src/typesys/apply_trait_impls.rs) が型のある参照、選択済み候補、trait head から本体を準備し、置換してさらに再帰適用する。`apply_items` 後は CoreIR が処理できる実行対象が必要。 |
| Lowering・評価 | `lower_items` が [CoreIR](../../../src/coreir.rs)、[VMIR](../../../src/vmir.rs)、VM コードの順に変換する。たとえば手続き呼び出しの callee は具体的な本体を必要とする。 |

[standalone resolver](../../../src/reference_resolution/items.rs) の `resolve_module_tree` は既存の index と探索済みモジュールを受けて `ResolvedItem` を返す。通常経路は同系統の語彙・型解決ルーチンを項目ごとに呼び、登録、子再帰、型推論を挟む。standalone のツリー走査を通常経路にそのまま差し込める前提はない。

現行の `Item`、`Decl`、`Expr`、`Pat` は複数段で使われる。一つの `Decl` が raw、named、scheme を表せる。 `Expr` は任意の型、raw または named 注釈、任意の純粋性、一時的な overload site、method head、trait record marker を持てる。型適用時の「型なし」や「pending の残留」、解決完了後の raw 注釈、lowering 時の未適用呼び出しも型上は表現できる。型がない構文上の手続き本体等には個別の意味があるため、全ノード一律に型を必須とするだけでは足りない。

AST の借用が下流の寿命に伝播する構造は見当たらない。Raw の解放時期を左右するのは、入力 AST の公開 API での保持、探索表の所有コピー、index/provider 準備での参照、処理中 AST に残る raw variant である。登録後に永続するテンプレートに必要なのは名前解決・型付け済みの本体と位置である。

## 同一性と特殊化

- AST の多くの型は位置込みで `PartialEq`、`Eq`、`Hash` を derive している。例は `NameOccurrence`、`RawType`、`Expr`、`Pat`、`ResolvedTraitHead`。構文値の比較と意味的な型比較は別経路。
- `Type`、`TraitHead`、`TypeConstraint` 等の意味値は AST の範囲を保持しない。名前解決のキーは論理パス、名前、名前空間、宣言 ID 等。名前出現ラッパーから意味上の値を取り出す。trait head の位置ラッパーからは `head` を取り出す。
- 解決、`repr`、置換、pretty 用の変数名変更は式の再構築時に位置をコピーする。合成メンバー等は位置なし相当の組を作る。既存の span テストは場所によって「書かれた位置を保持」と「暗黙構文の位置なし」の両方を検証する。
- [特殊化キャッシュ](../../../src/typesys/specialization_cache.rs) のキーは starlet が宣言 ID と型、method が宣言 ID と trait head と型、record が trait head と型。閉じた結果をキャッシュし、宣言変更時は無効化する。ヒット・ミスとも利用側の外側の式を残して `body` を差し替える。内部には定義側の位置があり、レコードの合成フィールドは番兵値を持つ。別の提出から再利用すると外側と内部の同一数値範囲が別テキストを指し得る。キャッシュ内容を利用側のファイルで一律に解釈すると誤帰属になる。
- CoreIR の式には汎用 span がない一方、`Lam`、`Match`、`Let` が AST の `Pat` を持つ。グローバル束縛用のパターン投影も位置を残す既存テストがある。VMIR の `lower_pat` は VM 固有のパターンに変換し、VM のコード・評価値は位置を必要としない。
