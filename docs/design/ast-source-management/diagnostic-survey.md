# Stage 4-0a 診断情報の現状調査

調査基準は `a508f3b376a78ae62d139e3e625927696489f840`。Stage 4-0 の再評価案は引き続き暫定。以下の表示例は調査用で、診断機能や AST 構成の採否を決めるものではない。

## 分類と観測範囲

A はエラー値が保持、B は発生点で取得できるが未保持、C は局所的な拡張で取得可能、D は前段の消失により現在の構造では取得困難、E は現行処理が生成しない情報。分類は診断全体ではなく個々の情報に適用する。内部型で A でも、通常の提出境界で文字列に変われば公開エラーでの分類は変わる。「現行」はコードからの確認または既存バイナリの観測と明記する。「表示例」は実装した場合の例で、効果や費用の実測値ではない。

[SourceMap](../../../src/source.rs) は登録済み本文と出所を持ち、検証済み SourceSpan から UTF-8 の断片を返す。[SubmissionSources::finish](../../../src/api/submission_sources.rs) は提出失敗分を移管し、Compile エラーが保持する AST の位置を [Positions::error](../../../src/api/source_positions.rs) で走査して既存スナップショットを選択共有する。既存の成功済みソースをラベルに追加する場合は、同じ所有契約が必要。端末の表示幅、タブ、複数行の描画は別のレンダリング判断。現行 CLI は Display の結果を出す。[main.rs](../../../src/main.rs)

## 代表事例

| 入力と現行表示 | 情報・分類と発生点 | 利用できる情報による表示例 | 不足情報と変更した場合の表示例 |
| --- | --- | --- | --- |
| 字句 `💣`。現行は `parse error: InvalidToken`。 | A 不正トークン範囲、SourceId、字句原因。Lexer の Logos 失敗範囲を `ParserActionError::Lex` から `LocatedParseError` へ変換。 | `この位置の「💣」をトークンとして読めません` と範囲を強調。 | E どの綴りを意図したか。修正提案は別途根拠を要する。字句解析・表示の責務。 |
| 構文 `let x =`。現行は EOF と期待トークン一覧。 | A parser の期待集合と物理 EOF の空区間。`locate` が相対範囲を登録済み本文に関連付ける。 | `入力末尾で式が必要です`。必要に応じて期待トークンを補足。 | E 統語上どの修正が最適か。局所的に期待集合を整理できるが、確実な一意修正は推定できない。 |
| 名前 `missing_survey`。現行 ``unbound variable `<unresolved missing_survey>```。 | A 未解決 Path。B `Resolver::expr` が参照名の位置を持つ。`reference` は Symbol を受け、`ResolutionError::Unknown` に Path だけを返す。 | 現行の名前と未解決という事実を表示。 | C 失敗に NameOccurrence の位置を添えれば `この missing_survey を名前解決できません` と参照箇所を示せる。E 「最も近い候補」の順位は生成していない。 |
| 宣言競合 `type Clash = Same | Same; 0`。現行は下記の観測ログ。 | A 内部 `DeclarationConflict` は first/second の項目・構成要素番号を保持。B 検査時の Item に位置がある。D `discover_module_items` が文字列化し、公開エラーには site が残らない。過去の提出との競合は `validate_new_declarations` の別経路。 | 現行の競合の種類と名前を表示。 | C 検査中に site を対応する名前の SourceSpan へ写し、構造をエラー境界まで保持すれば `構築子 Same は既に定義されています` に今回・先行定義の二ラベル。過去の定義の出現位置は索引の保持範囲を確認する。 |
| import `use ::absent_survey::x; x`。現行はパス解決失敗。 | A 名前やパス。B 宣言の PathGlob には枝・葉・別名の位置。ImportIndex は成功した provider/route や競合を保持。`resolution_error` の一部は Debug 文字列へ変換。 | `::absent_survey::x を解決できません`。 | C 当該 import の葉を指せる。D 複数ファイルの再公開をすべてラベル化するには route と位置付き節の対応を確保する。E 未到達ルートの完全な否定理由は計算していない。 |
| 型不一致 `1 : Bool`。現行は二つの型の mismatch。 | A `Error::TypeMismatch` の二型。B `infer_expr` はリテラルと注釈の位置を見られる。solver に渡る `TypeEq(Type, Type)` は発生元を保持しない。 | `Int と Bool を同じ型にできません`。型の期待・実際を引数順から決めつけない。 | D AST → 制約の関連を発生点で記録すれば `ここは Int、注釈は Bool` と示せる。複数の等式を経由した推論根拠は、制約や単一化の説明を保持する仕組みが必要。 |
| 単一化 `\x. x x`。現行 `recursive type`。 | A 再帰型という原因。B 発生点の型・代表変数。D 代表元への結合と再帰判定だけでは式のどの二箇所が原因か逆算できない。 | `型変数が自分自身を含む型になります`。 | 発生元付き等式で `この x を関数として、同じ x を引数として使用`。E 過去の結合列を説明する完全な証明は現方式では生成されない。 |
| 制約・特殊化 `trait Survey a { survey : a -> Int; }; survey true`。現行 ``no matching overload for `survey```。trait record の `trait Eq2 a { eq : a -> a -> Bool; }; @{Eq2 Bool}` では `no implementation for Eq2 Bool`（既存テストの表示は head をバッククォートで囲む）。 | A `MissingImpl` の head、`AmbiguousImpl` の候補 scheme。特殊化では `CandidateApplicationError` が原因を分類し、一部を `resolved application: …` に文字列化。B `apply_overloaded_expr` は使用側 Expr と選択準備の結果、定義テンプレートを扱う。 | 型が確定している場合に `Survey Bool の実装が必要です`。 | C 準備・適用の境界で `この呼び出しで必要` とテンプレート内の既存位置を付けられる場合がある。D 残余制約から元の構文へ戻るには、展開・再投入を通じて発生元を保存する必要がある。 |
| overload `*let amb = \x. 1; *let amb = \x. true; amb 1`。現行 `ambiguous variable amb`（名前はバッククォート付き）に `candidates:` と `solution:` が続き、両方に `∀ a. a -> Bool` と `∀ a. a -> Int` が出る。 | A solver の候補は DeclarationId と scheme を保持する。公開エラーの `AmbiguousVariable` は型候補、`NoMatchingOverload` は無位置の合成 Expr。B 入力 AST や選択表に site がある。 | `amb の候補を一つに絞れません` と候補型を列挙。 | D site と参照位置、および候補 ID と定義位置の対応を保持すれば使用側と候補を併記できる。E trial context の失敗を捨てる探索は候補別の失敗説明を保存していない。 |
| 純粋性 `*let bad! = proc() { 1 }; bad!()`。現行 `invalid AST: procedure calls are allowed only in a procedure body, outside ordinary lambdas`。 | A 拒否理由の静的文字列。B Validator の Context と呼び出し位置。 | `手続き呼び出しはこの文脈では使えません`。 | C 呼び出し側をラベル化。禁止元の lambda 位置を表示するなら走査で祖先位置を引き継ぐ。制約や型付き AST の追加は不要。 |
| lowering の不正入力。説明用の式は `@[1]`。通常の提出では推論を経る。未推論の AST を低レベル CoreIR API に直接渡す場合、現行は `invalid AST: lowering an array requires its inferred array type`。 | A InvalidAst の理由、B lowering が配列 Expr の位置を読める。未適用 callee や Pending は処理系の前提違反にもなり得る。 | `内部エラー: 配列の型が lowering までに確定していません`。 | C 入力 AST の位置をエラー生成時に付ける。E すでに完成した CoreIR・VMIR から元位置は復元できない。ユーザーの構文エラーと、公開低レベル API の契約違反・内部バグを区別する。 |

根拠。[lexer](../../../src/syntax/lexer.rs) · [解析エラー境界](../../../src/api/parsing.rs) · [lexical](../../../src/reference_resolution/lexical.rs) · [宣言検証](../../../src/api/discovery/declaration_validation.rs) · [ImportIndex](../../../src/api/discovery.rs) · [コンパイル境界](../../../src/api/compilation.rs) · [推論](../../../src/typesys/infer.rs) · [単一化](../../../src/typesys/type_context.rs) · [制約型](../../../src/typesys/type_constraint.rs) · [solver](../../../src/typesys/solver.rs) · [純粋性検証](../../../src/api/validation.rs) · [候補適用](../../../src/api/candidate_application.rs) · [特殊化](../../../src/typesys/apply_trait_impls.rs) · [CoreIR](../../../src/coreir.rs) · [Error の表示](../../../src/error.rs)

## 既存バイナリでの観測

既存の `target/release/phox` を使用し、再ビルドはしていない。REPL のプロンプトと空行だけを除いた表示は以下。EOF は別途標準入力モードで取得した。trait record の不足表示と強制した特殊化失敗は既存テストの検証内容から引用した範囲で、今回の再実行対象には含まない。低レベル lowering はコードに基づく例。

```text
parse error: InvalidToken
unbound variable `<unresolved missing_survey>`
duplicate Declaration(ValueConstructor) `Same` in ::__main__ (item 1, entry 1 and item 1, entry 2)
type mismatch `Int` and `Bool`
recursive type
invalid AST: procedure calls are allowed only in a procedure body, outside ordinary lambdas
cannot resolve path `::absent_survey::x`
no matching overload for `survey`
ambiguous variable `amb`
candidates:
  ∀ a. a -> Bool
  ∀ a. a -> Int
solution:
  ∀ a. a -> Bool
  ∀ a. a -> Int
```

`let x =` に末尾改行を付けた標準入力では、先頭行は `parse error: Unrecognized EOF found at 7` で、次の行に期待トークン一覧が続いた。REPL ではこの EOF が継続入力を意味する。外部モジュールが存在しない `mod absent_survey; 0` では `module not found`、モジュール名、探索ディレクトリが表示された。外部ファイル自体の構文エラーは `ModuleParse` に実ファイルと位置を保持する。モジュールの宣言元とファイル内の二地点を同時に示す場合は、探索側で宣言位置も記録する必要がある。[既存の trait record テスト](../../../tests/trait.rs) · [特殊化 rollback テスト](../../../src/api/compilation.rs)

## 情報が途切れる境界

- 型エラーは推論処理から返る場所によって `infer error: …` に文字列化される。モジュール末の solver 由来は構造化された Compile エラーとして残る場合がある。位置保持だけでも、表示とエラー所有の両方を見直す余地がある。
- 型名・注釈の解決では RawType の内部構文を意味型へ変換する。注釈全体や trait head の引数位置は残る。型の内側の特定 token を指す要件は、意味型への位置付与以外にも、変換時に必要な箇所だけ別途記録する選択肢がある。
- 文法糖衣では明示の外側に位置があり、部分適用・暗黙 Unit・補助式は無位置になり得る。エラーが生成ノードだけで発生した場合に元の構文と対応付けるには、合成時か解析走査で文脈を残す。無位置から元の位置を一般的に推定することはできない。[grammar](../../../src/grammar.lalrpop)
- 特殊化の外側には使用側、内側には定義側の位置が残る。定義式のルートと置換の履歴は保持契約に含まれない。キャッシュは定義側の正規化本体と純粋性を保存する。使用側を格納する方式では別の利用元に誤った位置を返し得るため、ラベルは適用時に構築する必要がある。定義位置を何段遡るべきかは要求次第。[特殊化キャッシュ](../../../src/typesys/specialization_cache.rs)

## 要求検討に持ち越す判断

- 既存エラーで取り出せる発生位置の表示をどの範囲で優先するか。二地点表示は重複宣言、注釈と実値、使用と定義など事例ごとに価値を判断する。
- 単一化・制約・候補について、直接の発生元、短い理由、選択全体の説明のどこまで必要か。後二者は性能・診断の長さ・所有データへの影響を追加調査する。
- standalone のエラー、ファイル・REPL・複数ソース、公開 API で共通の診断を返す範囲。CLI の実行時エラーに位置が必要なら、生成済み IR の位置非依存との境界を別途評価する。
- 今回見つかった欠落は、主に名前解決の呼び出し境界、制約生成、エラーへの変換、候補試行の記録にある。型・位置を保持するだけで根拠が復元できる範囲は限られる。AST の段階型の採否は診断要求が合意された後に評価する。
