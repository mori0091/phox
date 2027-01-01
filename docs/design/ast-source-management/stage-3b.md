# Stage 3B 位置伝播と CoreIR の分離

調査基準は `codex/issue-52-ast-source-management` の `a9a84e75992823362fa8c44b64bc7378dfae59f2`。開始時の作業ツリーは clean。設計の経緯は [現状調査](current-state.md)、[仕様](spec.md)、[工程](plan.md)、[引き継ぎ](handoff.md)、[Stage 2A](stage-2a.md)、[Stage 2B / 3A](stage-2b-3a.md) を参照。

Stage 3B-0 はレビュー PASS。森さんの承認により以下の設計と工程を確定した。

## 承認済み方針

元ノードを再構築、移動、複製する場合は位置をそのまま引き継ぐ。名前解決は名前の値を、単一化や置換は型を更新する。新規の合成ノードは既定で `None` とし、承認済みの位置付与規則を適用できる場合はその位置を使う。空区間は有効な位置として保持する。構造的 AST 比較に位置を含めてもよい。意味上の同一性、検索キー、候補選択は位置と独立させる。

特殊化は引き続き `expr.body = specialized_body` とする。外側の位置は使用側の `Option<SourceSpan>` を保持し、内包ノードは定義側の位置を保持する。定義式のルート位置は置換時に消えてよい。入れ子にも同じ規則を適用し、親子の SourceId や範囲の包含関係を要求しない。キャッシュのヒット、ミス、無効化でこの規則を変えない。CoreIR で位置を落とし、VMIR と VM は意味表現を扱う。

## 現行の位置伝播

表の「提案」は今回の調査に基づく実装候補。位置を比較するときは本文の一致や相対 offset に加え、完全な SourceSpan を確認する。

| ファイル・処理 | 対象と現行挙動 | 判定・提案 |
| --- | --- | --- |
| [reference_resolution/lexical.rs](../../../src/reference_resolution/lexical.rs) の `pattern`、`pattern_parts`、`expr` | binder、構築子、参照、手続き呼び出しの名前は NameOccurrence 内の Symbol を更新。親・子・名前の位置は残る | 変更不要。名前位置と式位置が異なる入力でも確認 |
| [reference_resolution/items.rs](../../../src/reference_resolution/items.rs) の `resolve_module_tree`、[api/compilation.rs](../../../src/api/compilation.rs) の項目再構築 | 項目、モジュール名・本体の位置を引き継ぐ。実行用に生成するゼロ引数呼び出しは元の callee を包む | 元項目・callee の保持をテスト。合成 wrapper は無位置で妥当 |
| [reference_resolution/types.rs](../../../src/reference_resolution/types.rs) の `resolve_type`、`expression_types`、`resolve_head` | 注釈 wrapper を保持し body のみ Named 化。RawType 内部の構文木は意味型へ変換。trait head と名前、各引数の範囲を保持 | 意図的な構文情報の終了。意味型への位置追加は不要 |
| 同ファイルの `resolve_type_definition`、`resolve_trait_definition`、`resolve_impl_inner`、`resolve_starlet` | 型パラメータ、構築子・引数、trait member、impl member、Starlet の既存位置をコピー | 変更不要。standalone と通常のコンパイル経路で同じ位置を比較 |
| [typesys/infer.rs](../../../src/typesys/infer.rs) の `infer_item`、`infer_stmt`、`infer_expr`、impl と Starlet の推論 | 通常の式は型等を更新。パターンの型付けとテンプレート化では元パターンと式を利用し、member と Starlet の名前位置をコピー | 原則変更不要。FieldAccess・TupleAccess・IndexAccess の purity 判定用の一時ブロックは合成物。元 index の複製は位置を保持 |
| [syntax/ast/expr.rs](../../../src/syntax/ast/expr.rs) の `repr`、`apply_subst`、`rename_var` と [resolved impl](../../../src/syntax/ast/decl/resolved/impl_def.rs)、[resolved Starlet](../../../src/syntax/ast/decl/resolved/starlet_def.rs) | Expr ルート、注釈、パターン、selector、match arm、record field を保持しつつ型を書き換える。スキーム一般化・インスタンス化は型の置換を通る | 変更不要。変換後に外側と深い位置を併せて比較 |
| [typesys/solver.rs](../../../src/typesys/solver.rs) の `solve_error`、`solve_resolved_overloaded` | 型、候補、サイトをもとにエラー用 Expr を合成。元 AST を再構築する経路ではない | `None` は正当。位置付き診断に発展させる場合は別途検討 |
| [api/candidate_application.rs](../../../src/api/candidate_application.rs) の `PreparedApplication::specialize`、`apply_trait_record` | Starlet と method はインスタンス化した定義の式。record と field wrapper を合成し、member の値は定義から移動 | 合成 field・名称は `None` を維持。member 値とその内部の位置を保持 |
| [typesys/apply_trait_impls.rs](../../../src/typesys/apply_trait_impls.rs) の `apply_expr_cached`、`apply_overloaded_expr` | 既存の子を再帰処理。ヒット・ミスとも本文を置換し、外側の位置は保持。ミスのキャッシュ格納は置換済みの使用側 Expr を渡す | 適用規則は維持。キャッシュ値への使用側メタデータ混入を修正する候補は次節 |
| [coreir.rs](../../../src/coreir.rs) の `lower_expr`、`lower_global_item`、`lower_local_items`、`lower_procedure_call` | 式・名前・selector の位置は捨てる。パターンだけ clone で CoreIR に残り、合成パターンも AST 型を使う | 位置を落とす境界を全パターンに適用。既存 AST の位置検証は lowering 前で行う |

この監査で確認できた位置の混入はキャッシュの保存値。確認した名前解決・型再構築では既存ノードの位置を取り落とす変更候補は見つからなかった。3B-1 は検証結果に応じて修正範囲を決める。

## 特殊化とキャッシュ

現行のキーは `Starlet(DeclarationId, Type)`、`Method(DeclarationId, TraitHead, Type)`、`Record(TraitHead, Type)`。候補を prepare して型を正規化してから検索する。ヒットは `prepared.validate` で制約を再確認し、保存値の body を使う。ミスはテンプレートを specialize し、入れ子も再帰適用してから格納する。手続きの `ProcCall` も callee を同じ適用経路で処理し、引数は別々に再帰処理する。trait record は全 field を同一 impl から取り、各 field の値を特殊化し、純粋性を集約する。

`SpecializationCache::insert` は閉じたテンプレート・キー・結果、自由変数と lexical closure を検査し、`repr` した Expr を保存する。現行では外側の使用側 Expr を受け取るため、その span と型注釈が保存値に入る。ヒットはルート位置を適用しないので、キャッシュ内の位置混入と呼び出し元位置の誤表示は区別する。使用側注釈は保存可否にも影響し得る。

3B-2 では格納値を `CachedSpecialization { body: ExprBody, purity: Option<Purity> }` 相当とする。キー、テンプレート、実際の payload と再利用に必要な型・制約・閉包条件を検査する。使用側 Expr のルート位置や型注釈を格納値と格納判定から除く。定義ルートのメタデータも安全性に関与しなければ検査対象から除ける。格納可否の変化は許容する。既存の `prepared.validate`、閉包条件、正規化条件のうち再利用に必要なものと、純粋性の合成、型・制約の安全性、位置、評価結果を維持する。

[提出処理](../../../src/api.rs) の `with_submission_state` は失敗時にキャッシュを復元し、宣言変更を含む成功時に保持キャッシュを消去する。宣言変更中は局所キャッシュを使う。[fixture](../../../src/api/boot_fixture.rs) は位置付きテンプレートと SourceMap を復元し、特殊化キャッシュは空で開始する。これらの境界は維持する。

## CorePat と lowering

現行の CoreIR は `GlobalEnv = IndexMap<Symbol, CoreExpr>` と式列を保持する。AST 固有の保持経路は Lam、Match、Let の Pat。その再帰には位置付き名前、構築子、レコード field、配列 rest がある。`CoreExpr::lam/match_/let_` も公開引数に Pat を持つ。式の Symbol は既に NameOccurrence から値だけを抽出しており、selector もラベル・添字に変換する。Lit は AST モジュールに定義されるが Unit、Bool、整数値だけを扱い、VM も同じ値型を使う。Symbol、Builtin、ラベル、Lit は意味型として共用できる。

確定した型は以下のとおり。既存の公開コンストラクタとともに変更する。

```rust
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum CorePat {
    Wildcard,
    Lit(Lit),
    Var(Symbol),
    Con(Symbol, Vec<CorePat>),
    Tuple(Vec<CorePat>),
    Record(Vec<(Label, CorePat)>),
    Array(Vec<CorePat>, Option<CorePatRest>),
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum CorePatRest {
    Any,
    Named(Symbol),
}
```

変換は CoreIR lowering 境界の `lower_pat(&Pat) -> CorePat` で再帰的に行う。Wildcard と Lit はそのまま、Var/Con は名前の値、Tuple は並び順、Record はラベルと子、Array は要素列と rest に変換する。rest の欠如は長さの完全一致、Any は残りの受理、Named は残りの束縛を表す。型注釈用の追加情報や位置付きフィールド wrapper は不要。入力は解決・型検証済みであり、構築子と binder は既存の解決規則に従う。

- グローバルの単一 binder と再帰宣言の判定は従来どおり。複合パターンは CorePat に変換してから `localize_global_pattern` で固有名をローカル化する。深さ優先で束縛を列挙し、束縛のないパターンの検査、各 binder の遅延投影、既存のエラーを維持する。
- ラムダ、match の各 arm、ローカル let の変換は各 AST 境界で一度行う。再帰 let は引き続き単一名の既存要件と `LetRec(Symbol, ...)` を使う。構築子関数、if、ブロックの discard、手続き lowering の仮引数は CorePat で直接生成する。
- [vmir.rs](../../../src/vmir.rs) の `lower_pat` は CorePat を VM パターンに変換し、左から右への深さ優先、配列要素の後に named rest の順で環境へ追加する。ラムダの単一 Var の fast path と、それ以外の引数スロットを確保する経路、let と match の環境復元を維持する。手続き引数の評価順、仮変数の生成、ゼロ引数呼び出しの遅延境界は変えない。
- `CoreIR::lower(&[Item])` は AST を入力とする変換境界。AST import は lowering 実装に閉じ込める。VMIR の入口は CoreIR のみで、`VMIR` は VM の globals と Code を保持する。Lit は位置なしの意味型として runtime 側に定義し、既存の AST と VM の名前から再公開する。
- 共通の `Error` を維持する。変換インターフェースは AST と共通 Error を参照できる。生成済み CoreIR・VMIR のデータ表現は AST 固有型と位置情報から独立させる。

## ソース所属

[api.rs](../../../src/api.rs) の `run_items` と engine の `infer_expr_scheme` は外部 AST の位置を検証する。自由関数の推論 API も engine の境界を通る。ソース入力経路は engine 登録済みのスナップショットを使う。既存の [位置走査](../../../src/api/source_positions.rs) は AST・宣言・所有エラーの深い位置を辿れる。各 span は受け入れ側で独立に検証する。

一方、公開の [typesys::register_decl / register_item](../../../src/typesys/register.rs) は `SchImpl` / `SchStarlet` からテンプレートを登録する際に所属を検査しない。さらに `PhoxEngine::impl_env` / `starlet_env` は公開フィールドで、`insert` は SourceMap を受け取らない。したがって提出 API の検査だけでは永続状態の所属を保証できない。公開候補適用 API も位置付きのテンプレートを利用し得る。

再現案は別マップでパースした式を閉じた型付きテンプレートの member に埋め込み、適合する head とともに `register_decl` の SchImpl 分岐か `impl_env.insert` を通すこと。通常の trait record 選択は impl_env から候補を取得するため、所属不明の内包位置が特殊化結果と保存可能なキャッシュ値に入り得る。Starlet 側は候補 identity と index の経路も必要で、env 登録だけで通常の名前解決に出るとは限らない。エラーに到達する経路として、別マップ由来の式を含む Starlet テンプレートを事前登録し、同名・同型の通常提出で選択される ConflictStarlet の保持内容を確認する。衝突エラーに格納されるのが新規テンプレートの場合は、所属不明の定義本体が特殊化後のエラーに保存されるケースを別に構成する。

`SubmissionSources::finish` は当該提出分を移管してから、Compile エラー内の位置を `share_selected` で共有する。移管先にない ID が engine にも存在しなければ `expect` で停止する。低レベル経路についてはこの前提が成立する保証がない。上の経路は静的な調査結果で、エラー到達条件は実装工程のテストで確定する。

3B-5 では外部から Engine 内部状態を直接変更できる経路を閉じる。AST・テンプレート入力の本体、名前、head の位置を永続状態の変更前に検査し、所属不明なら構造化エラーで拒否する。検証済みと保証される内部経路では重複検証を省略できる。`share_selected` の前提を維持する。公開と読み取り専用の境界は実際の必要性に絞る。外部互換性は無条件の要件とせず、具体的な可視性・登録境界・エラー型は 3B-5 の指示時に決定する。

## 不変条件と検証

言語仕様、名前解決、型とスキーム、制約と候補選択、意味上の Eq・Hash とキー、純粋性、手続き引数の評価順、パターン失敗と束縛順、VMIR の意味と評価結果を維持する。rollback、ソース移管・共有、表示も既存契約に従う。

| 対象 | 検証案 |
| --- | --- |
| 位置伝播 | 同一 AST を名前解決、推論、repr、置換、改名、一般化・インスタンス化の前後で比較。名前、型注釈、field、selector、arm、rest、UTF-8 slice、EOF 空区間、合成 None を含める |
| 特殊化 | 既存の `specialization_cache_preserves_spans_at_distinct_use_sites` に実際の使用元・定義元 ID と SourceMap slice の比較を加える。同一本文を別 ID で登録し、使用側 None、入れ子、異なる ID の親子、定義名参照を含め、ヒット・ミス・無効で完全な位置と評価を比較。キャッシュ値の参照 ID が定義由来だけであることも確認 |
| CorePat | wildcard、literal、var、constructor、tuple、record、配列とすべての rest を網羅。混在する入れ子で VM の束縛スロットを確認し、ラムダ、match、let、グローバル投影、手続き、多重ネストと失敗動作を比較 |
| 依存 | CoreIR データ型と VMIR 全体の import・フィールド・型エイリアスを確認。旧 CoreIR の位置テストは lowering 入力で同等条件を検証し、IR は値と VM Code を比較 |
| 所属・寿命 | 他マップ、削除済み ID、無位置、fixture の同一 ID、深い member・head に対して提出・低レベル経路を比較。失敗後はテンプレート、キャッシュ、所有エラー内の全位置を走査し、破棄対象の ID の残存、共有範囲、engine 破棄後の解決を確認 |

実装後の全体検証は `cargo test -r --features test-fixtures --lib --test regression-suite --no-fail-fast -- --test-threads=8`。基準は83単体・395回帰の478件成功。3B-1 の実行結果は下記を参照。

## 確定した実装工程

| 工程 | 対象・依存と実装 | 完了条件・レビュー区切り |
| --- | --- | --- |
| 3B-0 | 確定済み 2B / 3A を基準に設計 | レビュー PASS、設計承認済み |
| 3B-1 | 3B-0 承認後。名前・型の再構築と一時合成の位置をテストし、実証された欠落だけ修正 | 変換前後の位置、型・名前回帰。単独レビュー |
| 3B-2 | 3B-1 の位置テストを利用。キャッシュ値の保存境界を修正し、適用・制約検査を維持 | 3モードとヒット・ミスで位置・評価一致。キャッシュの単独レビュー |
| 3B-3 / 4 | 3B-0 の型設計承認に依存。CorePat 導入、AST lowering、VMIR lowering、Lit の配置を同一変更にする | コンパイル可能な一単位としてレビュー。束縛、投影、手続き、全パターン、AST 非依存を検証 |
| 3B-5 | 3B-5 の実装指示で公開 API の詳細を決定し、所属検証と既存エラー契約を整備。キャッシュとの統合検証は 3B-2 後 | 所属不明のテンプレートを永続状態変更前に拒否、既存提出と fixture の整合。API 変更を独立レビュー |
| 3B-6 | 全実装工程後。全回帰、設計・引き継ぎ更新 | CI 相当成功と範囲確認後に最終レビュー |

CorePat の型切替は VMIR が全 variant を消費するため同じ変更にまとめる。二重の Pat 保持や暫定変換 API の追加を避けつつ、工程末をビルド可能にする。所属の API 判断は早期に行い、他の実装工程とは独立にレビューできる。

## Stage 3B-1 の位置伝播検証

| 検証方法 | 対象 |
| --- | --- |
| 追加 `deep_positions_survive_resolution_inference_and_type_transforms` | 同一登録の AST から standalone 解決と通常提出を行い、名前の更新、型の推論、一般化、インスタンス化、置換、改名、単一化後の repr を検証。構築子、binder、名前、arm、record field、selector、rest の位置をまとめて完全比較し、UTF-8 を含む本文から slice する。親は同一本文の別 ID の正当な空区間を持つ |
| 追加 `procedure_resolution_and_host_wrappers_preserve_written_positions` | standalone 解決で手続き callee の名前の意味が変わっても名前・式位置が残ること、合成したホスト呼び出し・callee・ブロックが無位置で元の AST を保持すること、通常のホスト評価結果を確認 |
| 既存 `annotation_span_survives_resolution_and_expression_reconstruction`、`spans_survive_resolution_inference_and_type_reconstruction` | UTF-8 を含む注釈の Raw → Named 変換と位置、推論・置換・単一化・repr・改名 |
| 既存 `nested_module_spans_survive_resolution_and_compilation`、`adt_spans_survive_both_resolution_paths` | 項目・モジュール名と本体、型定義・パラメータ・構築子と引数。解決・コンパイル後の完全な位置を照合 |
| 既存 `trait_head_spans_survive_resolution_and_generalization`、`trait_and_impl_member_spans_survive_compilation`、`starlet_name_spans_survive_resolution_and_generalization` | trait head と引数、trait・impl member と Starlet、一般化・インスタンス化と手続きテンプレート |
| 既存 `arm_spans_survive_resolution_and_type_reconstruction`、`record_and_selector_spans_survive_compilation`、`parsed_pattern_spans_survive_compilation_without_changing_results` | arm、field、selector、パターン・rest の位置と意味の回帰 |

purity 判定用の一時式はコードで確認した。合成 wrapper と仮参照は無位置で、元 index の複製は元の位置を保持する。外部から観測する変換・評価は既存の `test_newtype_array_index_access` や `compiled_submissions_preserve_purity_of_adopted_inline_module_items` で検証する。制約エラー用の Expr と NameOccurrence は型と候補情報から合成され、無位置であることを `solver.rs` で確認した。制約選択の回帰は `resolved_candidates_follow_solver_and_keep_identity` で確認する。内部一時ノードの観測用 API は追加していない。

最終 CI 相当テストは単体85件、回帰395件の計480件成功、失敗0件。検証した経路で位置の欠落・誤伝播は確認されず、実装コードの修正は不要だった。最初のテスト実行で、合成ホスト呼び出しの検証が正常な純粋性更新まで AST 全体の比較で失敗扱いにしたため、位置・構文と期待した純粋性を個別に検査するよう追加テストを修正した。

Stage 3B-1 はレビュー PASS、必須修正なし。森さんが確定を承認した。キャッシュ payload と直接の使用元 ID の検証は 3B-2、CorePat と Lit の移行は 3B-3 / 4、低レベル API の所属保証は 3B-5 に引き継ぐ。

## Stage 3B-2 の実装

`SpecializationCache` の値を `CachedSpecialization { body: ExprBody, purity: Option<Purity> }` に変更した。ミスでは定義を特殊化し、入れ子を適用してから `repr` で本体を正規化する。格納可否にかかわらずその本体を使用側へ適用する。ヒットでは `prepared.validate` の後に保存済み本体を適用する。両経路で使用側の外側の位置・型・型注釈を維持し、適用済み overload を外す。純粋性は保存した定義側の値と使用側を `Purity::after_replacement` で合成する。

| 格納条件 | 以前 | 3B-2 と安全性 |
| --- | --- | --- |
| キー | 正規化型、ground 条件 | 同じキー、生成と検査を維持。使用側ルートの型は格納しない。キーと候補・制約の検査が適用に必要な型条件を扱う |
| テンプレート | `prepared.closed` | 同じ検査で候補のスキーム、量化、制約、テンプレートの自由変数を確認する |
| 結果の自由変数 | 使用側 Expr と置換された本体 | 格納する正規化済みの ExprBody から辿る。子の推論型、overload と項目内制約を走査する |
| 注釈・lexical closure | 使用側ルートの注釈と再帰検査 | 子の raw・未解決注釈、解決済み overload 制約のメタデータ、ローカル変数束縛と正規名の検査を維持。ルートだけの注釈は格納・読出し・lowering の対象外 |
| 純粋性 | 本体と定義由来の純粋性を Expr に格納 | 定義側の値を明示的に保存。trait record の field 集約、呼び出し側との合成を維持 |

Starlet、trait member、trait record は同じ保存境界を通る。手続き呼び出しは callee と引数を従来の順で処理する。キャッシュの無効化、宣言変更時の局所キャッシュ、rollback、fixture 復元時の空キャッシュを維持した。既存の位置走査を ExprBody にも適用し、rollback 後に保存本体の位置が engine から解決できることを検証する。

新規の `cache_rejects_open_keys_templates_and_payload_metadata` は開いたキー・テンプレート条件・内包型と注釈の拒否および閉じた payload の格納を検証する。既存の record 純粋性テストは、未解決の使用側ルート注釈を残したまま格納と再利用が成立することを検証する。この入力は内部適用 API で構成した。既存の名前束縛テストと候補・制約再検証テストは維持した。

新規の `nested_payload_positions_match_on_miss_hit_and_with_cache_disabled` は別 ID の同一本文、無位置の使用側、異なる定義元にまたがる入れ子、保存本体内の全位置、実際のヒット、型・純粋性・評価の一致を確認する。既存の `specialization_cache_preserves_spans_at_distinct_use_sites` は Starlet、method、record の使用元 ID と slice を直接照合する。手続きのキャッシュと評価順は既存の `procedure_effects_follow_call_order_and_ignore_cache_mode` で検証する。

最終 CI 相当テストは単体87件、回帰395件、計482件成功、失敗0件。Stage 3B-2 はレビュー PASS、必須修正なし。森さんが確定を承認した。キャッシュ格納経路は正規化済み payload を渡す。CorePat・Lit と低レベル登録の所属保証は確定済みの後続工程に引き継ぐ。

## Stage 3B-3 / 4 の実装

CoreIR のラムダ・match・let は CorePat を保持する。AST からの変換は `lower_pat` に集約し、名前は Symbol、レコードはラベルと子パターン、配列 rest は Any または Named へ変換する。グローバル投影は変換後の CorePat を従来と同じ順にローカル化し、各 binder の遅延投影を作る。if、構築子関数、ブロック、手続きの合成パターンは CorePat を直接構築する。変換境界は AST 入力と共通 Error を受け持つ。

VMIR は CorePat から VM パターンを作り、入れ子を左から右に辿り、配列要素の後で named rest のスロットを追加する。ラムダの単一 binder の経路、match arm の環境復元、再帰 let、手続きの引数束縛と Unit 適用の境界は従来の構造を維持する。生成済みの CoreIR・VMIR に AST 固有型やソース位置は残らない。Lit は元の定義を runtime に移し、AST と VM の従来の公開パスで同一型を再公開する。

- `lower_pat_converts_all_forms_and_preserves_literal_identity` は全 variant、配列 rest の3形式、runtime・AST・VM の Lit の型同一性を検証する。
- `nested_core_pattern_preserves_vm_slots_across_match_arms` は構築子、レコード、配列、named rest を組み合わせ、VM のスロット番号と次の arm および外側の環境への復元を検証する。
- `global_projection_preserves_ast_spans_and_core_bindings` と `record_and_selector_spans_survive_compilation` は lowering 入力で位置を照合し、CoreIR 側で投影の binder と評価結果を確認する。手続きのテストは CorePat 上で合成束縛、ゼロ引数呼び出し、引数評価順を確認する。

CI 相当テストは単体89件、回帰395件、計484件成功、失敗0件。共通 Error、公開 Lit パス、VM 命令と評価の意味を維持した。Stage 3B-3 / 4 はレビュー PASS、必須修正なし。森さんが確定を承認した。低レベル登録の所属検証と公開 API 境界は Stage 3B-5 に引き継ぐ。

## Stage 3B-5 の所属保証

Engine の永続状態に入る位置は、登録先の SourceMap で解決可能な範囲とする。`source_positions::validate` は既存の位置走査に `SourceMap::slice` を組み合わせ、最初の不正位置を返す。項目、宣言、テンプレートのルートに加え、名前、head の引数位置、型注釈、パターン、member 本体を辿る。空区間と無位置を許容し、各位置を独立に検査する。

| 経路 | 所属保証 |
| --- | --- |
| `run_items` と AST の公開推論 API | 外部 AST を走査してから提出・索引更新へ進む。拒否位置は `SubmissionErrorKind::InvalidSourceSpan` |
| `run_source`、REPL、外部モジュール探索、bootstrap | パースする本文を事前に同じ Engine に登録する。インライン本体は元の ID を使用し、外部本体は登録した ID を使用する。bootstrap の型・名前索引には位置なしの意味情報を渡す |
| `typesys::register_decl`、`register_item` | 最初の永続状態の変更より前に全位置を検査する。検査済み宣言を内部の登録処理へ渡し、`register_item` からの重複検査を避ける。失敗は `Error::InvalidSourceSpan` |
| impl / Starlet 環境 | Engine のフィールドを crate 内に限定する。公開の `impl_env()`・`starlet_env()` は共有参照を返す。環境の内部マップは非公開で、取得したテンプレートは共有参照または所有コピー。テンプレートと式に内部可変な位置データを保持しない |
| `StarletCandidates::register` と候補の取得・適用 | 登録でテンプレートを検査。別 Engine へ持ち込める候補集合は取得時にも検査する。公開 variant を直接構築した場合は `resolved_constraint` から solver へ渡す前に検査する。失敗は `OverloadCandidateError::InvalidSourceSpan`、適用 API では `CandidateApplicationError::Type(Error::InvalidSourceSpan(..))` |
| 宣言・import 索引、モジュール、推論・名前環境、VM globals | Engine の索引への外部可変参照はなく、索引の公開値は意味上の宣言情報。共有可変なモジュール・型・名前環境は Path、Symbol、位置なしの意味型・制約を保持する。VM globals は CorePat 移行後の位置を含まない VM Code を保持する |
| 一時モジュール、特殊化、fixture、rollback | 一時モジュールの位置は提出時の登録に由来し、特殊化は登録済みテンプレートと提出式から本体を生成する。fixture はテンプレート・候補と同じ SourceId のスナップショットを同時に復元する。rollback は環境とキャッシュを復元し、その後に失敗した提出のスナップショットを移管する |

不正な span がコンパイルエラー境界を通る場合、`From<Error> for SubmissionErrorKind` は既存の `InvalidSourceSpan` に分類する。対象 span は拒否理由として記録され、共有対象にはならない。承認済みの位置の所有エラーへの移管・共有や `share_selected` の assertion は従来どおり。

変更前に、正当な head と別 SourceMap でパースした member 本体を持つ impl を `register_decl` が受理することを、同じ拒否テストが `Ok(())` を受け取って失敗する形で実証した。旧 `share_selected` の panic への到達は再現していない。登録から特殊化へ位置が持ち越され得ることと、共有 assertion の前提はコード調査による確認。

追加の `low_level_registration_rejects_foreign_template_positions_atomically` は impl member、head 引数、Starlet 本体と名前、項目ルートを検査し、拒否後の環境・索引・キャッシュを比較する。登録済み位置、空区間、無位置での成功も確認する。`candidate_inputs_require_template_sources_in_the_receiving_engine` は候補登録・直接組み立てた候補の適用・別 Engine の候補集合の取得を検証し、拒否後に候補登録や単一化状態が変化しないことを確認する。既存の候補テストは本文を受け入れ側 Engine に登録してからパースする。直接の環境参照は読み取り専用 API で同じ検証を続ける。

CI 相当テストは単体90件、回帰396件、計486件成功、失敗0件。既存の rollback、失敗ソースの移管、必要な既存スナップショットのみの共有、Engine 破棄後の解決、起動 fixture、モジュール、特殊化と評価の検証も通過した。Stage 3B-5 はレビュー PASS、必須修正なし。森さんが確定を承認した。

## Stage 3B-6 の統合監査

| 受け入れ条件 | コード監査 | 既存の実証 |
| --- | --- | --- |
| 位置伝播 | lexical resolver は名前の値を更新し、型解決は注釈 wrapper を保つ。推論・置換・一般化は位置を維持する。solver が合成する overload エラー式とホスト wrapper は無位置 | `deep_positions_survive_resolution_inference_and_type_transforms`、`procedure_resolution_and_host_wrappers_preserve_written_positions` |
| 特殊化 | ミスから格納へ渡す本体は `repr` 済み。閉じたキー・テンプレート・payload の検査とヒット時の候補・制約再検証を維持する。外側は使用側、内側は定義側の位置を保つ | `cache_rejects_open_keys_templates_and_payload_metadata`、`nested_payload_positions_match_on_miss_hit_and_with_cache_disabled`、`specialization_cache_preserves_spans_at_distinct_use_sites` |
| CoreIR・VMIR と Lit | AST 依存は CoreIR の変換境界にある。生成済みデータは CorePat・VM パターンと runtime の Lit を使用し、共通 Error は変換インターフェースで維持 | `lower_pat_converts_all_forms_and_preserves_literal_identity`、`nested_core_pattern_preserves_vm_slots_across_match_arms` |
| ソース所属 | 公開提出・低レベル登録・候補 API の入力を検査する。テンプレート環境の外部参照は読み取り専用 | `deep_foreign_and_deleted_positions_are_rejected_before_publication`、`low_level_registration_rejects_foreign_template_positions_atomically`、`candidate_inputs_require_template_sources_in_the_receiving_engine` |
| ソース寿命 | rollback はキャッシュとテンプレートを先に復元し、所有エラーは提出分を移管してから既存ソースを選択共有する。fixture はテンプレートと SourceMap を同時に復元する | `engine_cache_lifetime_and_invalidation`、`compile_error_shares_existing_source_for_a_conflicting_template`、`fixture_templates_keep_resolvable_positions_in_each_engine` |
| 意味上の不変条件 | 名前解決順序、型・制約、候補キー、VM 命令の意味を維持。純粋性は使用側と定義側を既存規則で合成し、手続きの引数束縛順を維持 | `cache_hits_preserve_selected_types_and_owners`、`record_replacement_preserves_purity_without_caching_the_use_site`、`procedure_effects_follow_call_order_and_ignore_cache_mode`、回帰スイート |

### 所属・所有エラーの最終確認

- 書き込み側では `register_validated_decl` の2つの呼び出し元がそれぞれ項目全体または宣言を検証する。候補の所有コピーは `StarletCandidates::register` で検証し、別 Engine の候補集合や公開 variant の直接構築は取得・制約化の境界で再確認する。通常コンパイルの元 AST と追加ロードは同じ Engine の SourceMap に登録済み。内部候補索引、探索中の AST、キャッシュへの直接書き込みは crate 内に閉じる。
- 公開の `source_map()`・環境アクセサ・索引は共有参照のみ。clone したテンプレートは独立した所有値。公開の `roots`、`get_infer_ctx`、`get_symbol_env`、`get_extern_symbol_env` に共有可変状態はあるが、格納型はモジュール名、Path、Symbol、意味型・制約。公開の `ctx` と `globals` も位置付き AST を格納できない。独立した SourceMap の `remove` は Engine の登録へ届かない。
- `share_selected` の唯一の利用元は `SubmissionSources::finish`。位置を保持する Compile エラーのうち、`ConflictStarlet` は検証済み宣言、`UnsupportedLetRecPattern` は提出済み AST、`NoMatchingOverload` は無位置の合成式に由来する。拒否した span は `InvalidSourceSpan` に分類され、解決を要求しない。したがって共有対象は移管された提出内ソースまたは登録済みの既存ソースに限られる。これは静的監査の結果。既存エラーの最小共有、Engine 破棄後の解決はテストで実証済み。変更前の低レベル経路の不正受理も実証済みで、旧 assertion への到達は再現していない。
- 低レベル拒否テストは登録済みテンプレート・宣言索引・型環境の値とキャッシュ件数を比較する。件数に加え、既存 rollback テストは残存する各キャッシュ本体・テンプレートの位置を走査し、失敗側の ID の排除、Engine 内での位置解決、既存キーの再ヒットを確認する。全エントリの構造的等価性は専用 assertion ではなく、拒否がキャッシュへ触れる前に戻り、rollback が保存したキャッシュを復元するコードを確認した。

### Stage 4 への引き継ぎ

Stage 3B-0 から 3B-5 までは確定済み。Stage 4 の開始には Stage 3B-6 の最終レビューと確定承認、および Stage 4 の正式指示が必要。Raw / Resolved 境界を検討するときは、解決・登録・推論の交互実行、宣言と import の索引、forward reference、外部・インラインモジュール、standalone resolver、公開 AST 入力の所属検査に依存する。位置付き AST テンプレート・キャッシュと CoreIR の意味表現の境界も維持する。新たな段階の型・公開 API 設計は次工程で決定する。

この監査で新たな所属違反は確認されなかった。既知の観測範囲は上記のとおり。位置付き診断表示や成功したソースの回収は既定の別工程に引き継ぐ。

CI 相当の再実行は単体90件・回帰396件の計486件成功、失敗0件。Stage 3B-6 は最終レビュー PASS、必須修正なし。森さんが確定を承認し、Stage 3B 全体の受け入れ条件を満たした。
