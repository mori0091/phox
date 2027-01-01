# Stage 4-0 AST の段階型分離

基準は Stage 3B 確定コミット `a508f3b376a78ae62d139e3e625927696489f840`。既知の CI 基準は単体90件・回帰396件、失敗0件。[Stage 3B の境界と統合監査](stage-3b.md)

## 承認済み方針

初回レビューは条件付き PASS。森さんの補足により、各フェーズの独立した Rust 型を必須とする方針を撤回する。RawAST・ResolvedAST・TypedAST・AppliedAST は論理段階を指す。型の分離は責務を明確にし、可読性・保守性を向上させる場合に採用する。再利用や永続化の必要がなければ、後段は前段の所有値を消費してよい。同型の所有値の更新や in-place 変換も許容する。処理順・言語仕様と Stage 3B までの契約を維持する。以下の具体的な API、型の採否、工程は再レビュー用の提案。

## 現行データと寿命

| データと実装 | 生成・変更・消費 | 現行の共用と分離への影響 |
| --- | --- | --- |
| [Item・ItemBody](../../../src/syntax/ast/item.rs)、[Decl・Stmt・ModuleDecl](../../../src/syntax/ast/decl.rs) | grammar が項目、位置、宣言・文・式を生成。モジュール探索、索引、解決、推論、適用、lowering が順に消費。推論が `constraints` を埋める | Decl は Raw/Named/Sch を列挙。ModuleDecl の `items: Option<Vec<Item>>` は外部・インラインの区別。通常提出は作業コピーを作り成功時に引数の項目を差し替える |
| [Expr・ExprBody](../../../src/syntax/ast/expr.rs) | grammar が位置、構造、Raw 注釈を生成。lexical が名前を更新し TypeResolver が注釈・trait record を変換。推論が `ty`、`overload`、`purity` を更新し、solver・freeze・適用が続く | `ty: Option<Type>`、Raw/Named 注釈、`Pending/MethodHead/TraitRecord` が同居。型済み式を低レベル推論へ渡すと型を再利用できる。型分離後はこの振る舞いを作業内部または明示 API に閉じる |
| 同ファイルの MatchArm・ExprField・selector | grammar が別々の範囲を付与し、解決・置換・repr は位置を維持。子は式やパターン | selector 自体は共用可。arm と field は子型を指定する構造として共用可 |
| [Pat・PatBody・PatField・PatRest](../../../src/syntax/ast/pat.rs) | grammar が位置と名前を生成、lexical が binder と構築子を解決。推論は `UnifiedContext::match_pattern` で型と束縛を生成。CoreIR lowering が CorePat へ変換 | Pat 自体は推論型を保持しない。型の必要性は用途別に判断し、既存の binder スキームと引数型を優先。field・rest・名前の各位置は保持 |
| [NameOccurrence](../../../src/syntax/ast.rs)、[Symbol・DeclarationId](../../../src/module/symbol.rs) | Raw の Unresolved、解決後の Local/Unique/WithCandidates、trait の Method 等を Symbol に表現。DeclarationId はモジュール内の宣言出現。候補取得が ID と登録済みテンプレートを結ぶ | 参照先の表現は下記で再評価する。索引・意味型・IR の既存 Symbol と ID は維持し、位置を検索に混ぜない |
| [RawType 等](../../../src/syntax/ast/decl/raw.rs)、[型解決](../../../src/reference_resolution/types.rs) | RawType、型引数・field・パラメータ、型注釈の構文を Type/Kind に変換。ResolvedTraitHead は head、名前、各引数の位置を残す | RawType 内部位置は意味型と分離。RawTypeDef/RawVariant → TypeDef/Variant、RawTrait/RawTraitMember → NamedTrait/NamedTraitMember。宣言名・構築子・型引数の位置は既存の境界で保持 |
| impl、Starlet、手続き | RawImpl/RawStarlet は共用 Expr、NamedImpl/NamedStarlet も共用 Expr、推論は TypedImpl/TypedStarlet と Scheme を生成。手続きは Proc/ProcCall を使い、合成ホスト入口も同じ Expr で表現 | テンプレートは定義の位置・型・制約を所有。手続きが通常値として流入しない規則と純粋性は既存の検証・推論に従う |
| モジュール・import・re-export | `discover_module_items` がファイル・インラインを収集。PathGlob の位置付き構文から ImportIndex が route/provider を構成。コンパイル時の import 登録も残る | 位置付き PathGlob と位置なしで正規化した Binding/Route を区別。解決後の Use が PathGlob を参照するのはトレースおよび現行登録用 |
| Scheme・SchemeTemplate・制約 | let とテンプレートの推論が一般化。solver が residual と選択を返し、適用が fresh copy / instantiate。Type 系制約と候補スキームは意味情報 | 型・制約・量化の共通型は維持。テンプレートの型引数だけ再評価する。インスタンス化と repr は位置を保持 |
| 作業情報と診断 | `InferenceOverloads` が site ID と選択を保持し、freeze が Pending を消す。Error は NoMatchingOverload の Expr、UnsupportedLetRecPattern の Pat、ConflictStarlet の Scheme を保持 | 作業情報は推論セッションと作業木の寿命。所有エラーは段階に合った診断 payload を所有し、位置の走査を継続 |
| Engine と fixture | impl・Starlet 環境と候補登録は型付きテンプレート、探索中は一時 AST、キャッシュは特殊化本体と purity。fixture は環境・候補・SourceMap を復元しキャッシュは空 | 永続化の対象は型付きテンプレートと適用済み本体。型推論作業木、Raw 木、解決木は fixture に保持する契約にしない。VM globals は VM Code |

## 実行順と名前解決

1. [提出](../../../src/api.rs) は公開 AST の所属を検証し、探索時に新しいソースを登録する。モジュールと宣言の事前検証後、作業コピーと rollback 境界を用意する。[discovery](../../../src/api/discovery.rs) が全体の宣言・import 索引を構築し、仮の型 constructor kind を記録する。索引に名前が載ることと推論環境で利用できることは別。
2. [infer_module_items](../../../src/api/compilation.rs) はモジュール・import をソース順に処理し、子モジュールを同じコンパイル経路で処理する。残りを項目単位で TypeResolver に渡し、provider・現在の binding ID を使って登録済みの型情報を取り込む。後続の普通の値の provider は pending として拒否し、再帰自身を例外とする。他モジュールの型 kind は pending から補える。trait の登録と kind・scheme の取得は同じ条件ではない。
3. 名前登録・推論・型付きテンプレートの登録を項目ごとに繰り返す。let は型制約を部分解決してから一般化し、let rec は自身に仮の単相型を割り当てる。impl・Starlet はその宣言内の制約と候補を処理して保存する。この順序で後続の項目に型付き provider が供給される。
4. モジュールの項目走査後、残る制約を solve し、freeze してから実装を適用する。現在の freeze は method head を保持する一方、Starlet の通常の候補付き参照には適用まで候補 ID が残り得る。適用はテンプレートをインスタンス化し、条件を再確認して特殊化する。型・候補に関する判断の時点は移さない。CoreIR → VMIR → 評価へ進み、失敗時はテンプレート・索引・キャッシュを復元する。

[lexical resolver](../../../src/reference_resolution/lexical.rs) はスコープの local と canonical global を区別し、構築子と手続き callee を許容する名前空間で検索する。explicit/wildcard、alias、re-export の route、循環時の収束と競合は ImportIndex およびモジュール依存検証に任せる。trait member の owner は宣言 ID から解決される。修飾名が一意に見えても型によって定まる impl 選択・Starlet 選択とは異なる。ResolvedAST に許される未確定情報は、検証済み候補集合、量化前の型変数、登録時点で得る scheme/kind。探索されていない名前、空の候補、参照先のない通常の値は段階外。索引上で名前が解決し、ソース順の可用性検証で失敗する場合は区別して扱う。

[standalone](../../../src/reference_resolution/items.rs) の `resolve_module_tree` は与えられた索引・外部 AST から子を含めて名前を解決し、登録・推論・実行は行わない。現在の `ResolvedItem` は trait を独立に表す一方、式と文は共用型。通常経路は追加 provider と可用性検査を伴う。両入口で解決規則を比較できるが、standalone 出力は実行時可用性の証明を持たない。

## 境界で必要な保証

| 境界 | 入力条件と出力保証 | 現行の型・検査と追加保証の候補 |
| --- | --- | --- |
| パース → 探索・提出 | 登録済み本文から有効な構文・範囲。外部 AST は全位置の所属と構文上の利用条件を検査 | SourceSpan の生成は検証済み。公開 Item/Expr は SchImpl や既設定の型を表現できるため、提出の検証が必要。Raw 専用木はフェーズ違いの variant を排除できるが、所属と手続きの文脈は引き続き実行時に検証する |
| 解決 → 登録・推論 | スコープと索引から名前・構築子・注釈を解決し、候補集合と必要な provider を返す。登録済み型・kind の可用性は項目順に確認 | TypeResolver の返す注釈は Named、共用 Expr は Raw も表現可能。Resolved 専用木なら未解決名を排除できる。項目単位の限定 API でも未検証入力の持ち込みを抑えられる。宣言 ID の活性・可用性は型だけでは保証できない |
| 推論 → solver → 適用 | 推論時の制約と site をセッションに関連付け、解決後に選択・残余条件を確定。テンプレートは量化と必要な制約を所有 | `infer_expr` は既存の `ty` を再利用するため、未検証の既設定型を入力に許すと制約生成を飛ばし得る。共有木でも入力を絞り、Pending を作業セッションへ閉じ、公開や適用前に freeze を強制できる。Typed 専用木なら Raw 注釈・Pending の格納を排除できる |
| 適用 → lowering | 実行する trait record と overload を適用。手続き callee は特殊化済み本体、配列型は lowering に必要な表現を決められる | `apply_overloaded_expr` の Pending は panic 条件。CoreIR は未適用 callee や推論型のない配列を拒否する。専用 Applied 型なら一部を構築不能にできる。限定入口または所有 wrapper なら検証済み経路を標準化できるが、再帰木自体の variant は残る |

### 名前、パターン、純粋性

`lexical::reference` は既に canonical な合成名を扱い、provider を収集する通常経路では索引で活性な宣言を調べる。builtin・primitive は bootstrap が索引へ登録するためそこで ID を利用できる。外部ファイルの通常宣言も探索時に索引化する。一方、standalone の canonical 名の通過、文脈に依存した合成参照、既存の型・名前環境には常に宣言出現が付く契約がない。すべての global に ID を必須にする初回案を撤回する。索引依存の参照が symbol と provider の両方を持つ場合は、構築時に namespace・活性・symbol の一致を確認する。候補は出現 ID と trait owner を保ち、選択時点を移さない。

Pat は型を保持せず、推論はパターンの型と束縛を別途生成する。解決前後の違いは主に binder と構築子の名前。専用 Pat の利益は未解決名を排除できる点に限られ、現在の lexical 解決を通る利用経路では入れ子の変換・位置走査・診断変更が増える。Pat、field、rest を共用する。将来名前の専用化を検討する場合も型付きパターン木を必要条件にしない。

`Option<Purity>` の None は、構築直後の未解析、検証済みだが式として評価しない Proc wrapper と名前 callee、低レベルテンプレートで解析情報が供給されない場合に使われる。通常式は Validator が Some を付与する。`record_replacement_preserves_purity_without_caching_the_use_site` は member の None が使用側の純粋性を失わせないことを実証する。これらを単一の `NotApplicable` に置き換える根拠はない。既存表現と合成規則を維持する。

## A・B・C の比較

| 観点 | A 現行木＋入口整理 | B 部分分離 | C 全面分離 |
| --- | --- | --- | --- |
| 保証と読みやすさ | 項目ラッパーと関数境界で入口を限定できる。Expr の任意型・注釈 variant を読む負担は残る | 宣言・解決結果や推論セッションの状態を局所的に型で示す。共有式の子の状態は検証に依存 | Raw/Resolved/Typed の入力・出力を最も直接に表せる。型で保証しきれない所属、索引の可用性、量化・制約検証は残る |
| 再帰と変更範囲 | grammar・探索・解決・推論・位置走査・デバッグ出力の既存構造を使用。共用木の変更には利用側全体の確認が必要 | 項目・宣言の分岐を狭め、式・パターンと位置走査を再利用。解決結果を旧宣言へ戻すだけなら複雑性が移るため採用しない | grammar、探索・索引、resolver、infer/solver、置換、表示、テスト支援に段階ごとのメンテナンス。共通の再帰型へ統合すると関連型と条件が増える |
| 永続化・下流 | テンプレート、キャッシュ、fixture、エラーの保存型は現状。lowering 境界だけ必要に応じて限定 | 同じ構造を維持しつつ型付き宣言・参照情報を局所的に整理できる。変換層は新しい型を直接消費する範囲に限定 | テンプレートと再帰 payload、fixture、rollback、所有エラー、位置走査、lowering API を同時または橋を挟んで移行。エラーや型置換の変換コストも加わる |
| 移行・所有 | 所有入力で不要な提出コピーを避けられる。旧 API の書き戻しやエラー時の原本を要する呼び出しには明示コピーが必要 | 項目単位で move し、前段に借用せず切り替えられる。部分的な互換層の撤去を各工程で確認 | 消費型変換で文字列等は move できるが、再帰ノード・配列の再構築が必要な場合がある。移行時の複数木でメモリ増の可能性。工数・性能は未測定 |

### 代表的なコード構成

現行の `infer_module_items` は `TypeResolver` の結果を共用 Item へ再構築し、provider 準備・登録・推論を行う。standalone の ResolvedItemBody は既に trait、impl、Starlet を区別する。そこで B は解決結果を項目単位で直接消費する案とする。以下はシグネチャの比較で、具体的な型名と可視性は未承認。

```rust
// 現行の責務を表した抜粋
fn infer_module_items(engine: &mut PhoxEngine, items: &mut [Item]) -> Result<Type, Error>;

// A: 共用木を維持し、検証済みの入口に絞る
fn submit_owned(engine: &mut PhoxEngine, items: Vec<Item>) -> Result<RunOutput, SubmissionError>;

// B: 項目境界に限って型を分ける。式とパターンは既存型
struct ResolvedForInference {
    item: ResolvedItem,
    providers: Vec<DeclarationId>,
}
fn resolve_item(item: Item, cx: &mut ResolveContext<'_>)
    -> Result<ResolvedForInference, ResolutionError>;
fn infer_and_register(item: ResolvedForInference, cx: &mut InferenceSession<'_>)
    -> Result<Item, Error>;

// C: 再帰木全体を専用型にする場合
struct RawExpr { body: RawExprBody, span: Option<SourceSpan> }
struct TypedExpr { body: TypedExprBody, ty: Type, span: Option<SourceSpan> }
fn infer_item(item: ResolvedItem, cx: &mut InferenceSession<'_>) -> Result<WorkItem, Error>;
fn finish_inference(items: Vec<WorkItem>, cx: &mut InferenceSession<'_>) -> Result<TypedAst, Error>;
```

B では Resolved の宣言分岐に Raw variant を持たせず、trait を Raw 宣言へ戻して別変数で受け渡す現行の構成を整理する。共有式の `ty`・`ty_annotated` は境界が保証する。候補専用型は非空や所有者の整合を狭い場所で表現できる場合に限る。型変数、制約、overload site、選択は既存セッションと処理を優先し、再帰作業木や AST 全体の ID 付き side table は初手で増やさない。

適用後は現行木と crate 内の限定された lowering 呼び出しを第一候補とする。複数の呼び出し元から未適用の木が流入するなら private コンストラクタの所有 wrapper に意味がある。専用 AppliedAST は未適用 variant を型で除去できるが、配列型や手続き callee など実消費項目を特定してから比較する。キャッシュには正規化された本体と定義側の純粋性を格納し、caller の外側を保存しない。wrapper と AppliedAST の採否は保留する。

## 推奨範囲、所有と工程案

**A を基盤に B を項目・宣言境界に絞る。** grammar、再帰する Expr/Pat、意味型、Scheme、Stage 3B の IR・キャッシュは維持する。解決済み宣言を推論・登録が直接扱うことで分岐と受け渡しが減る箇所だけ分離する。橋に同じ分岐が残り、追加の位置走査や変換だけが増える場合は現行型を維持する。全面分離は現時点で推奨しない。

通常の提出は検証済みの所有値を消費する案を基本とし、次段が同型なら in-place 更新を許容する。公開パーサーの SourceMap + ID の契約は維持。旧 `run_items` の書き戻しには定常的な必要性を確認し、原本が要る利用側は明示 clone、型付き結果を検査する回帰は同等の段階停止点または専用結果を使う。standalone の借用入力は複数の解析で原本を参照する需要がある場合に維持し、出力は所有値。低レベル登録は外部需要が確認できるものを残し、名前・候補・所属の検査を維持する。段階別に所有エラーを総作り直しする理由は現時点でない。

永続化するのは impl・Starlet のスキームと本体、候補 registry、正規化済み特殊化 payload。未処理モジュールの AST は探索中だけ所有し、利用時に消費する。所有エラーは必要な診断 payload と選択したソースを所有する。rollback は既存の状態復元用スナップショット、fixture はテンプレート・候補と SourceMap を同時復元する。通常の変換で前段 AST の借用や共有所有を導入しない。SourceMap の保持方針、定義側と使用側の span、生成済み CoreIR・VMIR の位置非依存を維持する。

| 工程案 | 範囲と依存 | ビルド・レビューの受け入れ条件 |
| --- | --- | --- |
| 4-1 提出境界 | 再レビュー後。公開提出の利用形態を確認し、所有入力と既存の検証を接続する。Raw 専用パーサー移行は工程から外す | 入力の所属・失敗時の状態・ソース寿命・外部モジュールと REPL を維持。旧 API を残す場合は用途と撤去条件を明示。需要が乏しければ変更を見送る |
| 4-2 解決項目 | 4-1 の API 判断後。standalone と通常経路の解決済み宣言を整理し provider と既存の順を維持。過渡変換が残る場合は同工程で撤去できる範囲に絞る | 候補、owner、forward reference、再帰、import/alias/re-export と循環、深い位置を照合。往復変換だけが増える場合は縮小 |
| 5A 推論境界 | 4-2 の結果を基にセッションと最終状態を点検し、逸脱経路が確認できる箇所を限定。独立 TypedAST を必須としない | 既存の let 一般化、solve/freeze、残余制約、純粋性、型・診断の同値性 |
| 5B / 6 適用境界 | 5A 後。lowering とキャッシュを監査し、現行入口、wrapper、Applied 型の利益を再比較 | ヒット・ミス・無効の型・位置・評価、VM 命令、手続きの評価順、rollback、fixture と所有エラー |
| 7 統合 | 採用した変更と残存する過渡 API の整理 | 工程ごとの回帰結果を照合し、不要な橋の撤去と全回帰を確認 |

後続の実装工程では各区切りを単独でビルドし、CI 相当の `cargo test -r --features test-fixtures --lib --test regression-suite --no-fail-fast -- --test-threads=8` を実行する。既存回帰に加え、対象変更に応じて不正段階入力、候補と provider の整合、深い位置と所属、型・制約・キャッシュ、実行結果と IR を比較する。今回の基準は486件成功、失敗0件。文書更新のためテストは再実行しない。

## 再レビューで判断する事項

1. A を基盤とし、解決済み項目・宣言に限定して B を試す範囲。直接消費による改善が得られない場合は共用構造を維持する判断。
2. 所有提出のシグネチャ、原本保持・型付き出力への実需要、外部登録と standalone の公開範囲。
3. 4-1 と 4-2 の採否・承認分割。5A で作業情報の分離、5B で適用後の境界を改めて判断する時点。

## 終了時の判断

森さんとの協議により、Issue #52 の実装終了点を Stage 3B と確定した。上記の A・B・C と移行工程は評価時点の判断資料。診断調査では、改善に先立って AST の全面再設計を要する十分な根拠は得られなかった。今回の型分離・所有提出 API の移行は見送る。次期は診断要求を先に決め、必要な境界のみ再評価する。

再評価時の指摘は次期へ引き継ぐ。所有入力は複製・保持の削減効果を確認して判断し、入力内容の検証を独立に保証する。解決済み項目を分離するなら既存の ResolvedItem を優先し、型統一そのものより再構築や情報の受け渡しの削減を測る。異なる Engine、削除済み ID、fixture、無位置と空区間、深い位置、意味と IR の同値性を回帰条件に含める。[診断調査](diagnostic-survey.md) · [次期開発への引き継ぎ](handoff.md)
