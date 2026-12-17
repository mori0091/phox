# モジュール処理と名前解決の再設計案

## 目的と前提

この文書は、現行のモジュール処理、名前解決、型環境の責務を整理し、モジュール処理を型推論から分離する移行案を示す。

設計上の前提は次のとおり。

- モジュール間の循環依存は禁止する。検出した場合はコンパイルエラーにする。
- モジュール依存関係は DAG とし、SCC 単位の型推論やモジュール間相互再帰は導入しない。
- `InferCtx` はモジュール別に保持する。
- `UnifiedContext` は `PhoxEngine` 全体で共有する。
- 型推論、単一化、制約解決など既存の型システムは、可能な限り維持する。
- この文書は設計案であり、言語仕様として決定していない点は「未決事項」に列挙する。

## 現状のモジュール処理の構造

### エンジンとモジュール環境

`PhoxEngine` は `RootModules`、モジュール別の `module_symbol_envs`、`extern_symbol_envs`、`module_infer_ctxs` を保持する。また `impl_env`、`starlet_env`、型単一化用 `ctx`、VM の `globals` はエンジン側に保持する。

起動時の `PhoxEngine::boot` は `core`、`prelude`、`std`、`__main__` を順に作成する。各 root は登録後に `run_mod` される。モジュールファイルは `load_module_src` が `.phx` として探索・読み込みする。

### 現行の呼び出し経路

通常の `run_mod` はソースを parse し、`run_items` に渡す。`run_items` は `compile_items`、CoreIR/VMIR lowering、VM 評価を行う。`compile_items` の中では概ね次の順に進む。

1. `infer_items`: item ごとに `resolve_item` → `infer_item` → `register_item`
2. `solve_items`: 残った制約を解決
3. `apply_items`: trait member／`*let` などを具体化
4. 型スキームを一般化

これはモジュール全体を先に名前解決する流れではない。

### `mod` と `use`

`resolve_decl` の `Decl::Mod` 処理は、子モジュールを module tree に追加し、inline body またはファイルを読み込み、`phox.run_items(sub, ...)` を呼ぶ。そのため子モジュールのコンパイルと評価が親の item 処理中に再帰的に行われる。子処理の後、親側に `use {name};` を合成して解決する。

`resolve_stmt_use` は `Path::resolve` で既存のモジュール木を引き、alias を `Module::using` に登録する。wildcard import は、その時点で対象 module の `SymbolEnv` に登録済みの名前を走査する。

`resolve_symbol` は相対名について、現在の symbol environment、module alias、trait member 名を確認する。ローカル環境では未登録名を local symbol として登録し、module 環境では module path を付けた `Symbol::Unique` を作る。absolute path の場合は対象 module のシンボル登録状況も調べる。

### 循環と宣言順序

現行の確認範囲には、モジュール依存グラフ、循環検出、`Loading`/`Loaded` 状態は見当たらない。モジュールは `mod` 宣言を処理したタイミングで追加・コンパイルされるため、利用可能な sibling module や symbol が宣言順に左右される可能性がある。

`infer_items` は一つの module 内でもソース順に推論と登録を行う。後続の値宣言は名前として `Symbol::Unique` にできても、その型スキームが未登録のため推論できないことがある。モジュール DAG 化だけでは、この同一 module 内の前方参照は解決しない。

### 現状の export

`Module` には `_exports` があるが、今回確認した処理では読み書きされていない。grammar にも `pub` 宣言は確認できない。初期移行では既存挙動を保つため、明示的な可視性を新設せず、現在 import 可能な宣言を公開対象として扱うのが最小変更である。

## 現在の環境の責務

| 構造 | 内容 | 現状の責務 |
|---|---|---|
| `SymbolEnv` | `Path -> Symbol` の表 | 相対名・ローカル名と解決済み symbol の対応。`duplicate()` は scope 用のコピーを作る |
| `Module::using` | `String -> Path` | import alias の保持 |
| `InferCtx` | `KindEnv`、`TypeEnv`、`TraitMemberEnv` | module ごとの kind、値/constructor 型スキーム、trait member scheme |
| `UnifiedContext` | `TypeContext`、`non_touchable` | 型変数の生成、union-find、型への束縛、単一化状態 |
| `ImplEnv` / `StarletEnv` | engine が保持する集合 | impl と `*let` の候補検索。現状は module 別の可視性境界ではない |

### `InferCtx` と `UnifiedContext` の関係

`PhoxEngine::module_infer_ctxs` により `InferCtx` は module path ごとに用意される。`InferCtx` は `Rc<RefCell<InnerInferCtx>>` を持ち、通常の clone は内部環境を共有する。`duplicate()` は内部の map をコピーして局所環境を作る。

一方、`UnifiedContext` は engine に一つある。`TypeEnv` に格納された `Type`/`TypeScheme` に含まれる `TypeVarId` は、この共有 `TypeContext` における ID である。`TypeVarId` は数値 index なので、型情報と単一化表は現行では同じ engine 文脈で解釈される。

`generalize` は対象型を `UnifiedContext` で repr し、現在の `InferCtx` の環境自由変数を差し引いて量化する。スキームの `instantiate` は量化変数を `UnifiedContext` から新規採番した型変数へ置換する。

### 現在のモジュール間型情報共有

`resolve_symbol_absolute` は import 先の `SymbolEnv` を調べた後、対象の `InferCtx` から値/constructor の type scheme や型 constructor の kind を取得し、利用側 `InferCtx` に登録する。trait import では trait member の scheme もコピーする。このため、現行の名前解決は型環境を参照・更新しており、名前の対応付けと型情報の輸入が結合している。

impl と `*let` は engine 全体の `ImplEnv`/`StarletEnv` を通じて検索される。impl member 情報を module scope に移す TODO もある。モジュール別 impl 可視性は、この移行とは分けて検討する。

## 目標とするコンパイルパイプライン

### 1. モジュール発見・読み込み

entry module から `mod` 宣言をたどって全モジュールを読み込み・parse する。この段階では型推論、VM lowering、評価をしない。各 module path と AST を保持し、重複定義や読込失敗を明確に診断する。

### 2. 依存 DAG の構築・検証

`use`、暗黙 import、親が子 module の宣言を使う関係から依存辺を作る。辺を「利用側から提供側」と定義し、トポロジカル順序では提供側を先に処理する。循環はコンパイルエラーとする。依存検査後、処理順を固定する。

SCC 型推論、循環を通した反復推論、モジュール間相互再帰用の仮スキームは導入しない。

### 3. 全 module の宣言ヘッダ収集

型名、constructor、trait/member、値名、impl、`*let` などの宣言名を型情報とは独立して収集する。名前空間ごとに canonical symbol を割り当て、重複定義を検査する。型定義のパラメータ数から kind の形を予約することはできるが、型変数割当てや scheme 構築は型フェーズに残す。

### 4. import/export 表の確定と名前解決

宣言ヘッダから import/export 表を作り、alias と wildcard import を確定する。その表を使って値、型、constructor、trait、pattern、annotation、impl 本体の参照を解決済み symbol に変換する。このフェーズは `InferCtx` の型スキーム/kind を参照・変更しない。

ローカル束縛は現在の scope traversal を維持する。block 内 `use` が許される場合は、その lexical position に従って import 表を参照する。

### 5. 依存順の型定義・型推論

提供側 module から順に型フェーズを実行する。依存先の完成済み公開型情報を利用側の `InferCtx` に供給し、型定義の kind/constructor scheme、trait signature を登録・検証する。その後、既存の式推論、制約生成、solver、一般化を利用する。

`InferCtx` は module 別のまま、`UnifiedContext` は engine 全体共有のまま維持する。既存 `infer_expr`、`TypeContext::unify`、`solve` の変更を小さくする。

同一 module 内の値宣言は当面ソース順を維持する。後続値参照を許すには、型注釈の先行登録など別の設計が必要であり、module DAG と混同しない。

### 6. impl 適用・lowering・評価

型情報が確定した後に trait member/`*let` の具象化を行う。impl body は定義元 module で一度名前解決して保持し、具体化時の呼び出し側再解決をなくす方向を目指す。続いて CoreIR、VMIR を生成し、VM globals 登録と評価を依存順に行う。

## 変更対象と変更方針

| 対象 | 現状 | 変更方針 |
|---|---|---|
| `src/api.rs` | `infer_items` が item ごとに resolve/infer/register。`run_items` が compile/lower/eval を一体化 | module graph 全体の各フェーズを制御する入口を追加し、各 module の AST・結果を保持 |
| `src/api/loader.rs` | `load_module_src` が指定 path のファイルを読む | module discovery から再利用し、読込と compile/eval を分離 |
| `src/resolve/resolve_decl.rs` | `mod` 中に子を即 `run_items`。trait/type/impl も個別に解決 | module discovery と宣言ヘッダ収集を分離。resolver から再帰的実行を除く |
| `src/resolve/stmt_use.rs` | 現時点の `SymbolEnv` を走査して import を作る | 完成した宣言/export index から import 表を構築 |
| `src/resolve/resolve_symbol.rs` | absolute import 時に `InferCtx` から型情報をコピー | 名前だけを canonical symbol に解決。型情報の供給を型フェーズへ移す |
| `src/resolve/decl_type_def.rs` | 型名解決と TypeVarId 割当て・Type 構築が同居 | 型名の symbol 解決と、型変数・型表現構築を分離 |
| `src/resolve/decl_trait.rs` | trait/member 登録と scheme 構築を同時実行 | header には名前を登録し、signature/scheme は型フェーズで構築 |
| `src/typesys/register.rs` | item 処理後に kind と constructor scheme を登録 | 依存順の型フェーズで登録。宣言ヘッダとの二段階を明確化 |
| `src/typesys/apply_trait_impls.rs` | 選択した impl body を呼び出し側で再 resolve | 定義元で解決済み body を保持して適用 |
| `src/module/*` | `Module` tree、`using`、`RootModules` を管理 | module graph/import-export index の保持場所を定める。既存 path/symbol は初期移行で再利用 |

### 変更を抑える方針

- `Symbol`、`TypeScheme`、`InferCtx`、`UnifiedContext`、solver をまず維持する。
- Resolver から `InferCtx` の読み書きを除き、名前解決は宣言/import index を参照する。
- 依存先の type scheme/kind を importer `InferCtx` に渡す処理は型フェーズに明示的に置く。
- `ImplEnv`/`StarletEnv` の module-scoping は影響範囲が大きいため、初期移行では既存方式を維持し、可視性変更を別段階にする。
- モジュール循環禁止により、SCC 推論、相互再帰解決、循環に対する型スキームの反復更新は実装しない。

## 未決事項

1. **module dependency edge の定義:** `use` のみか、`mod child` による親子関係、暗黙 prelude、型/trait の参照も辺に含めるか。
2. **`use` の探索規則:** `use` は宣言済み module のみを参照するのか、暗黙にファイルを発見するのか。現行コードでは `mod` がファイルを読み、`use` は既存 module tree を参照する。
3. **export policy:** 初期は全宣言を公開扱いにするか。将来 `pub`/private を導入するか。`_exports` は現在実用されていない。
4. **値宣言の前方参照:** ソース順制約を維持するか、型注釈を導入して前方参照を許すか。
5. **trait/impl の可視性:** 現行の engine 全体共有 `ImplEnv` を維持するか、依存/import による可視集合を設けるか。
6. **trait member symbol の名前空間:** 現行 `Symbol::trait_member(name)` は member 名ベース。異なる trait に同名 member がある場合の識別と export/import alias の仕様。
7. **module の実行意味:** 全 module を型検査してから依存順に評価するのか、module ごとに型検査・lower・評価を完了するのか。VM globals の初期化順を定義する必要がある。
8. **型定義間の依存:** DAG 制約を module 間だけに適用するか、型定義間にも適用するか。型定義内での再帰型は module 循環とは別に仕様化する。
9. **エラー診断:** 循環経路全体、import 元と提供元の span、未定義名と非公開名の区別をどの AST 情報で報告するか。

## 実装の段階分け

### Stage 0: 現状仕様と回帰基準の固定

既存の `mod`/`use`、alias、wildcard、prelude、trait import、型 constructor import の振る舞いを整理する。公開API `eval`/`PhoxEngine::run` の期待値も確認する。

### Stage 1: module graph と循環エラー

AST を読み込むだけの discovery を追加し、全 module path と `use` 依存を収集する。トポロジカルソートと循環エラーを実装する。型推論・lowering・評価の既存経路はまだ維持する。

### Stage 2: 宣言ヘッダと import index

全 module の宣言名を先行収集する。`mod` の逐次処理順に依存しない import/wildcard 解決を行う。初期版は既存 visibility を保ち、重複名と未知 import を検出する。

### Stage 3: Resolver の型環境依存を解消

名前解決済み AST を作り、`resolve_symbol_absolute` から kind/type scheme のコピーを除く。型定義・trait の名前解決部分と型情報構築部分を分割する。impl body も定義元 module で解決済みにする。

### Stage 4: 依存順の型環境構築・推論

依存先の `InferCtx` 情報を型フェーズで importer に供給し、依存順に型定義・型推論・制約解決を行う。既存 solver と `UnifiedContext` は維持する。同一 module 内の値宣言順序は変えない。

### Stage 5: lowering・評価の分離

全 module の型処理と impl 適用後に CoreIR/VMIR を生成する。VM globals の登録・評価順を依存 DAG に沿って固定し、`run_items` の compile/lower/eval 一体化を分割する。

### Stage 6: 可視性と impl scope の整理

必要であれば `pub`/private export と module-scoped impl/`*let` 候補を導入する。これは名前解決分離の最小要件ではないため、互換性判断後に個別変更とする。

## 各段階のテスト方針

この節はテスト計画であり、この文書作成時にテストは実行していない。

| 段階 | 追加・更新するテスト |
|---|---|
| Stage 0 | 既存の module/import、alias、wildcard、prelude、trait、型定義、評価の期待挙動を回帰ケース化 |
| Stage 1 | DAG の単純依存、複数依存、自己循環、2 module 循環、長い循環、未知 module、重複 `mod`。循環時に型推論や VM 評価へ進まないこと |
| Stage 2 | 宣言順に依存しない `use`/wildcard、alias 衝突、未知名、複数名前空間、重複宣言、親子 module import |
| Stage 3 | 値/型/constructor/trait/member/annotation/pattern/impl body が解決済み symbol になること。Resolver 実行で `InferCtx` が変更されないこと |
| Stage 4 | 依存先からの型 scheme/kind/trait member の受け渡し、polymorphic scheme の独立 instantiate、型エラーと trait 制約エラー、既存 HM 推論の回帰 |
| Stage 5 | module globals の依存順初期化、依存 module の式評価、runtime error の伝播、CoreIR/VMIR の既存テスト |
| Stage 6 | private 名の拒否、公開名の import、trait impl 可視範囲、同名 trait member、既存プログラムとの互換性 |

テストは層ごとに分ける。module graph/import index/resolver の単体テスト、型環境を含む compiler integration test、VM 評価の既存統合テストを用いる。循環エラーについては診断位置・依存経路も検証する。

## 参照した主要箇所

- `src/api.rs`: `PhoxEngine`、`boot`、`infer_items`、`compile_items`、`run_items`
- `src/api/loader.rs`: `load_path`、`load_module_src`
- `src/module/module.rs`: `Module`、`using`、module tree
- `src/module/symbol_env.rs`: `SymbolEnv`、`duplicate`
- `src/resolve/resolve_decl.rs`: `mod` の即時読み込み・実行
- `src/resolve/stmt_use.rs`: import alias と wildcard
- `src/resolve/resolve_symbol.rs`: 相対/絶対名前解決と型情報コピー
- `src/resolve/decl_type_def.rs`、`src/resolve/decl_trait.rs`: 型/trait 宣言の解決と型情報構築
- `src/typesys/infer_ctx.rs`: module 型環境
- `src/typesys/unified_context.rs`、`src/typesys/type_context.rs`: 型変数・単一化
- `src/typesys/scheme.rs`: 一般化・instantiate
- `src/typesys/register.rs`: kind と constructor scheme の登録
- `src/typesys/solver.rs`: 型/trait/overload 制約解決
- `src/typesys/apply_trait_impls.rs`: trait 実装式の適用と再名前解決
