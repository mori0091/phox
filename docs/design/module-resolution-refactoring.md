# モジュール処理と名前解決の再設計

## 現在の工程

Stage 0〜3 および Stage 4 / Step A〜E4 は完了。indexed 経路は opt-in
で、旧経路がデフォルト。E5 で標準化と全件回帰・性能確認を行い、
E6 で旧経路を段階的に廃止する。当初の Stage 5 の型情報統合は E1〜E4
に、Stage 6 の有効化と廃止は E5・E6 に統合した。工程の詳細は
[計画](module-resolution-refactoring-plan.md)、実装状況は
[handoff](module-resolution-refactoring-handoff.md) を参照。

以下の実装状況・未決事項は初期設計時の記録を含む。現在の進捗と
確定規則は上記計画および handoff を優先する。

## 現在の確定方針

この節を本設計書の規範とする。段階ごとの作業計画は [module-resolution-refactoring-plan.md](module-resolution-refactoring-plan.md) に記載する。

- `mod` は module tree の親子関係を作り、inline／file-backed module を発見する。`mod` 自体はコンパイル依存を表さない。
- `use` は名前を import／re-export し、alias を登録する。`use` の循環は同一 root 内なら許容する。root module を跨ぐ循環は禁止する。
- コンパイル依存グラフの構築は現在の作業目標に含めない。
- module のトップレベル宣言（`type`、`trait`、`let`、`let rec`、`*let`、bootstrap 宣言）が名前空間の宣言を提供する。
- 名前解決は型検査より前に独立して実行し、後続の型検査が canonical symbol を使えるようにする。
- 既存 AST、`Symbol::Unique(Path)`、`TypeDef`、`NamedImpl`、`NamedStarlet`、型推論・trait impl 適用を可能な範囲で維持する。
- block-local `use` は現在の仕様対象に含めない。

## 現行実装の事実

### Module とコンパイル経路

`Module` は親子 module tree と `using` alias を持つ。`resolve_decl` の `Decl::Mod` は子を作り、AST または `.phx` を読み込み、子に `run_items` を実行した後、親へ `use name;` を合成する。`run_items` は compile、lower、評価をまとめて行う。

Stage 1 で `run_mod` に discovery prepass が加わり、子 AST を保持して `resolve_decl` に渡す。これにより通常の `run_mod` 経路で子 source の再 parse を避ける。子のコンパイル順・評価順は現行の再帰処理のままである。

### 名前解決と型情報

`resolve_symbol_relative` は `SymbolEnv`、module alias、trait member、module-local symbol の順に扱う。`resolve_symbol_absolute` は module tree と symbol／型環境を調べ、symbol を解決すると同時に kind／type scheme／trait member scheme を importer にコピーする。

型定義は `RawTypeDef` から `TypeDef` へ、impl は `RawImpl` から `NamedImpl` へ、`*let` は `RawStarlet` から `NamedStarlet` へ変換される。`Symbol::Unique(Path)` は canonical symbol として利用できるが、trait member は現在 `Symbol::Local(name)` であり、trait owner を symbol 自体に含まない。

### Bootstrap と宣言登録

`PhoxEngine::new_core` は source を実行する前に `bootstrap` を呼ぶ。primitive type と builtin function は `SymbolEnv`／`InferCtx` に登録されるが、従来の環境には宣言 origin の記録がない。

通常の type／constructor 登録は `InferCtx` の map insert で同一 symbol の値を置き換える。value scheme も `put_type_scheme` で map に入る。trait member schemes は set に追加され、同名 member を持つ別 trait も現行の名前表現では同じ local symbol 名になり得る。`StarletEnv` は scheme 表現を key にし、同名異型 overload を保持する一方、同一 scheme の重複登録は conflict とする。

## 名前解決前処理の目標

1. `mod` をたどって module tree と全 AST を発見する。
2. module／namespace／名前から宣言を検索できる declaration index を構築する。source と bootstrap の origin を記録し、trait member には owner trait を別途保持する。
3. `use` の import／re-export／alias binding を index から解決する。同一 root 内の import cycle は受け入れる。
4. 値、constructor、pattern、type、trait、impl などの参照を canonical symbol に解決してから、既存型検査へ渡す。

この処理ではコンパイル依存順を計算しない。名前の存在・provider の識別と、型情報の受け渡しは別段階に保つ。

## 現在の Stage 2 設計

`DeclarationIndex` は module ごとの宣言 entry を保持する。各 entry は namespace、name、symbol、origin を持つ。trait member は現行の `Symbol::trait_member(name)` を保ちつつ、owner trait を別情報で記録する。lookup は重複 entry を保持して返し、index 自体は新しい重複判定規則を導入しない。

bootstrap 宣言は engine の bootstrap 登録時に index へ追加される。source 宣言は discovery 済み AST から記録される。複数回の `run_mod`／`run` に対する source entry の置換・蓄積方針は、既存環境の再利用・上書き挙動と整合させる必要があり、未決である。

## 未決事項

- root を跨ぐ `use` 循環を、どの root model／API で検査するか。現行 `RootModules` は root を保持するが、宣言 provider の跨 root 参照を明示管理しない。
- DeclarationIndex の source entry を複数回の `run_mod` で置換するか累積するか。既存 resolver は環境ごとに map overwrite、set insertion、global overload 登録を使い分けるため、一律の重複規則は置けない。
- trait member の同名宣言は異なる owner を保持できるが、現行 resolver／型環境は member symbol を名前だけで表す。Stage 3 以降で owner 情報をどこまで名前解決に反映するかは、既存意味論を変えない範囲で決める。
- impl／`*let` の provider と可視範囲は engine-global environment にある。名前解決前処理で module-scoped 可視性を新設するかは別途判断する。
- file module の重複 `mod`、同一 module 内重複宣言、異 namespace 同名宣言の診断仕様は未定義であり、index は現時点で拒否しない。
