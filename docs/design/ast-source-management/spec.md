# AST・ソース管理基盤の設計

[現行実装](current-state.md) と [工程表](plan.md) を参照。Stage 0 レビューで確定した方針と Stage 1 の実装を記録する。後段の AST 型は設計案。

## 合意済み方針

- `PhoxEngine` が AST、モジュール、意味解析に依存しない `SourceMap` を所有する。不変なソーススナップショットを登録し、同一ファイルを再ロードしても ID を新規発行する。意味情報の rollback から除外し、上位層が提出単位で寿命を管理する。
- 出所、スナップショット、テキスト内容、モジュールをそれぞれ識別する。将来のテキスト共有や SHA-256 によるファイル内容の変更管理を設計上妨げない。
- パース呼び出し側が登録し、LALRPOP の grammar parameter で `SourceId` を渡す。文法アクションで AST に位置を付け、生成パーサーのエラーは呼び出し境界で関連付ける。
- 位置は登録済みテキストの UTF-8 バイト半開区間。空区間を許し、位置の欠如は `Option<SourceSpan>` で表す。複数のノードは同じ位置を保持できる。行・列は診断時に計算する。SyntaxId、Syntax Index、汎用変換由来管理は今回の範囲外。
- 非空のインライン本体は親と同じスナップショットを使う。外部宣言には `mod m;` を使用し、空の宣言ブロック `mod m {}` は構文エラーにする。外部宣言は親、外部本体は対象ファイルに属する。REPL は提出ごとに登録し、失敗後も参照可能とする。
- Raw、Resolved、Typed、Applied の不変条件に合わせて型を分ける。論理境界、Rust 型境界、実行順を区別し、下流構築後に Raw を解放可能にする。CoreIR 以降はソース情報から独立させる。
- 型、制約、解決キー、特殊化キーの意味的同一性を維持する。特殊化の定義元と利用元を区別する。言語仕様、評価結果、診断表示を維持する。

## Stage 1 のソース型と API

[source.rs](../../../src/source.rs) は標準ライブラリにだけ依存する。ソース型と独立したマップの操作を公開し、engine のマップは `PhoxEngine::source_map(&self) -> &SourceMap` で参照する。engine の可変マップは内部に保持する。ID、範囲、スナップショットのフィールドは非公開。

```rust
pub struct SourceId(NonZeroU64); // Copy, Eq, Hash
pub struct Span { start: usize, end: usize } // Copy, Eq, Hash
pub struct SourceSpan { source: SourceId, range: Span } // Copy, Eq, Hash

pub enum SourceOrigin {
    File(PathBuf),
    Repl { submission: u64 },
    Builtin { name: &'static str },
    Stdin,
    Api,
}

pub struct SourceSnapshot {
    origin: SourceOrigin,
    text: Rc<str>,
}

pub struct SourceMap {
    snapshots: HashMap<SourceId, SourceSnapshot>,
}
```

`register(&mut self, origin: SourceOrigin, text: Rc<str>) -> Result<SourceId, SourceIdExhausted>` は登録された実体に新しい ID を割り当てる。`get(&self, id: SourceId) -> Option<&SourceSnapshot>`、`span(&self, id: SourceId, range: Span) -> Option<SourceSpan>`、`slice(&self, at: SourceSpan) -> Option<&str>` を想定する。 `Span::new` で開始と終了の順序を検査し、`str::get(start..end)` で境界を検査する。入力ファイル名は loader が返したパスを出所とし、ファイルの同一性判定やモジュールの検索キーには使わない。

プロセス共通の `AtomicU64` に最後に発行した値を記録し、`fetch_update` と `checked_add` で次を取得する。atomic の更新順で複数スレッド間の重複を防ぐ。ID 発行は他のメモリ操作を同期する必要がないため `Relaxed` を使う。最大値まで発行でき、枯渇後はエラーを返す。発行済み ID は他プロセスへの永続化を想定しない。

`remove(&mut self, id: SourceId) -> Option<SourceSnapshot>` はマップ内の該当エントリを返して取り除く。発行器や別のマップには影響しない。`SourceSpan` は作成時点で検証済みの値であり、対応するスナップショットの生存期間は上位層が管理する。削除後の参照は `None` になる。

| テキストの所有 | 適合性 |
| --- | --- |
| `String` | loader のヒープ割り当てを再利用できる。通常の解析は登録直後の短い借用で足りる。fixture 間で共有する場合や、テキストを借りながら engine を更新する処理では、別の所有手段が必要になる。 |
| `Rc<str>` | `Rc` と `RefCell` を使う現行の単一スレッド engine に合う。短い借用またはハンドル複製で解析でき、fixture と将来のテキスト共有に対応しやすい。loader の `String` を変換する際のコピーと参照カウントの費用を伴う。 |
| `Arc<str>` | スレッドをまたいでスナップショットや診断ハンドルを共有する契約が必要なら適合する。engine 全体のスレッド安全性は別途必要で、現時点では atomic 参照カウントの利点が小さい。 |

engine は `Rc<str>` を使用する。共有起動 fixture の `OnceLock` には ID、出所、本文の `String` を保存し、復元先で `Rc<str>` を組み立てる。同一の論理スナップショットに同じ ID を保持し、マップと本文の割り当ては復元先ごとに独立する。登録は `&mut SourceMap`、解析は短い `&str` 借用で順次行う。解析結果は位置と所有ノードを返して借用を終え、その後に engine を可変借用する。探索には engine 全体の代わりにマップまたは登録コールバックを渡す。モジュール、start-up fixture、診断に AST からソーステキストを借用させない。

## 提出単位のソース寿命

Stage 2A 以降で、上位層が提出中に登録した ID を追跡する。成功した提出では全登録を保持する。失敗時は意味情報の rollback 後に、当該提出の登録分を engine のマップから所有エラーへ移管する。報告中はエラーから参照し、エラーの破棄時に本文を解放する。外部モジュール探索中の登録および状態保存前の parse・探索失敗も含める。既存提出・fixture の ID を削除対象から外し、破棄対象の ID を持つ意味情報やキャッシュが永続状態に残らないことを検証する。公開の提出 API は engine を借用しない所有エラーを返す。具体的な登録経路と REPL の処理は [Stage 2A](stage-2a.md) に記録する。成功済みのソースの自動回収は対象外。

## パースとソース位置の移行方針

1. engine に `parse_registered_items(&mut self, origin, text)` 相当を置く。登録済み入力を内部パーサーへ送り、`grammar(source_id: SourceId);` と Lexer を使う。式、型、項目リストのラッパーも同じ入口規則を適用する。ファイル CLI、REPL のファイルコマンド、外部探索、ファイル由来の起動ルートは出所を引き継ぐ。builtin の署名と暗黙 import は組み込みテキストとして登録する。
2. 通常の文法位置は登録時の正確なテキストから作った Lexer の `@L/@R` を用いる。パーサー内部の `SourceSpan::from_parser` 相当は狭く公開し、空リスト、EOF、ゼロ幅、合成構文と複合ノードをテストする。手作りの token iterator と任意の ID から `SourceSpan` を生成できると不変条件が破れる。位置付き生成文法は crate 内に閉じる。複合範囲の結合は同一ソース内に限る。
3. Lexer が持つエラー範囲は、`LocatedLexError { kind, span: Span }` 相当で失わずに伝える。呼び出し境界では token、EOF、invalid token、文法アクションの user error を区別し、確認できるときに `Option<SourceSpan>` を付与する。位置不明なエラーは `None`。上位エラーにも位置を保持する。REPL は構造化された `UnrecognizedEof` で継続を判定する。既存の表示を維持し、汎用の構造化診断は別工程で検討する。
4. AST 位置は必ず書かれた箇所を表すノードと、合成可能なノードで使い分ける。現行共通型の最初の移行は `Option<SourceSpan>` を基本とし、フェーズ型導入時に保証できる箇所を必須化する。`None` は無位置、`Some(0..0)` は正当な空区間。親子・型引数・フィールドの各位置は個別に保持し、trait head の引数位置は意味引数に対応させる。
5. 既存公開 Rust API の後方互換性は必須としない。`parse*` はマップを使う API に移行し、LALRPOP の生成文法は crate 内部に限定する。`run_items` は AST に合わせて再設計できる。ホスト構築 AST は無位置を許し、他 engine 由来の位置は対応するスナップショットが受け入れ側で参照できる場合に限り受理する。`Parsed<T>` は具体的な必要性が確認されるまで導入しない。移行用の旧経路は役割を終えた時点で廃止する。公開シグネチャと確定したエラー契約は [Stage 2B / 3A](stage-2b-3a.md) を参照。

REPL はパース試行のたびに新しい ID を持つ不変スナップショットを登録し、同一提出の各試行に同じ番号を付ける。番号は REPL 側が管理する。継続判定専用パーサーと二重パースは導入しない。`UnrecognizedEof` による継続は失敗確定から区別する。成功時は提出中の登録分を保持し、失敗確定時は所有エラーで報告まで保持する。入力処理で観測した中断や EOF では保留中の登録を破棄する。`:run` はコマンドを除いた実際のパース対象を登録し、`:load` の初回はファイル由来、続きの入力を加えた試行は REPL 由来とする。

## フェーズ型の提案

| 型境界 | 事後条件と所有 |
| --- | --- |
| `syntax::raw::Program` | 表層の名前、型構文、宣言と子項目を保持する。型推論の変数や選択状態を持たない。 |
| `syntax::resolved::Item` | ローカル束縛、名前空間、参照先が決まる。オーバーロードは候補集合を持てる。型注釈は意味型に解決済み。Raw の借用を残さない。 |
| `syntax::typed::Item` | 推論の途中用データから構築し、実行対象の型と overload 選択が確認済み。汎用定義は一般化した制約をテンプレートとして保持できる。手続きの非評価構文は評価式の型不変条件を課さず専用型で表す。 |
| `syntax::applied::Item` | 実行位置で必要な実装と本体の適用が完了。pending overload や未適用の実行参照を表せない。CoreIR の入力をこの型に限定する。 |

たとえば `RawRef { name: SpelledName, at: Option<SourceSpan> }` と `ResolvedRef { target: RefTarget, at: Option<SourceSpan> }` を分け、`RefTarget` をローカル、単一宣言、オーバーロード候補で表す。 `TypedExpr` の評価式では `ty: Type` を必須にし、選択済み参照を専用の variant で表す。既存の `Expr` は移行中の推論作業型として残せる。初期は private コンストラクターを置き、後段が未検証の構造を直接生成できる経路を閉じる。

共有の候補は `Lit`、演算子種別、意味が変わらないラベルや位置値。名前出現の薄い `Located<T>` は payload の型で段を分けられる場合に限り共用する。名前・型注釈・宣言・手続き・パターンは、形が似ていても解決前後で不変条件が異なる部分を専用型にする。`ResolvedItem` は既存のロジックを再利用する出発点で、通常経路との同値性を個別に検証する。

解決と推論を全モジュール一括のパスにする必要はない。宣言 index/import と provider 準備を前置し、現在の項目順、子の再帰、kind と scheme の公開時点を保って段を変換する。Raw AST は下流型が必要な情報を所有した時点で破棄可能とし、探索表や index に跨る raw の残存を検証する。旧 `run_items` の成功時書き戻しは互換境界で扱う。

## 特殊化と CoreIR

キャッシュキーと無効化条件は現行と同じ意味を持たせる。利用側の式には現在の位置、キャッシュする本体には定義側の各ノードの位置を保持する。定義に対応する範囲がない合成フィールドは `None`。同一キーのヒット時も、現在の適用サイトで外側の式を組み立てる。定義本体の根の位置を保持する追加フィールドは、具体的な診断要件が確認されるまで導入しない。ラベル付きの診断や一般化された履歴をこの段階の必須条件にはしない。

Stage 3B で CoreIR 用にソース位置を持たない `CorePat` と rest 型を用意し、lowering で変換する。束縛順、構築子、ラベル、配列 rest の意味を保持し、VMIR は `CorePat` から VM パターンを生成する。従来 CoreIR の位置を調べていたテストは lowering 入力の AST で位置を検証し、CoreIR 側では投影の意味と評価を検証する。

Stage 3B ではキャッシュの格納値を特殊化した body と purity に絞り、使用側固有のメタデータを格納判定から除く。再利用に必要な型・制約・閉包の検査を維持する。CoreIR と VMIR の生成済みデータは AST 固有型と位置情報から独立させる。変換境界は AST と共通 Error を利用できる。Lit は runtime に置き、既存パスから再公開する。

Engine の内部状態への外部からの変更は所属を検証する境界を通す。所属不明の位置は永続状態を変更する前に構造化エラーで拒否する。可視性は責務と実際の公開要件に合わせる。[Stage 3B 詳細設計](stage-3b.md)

### Stage 3B の責務境界

公開 AST 提出と低レベル登録は、位置付き入力を永続状態の変更前に検証する。候補集合は Engine 間で移送できるため、取得・制約化の受け入れ側でも検証する。Engine の impl・Starlet 環境の外部参照は読み取り専用とする。不正な位置は構造化した拒否理由として扱う。通常のエラーが保持する位置は rollback 後に提出分を移管し、必要な既存スナップショットを選択共有する。

キャッシュの格納境界には正規化済みの本体と定義側の純粋性を渡す。AST から CorePat への変換は CoreIR lowering で行う。生成済みの CoreIR と VMIR は位置から独立し、変換インターフェースは共通 Error を使用する。[統合監査](stage-3b.md#stage-3b-6-の統合監査)
