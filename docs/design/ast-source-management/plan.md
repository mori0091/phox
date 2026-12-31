# 実装工程と検証計画

[現状調査](current-state.md) と [詳細設計案](spec.md) を参照。工程表は Stage 0 レビューで確定。後段の AST 型と PR 分割は各着手前に判断する。

## Stage 工程表

| Stage | 範囲・依存 | 完了条件と検証 |
| --- | --- | --- |
| 0 | 現状調査、設計、工程、引き継ぎ | 4文書で現状と提案を提示し、判断事項と検証方法を特定する。 |
| 1 | ソース型、非再利用 ID、engine 所有、fixture 移行の土台 | 登録・参照・範囲検証・個別削除が動く。別マップ、スレッド並行発行、枯渇、同一ファイル再登録、空区間、UTF-8、境界外、削除、fixture 復元を単体検証する。現行コンパイル経路は動作する。 |
| 2A | 入口、出所、提出単位のソース寿命。CLI、REPL、boot、builtin、外部探索。Stage 1 に依存 | 呼び出し側が登録し、file、stdin、REPL、API、組み込みを識別する。成功時は保持する。失敗時は rollback 後に提出分だけを所有エラーへ移し、エラーの破棄で解放する。[Stage 2A](stage-2a.md) を参照。 |
| 2B / 3A | 位置付きパーサーと raw 側の移行を同時に接続。grammar parameter、Lexer とパーサーエラー境界、名前、式、型、宣言、パターン | 全入口が同一規則で位置を付ける。部分範囲、Unicode、EOF、字句エラー、暗黙構文を検証する。旧型との互換変換を設ける場合は相対位置を有効な所属情報とともに扱う。 |
| 3B | 解決、推論、solver、置換、適用、キャッシュへの伝播。CoreIR のパターン分離をここで前倒し | 位置欠如を明示し、定義元と利用元を取り違えない。CoreIR と VMIR のソース依存を解消する。型・制約・解決・キャッシュの意味同一性とキャッシュ有無の評価差分を検証する。 |
| 4 | Raw / Resolved を分離。index、provider、standalone resolver、公開 AST 入力との整合 | 同等の依存順と名前解決結果を保つ。名前解決後の型から Raw 借用を排除し、変換に必要な最後の参照の後で Raw を破棄できる。前方参照、子モジュール、ローカル束縛、候補集合を回帰検証する。 |
| 5A | Typed 境界。項目単位の推論、一般化、制約解決、選択確定。Stage 4 に依存 | 推論の途中の状態と確定した評価式・汎用テンプレートを型で区別する。残余制約、候補限定、曖昧性、再帰、手続きの純粋性の回帰を確認する。 |
| 5B / 6 | Applied 境界と特殊化の監査。Stage 5A に依存 | lower が Applied 入力だけを取る。実行参照の適用を型で保証し、別ファイル・別 REPL 提出でのキャッシュヒット時も由来を検証する。追加の由来フィールドは具体的な診断要件が判明した場合に審査する。 |
| 7 | 通し検証、合意した互換経路の整理、設計更新 | 起動、CLI、REPL、公開 API、テスト fixture で通し検証し、基準動作を維持する。 |

Stage 2 の登録と Stage 3 の位置変換は、登録経路の整備と位置付き構文木への切替で区切る。後者では grammar parameter と raw 位置を一緒に変更すれば、範囲を所属スナップショットなしで受け渡す過渡経路を短くできる。CoreIR のパターン分離は `SourceSpan` が下流に漏れる経路を早期に閉じるため Stage 3B に置く。Stage 4 は現行の宣言登録と推論の交互実行を維持する。Stage 5B と 6 は同じ適用結果とキャッシュ値に触れるため、型境界を導入する作業と由来の検証を同じ完了条件にする。各区切りでコンパイラが動く状態を求める。一般的な構造化診断は別工程・別 PR を原則とする。

## 回帰テストの対応表

| 事例 | 現行のカバレッジ | 追加する検証 |
| --- | --- | --- |
| 別ソースの同一オフセット | 各テストが対応する文字列を渡して範囲を照合 | 同じ数値範囲に異なる文字を置き、ID により正しいテキストへ解決する。別マップの参照も確認する。 |
| インライン | `tests/module_discovery.rs`、`tests/reference_items.rs` の探索・位置保存 | 宣言、括弧、本体および子の式が親の同じ ID を持つ。 |
| 外部の `mod child;` | `tests/module_discovery.rs` のファイル探索と外部内インライン | 親宣言と外部本体が別 ID、外部内のインラインは外部本体と同じ ID。外部ファイルでの parse 失敗の出所も確認する。 |
| 同じファイルの再ロード | モジュール探索と衝突検査あり。スナップショットの概念は未導入 | 同一出所・同一内容でも別 ID。本文編集後は旧位置が旧本文を参照する。モジュールの再宣言規則は既存のまま。 |
| 複数 REPL 提出 | `tests/incremental_index.rs` の繰り返し投入に相当する engine API テスト | 同一オフセットを持つ提出が独立。各継続試行の ID が異なり、同じ提出番号を持つこと、`:run`、`:load` をそれぞれ確認する。 |
| 失敗と rollback | `tests/incremental_index.rs`、`src/api/compilation.rs` の型・特殊化失敗後の復元 | parse、探索、型付け、適用の失敗時は報告まで参照可能で、engine のマップからは失敗分だけが移管され、報告後のエラー破棄で本文を解放する。永続状態に破棄 ID の参照が残らず、次の成功で ID が再利用されない。 |
| 組み込み | `src/api/bootstrap.rs` の型スキーム検証、起動 fixture | builtin 署名、固定 import、ファイル由来の標準モジュールと無位置のプリミティブを区別。実起動と fixture の位置参照を比較する。 |
| Unicode | `tests/infer.rs` の UTF-8 オフセット、`tests/reference_lexical.rs` のパターン範囲 | 日本語等の前後で byte slice と診断用行・列を確認し、途中バイトや範囲外を拒否する。 |
| 空区間と無位置 | `tests/reference_items.rs`、`tests/infer.rs` の空本体と暗黙 unit、文字列内部 | `Some(0..0)` と `None` を区別。空テキストと EOF も対象。 |
| キャッシュのソース横断 | `src/typesys/specialization_cache.rs` の use site、定義名、キャッシュ寿命のテスト | 三種類のキーでキャッシュヒットを観測し、定義元と現在の利用元を別々に取り出せること、キャッシュなしと結果が一致することを確認する。 |
| 型・制約同一性 | `tests/reference_types.rs` の raw type 位置と意味型、`tests/resolved_overload_solver.rs` の選択 | 別の ID と範囲から得た意味 Type、TraitHead、制約の等価性・ハッシュ・集合挙動、および overload とキャッシュのキーを比較する。 |
| 仕様・評価 | `tests/pipeline.rs`、`tests/module_resolution_baseline.rs`、`tests/procedure_system.rs`、VM・型・trait 等の回帰 | 各移行区切りで既存の結果と比較。CoreIR のパターン投影では式と評価、位置は変換直前の AST を検証する。 |

実装段階での CI 相当コマンドは以下を使用する。

```sh
cargo test -r --features test-fixtures --lib --test regression-suite --no-fail-fast -- --test-threads=8
```
