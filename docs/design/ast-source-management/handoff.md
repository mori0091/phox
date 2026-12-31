# Stage 2A 引き継ぎ

Issue #52 の作業ブランチは `codex/issue-52-ast-source-management`。基準は PR #53 マージコミット `fa3400beea86764958d575d552b5006896c12f0f`。

- [現状調査](current-state.md) は基準コミットの記録。起動 fixture がプロセス共通の `OnceLock` であることを追記した。
- [設計](spec.md) に Stage 0 レビューで確定した ID、スナップショット寿命、公開 API 方針、REPL の試行単位登録、パースエラー、CoreIR と特殊化の方針を反映した。
- [工程表](plan.md) に確定した実施順と回帰検証を反映した。

## Stage 1 の実装と検証

`src/source.rs` に `SourceId`、`SourceOrigin`、`SourceSnapshot`、`SourceMap`、`Span`、`SourceSpan`、`SourceIdExhausted` を導入した。engine は空のマップで初期化し、`source_map()` で共有参照を返す。起動 fixture は ID、出所、本文を保存し、復元時に元の ID と engine ローカルの `Rc<str>` を組み合わせる。既存のコンパイル入口と意味状態の rollback 経路は Stage 1 の範囲外。

| 追加テスト | 検証 |
| --- | --- |
| `registrations_distinguish_versions_duplicates_and_maps` | 出所・本文、別版、重複登録、別マップの ID と参照 |
| `concurrent_registrations_allocate_distinct_ids` | 複数スレッドの独立マップでの一意性 |
| `exhausts_ids_without_wrapping` | 最大値の発行と、その後の継続的な発行失敗 |
| `validates_utf8_ranges_and_empty_intervals` | 逆順、範囲外、UTF-8 境界、部分参照、空テキストと空範囲 |
| `removal_invalidates_only_the_removed_snapshot_in_this_map` | 選択的な削除、参照失効、ID の非再利用 |
| `fixture_restores_source_ids_across_threads_with_independent_maps` | engine 初期化、スレッド間の fixture 共有、ID と本文の復元、別マップへの削除の非波及 |

CI 相当の `cargo test -r --features test-fixtures --lib --test regression-suite --no-fail-fast -- --test-threads=8` はライブラリ 67 件、回帰スイート 395 件の計 462 件が成功。

## Stage 2A の実装と検証

[詳細設計](stage-2a.md) に登録入口、提出追跡、所有エラー、REPL の状態遷移を記録した。`run_source`、`run_mod_source`、`eval_source` は出所を受け取り、従来の文字列 API は `Api` で委譲する。AST 提出と推論 API も所有エラーを返す。独立した単独パーサーは従来の API を使用する。

`SubmissionSources` は登録に成功した ID を即時記録する。失敗時は意味状態の復元後に `SourceMap::take_selected` で該当スナップショットを `SubmissionError` に移す。エラー保持中も engine は使用できる。REPL は `UnrecognizedEof` でバッファと追跡を保持し、入力エラーと EOF では未評価の登録を破棄する。実起動で登録されたソースは既存 fixture が同じ ID で復元する。

| 追加・更新したテスト | 検証 |
| --- | --- |
| `transfer_moves_only_selected_snapshots_without_copying_text` | 個別移管、ID・出所・内容と Rc 実体の維持 |
| `errors_keep_only_their_sources_after_engine_reuse_and_drop` | root parse の ID、エラーの独立所有、engine 再利用・破棄、ID 非再利用、短命 eval |
| `api_keeps_successful_file_and_inline_input_once_without_inventing_ast_sources` | 成功時の保持、出所、重複防止、ホスト AST、再ロード |
| `external_sources_follow_the_outer_submission_through_discovery_errors` | 外部登録、再帰探索失敗、外部 parse 失敗、修正後の成功 |
| `compile_and_evaluation_errors_transfer_sources_after_rollback`、既存の特殊化 rollback テスト | 事前検証、型・特殊化・評価失敗後の状態と本文 |
| `boot_fixture_preserves_real_boot_source_ids_and_origins` | 実起動のファイルと builtin、fixture 復元、独立した登録 |
| REPL の継続・load・中断テスト | 試行 ID と提出番号、通常式とホスト式、失敗・EOF、中断、ファイルから REPL への出所遷移 |

指定の CI 相当コマンドはライブラリ 76 件、回帰スイート 395 件の計 471 件が成功。CLI のファイル入力・標準入力でも同じプログラムが `=> 21: Int` を返した。

## Stage 2B / 3A への引き継ぎ

登録済み ID を生成パーサーへ渡し、相対エラーと AST を位置付きにする。他 engine の AST の所属検証、失敗した ID が永続状態に残らないこと、必要な既存定義のソースを所有エラーに共有する方式は位置付きの工程で検証・設計する。着手は森さんの正式承認後。
