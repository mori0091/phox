# Stage 1 引き継ぎ

Issue #52 の作業ブランチは `codex/issue-52-ast-source-management`。基準は PR #53 マージコミット `fa3400beea86764958d575d552b5006896c12f0f`。

- [現状調査](current-state.md) は基準コミットの記録。起動 fixture がプロセス共通の `OnceLock` であることを追記した。
- [設計](spec.md) に Stage 0 レビューで確定した ID、スナップショット寿命、公開 API 方針、REPL の試行単位登録、パースエラー、CoreIR と特殊化の方針を反映した。
- [工程表](plan.md) に確定した実施順と回帰検証を反映した。

## 実装と検証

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

## 次工程で決める事項

- Stage 2A は各登録入口、提出ごとの追跡、REPL のキャンセル、公開エラーの所有・解放の境界を設計する。既存 `SubmissionSnapshot` の外で、parse・探索エラーを含め、ソースの寿命を管理する。
- Stage 2B / 3A は位置付き LALRPOP と AST 位置を接続する。外から渡された AST の所属確認、エラー・EOF の構造化された伝播、公開パーサーの移行を具体化する。
- 後段の AST 型詳細と PR 分割は各着手前に決定する。Stage 2 の着手は森さんの正式承認後。
