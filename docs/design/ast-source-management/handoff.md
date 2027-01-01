# Stage 2B / 3A 引き継ぎ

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

## Stage 2B / 3A の確定

[詳細設計と位置一覧](stage-2b-3a.md) に、55フィールドの移行、パーサーの公開入口、Lexer の相対エラー、所有エラーの参照寿命を記録した。公開 AST では意味状態の変更前に位置を走査する。失敗後は既存の rollback を完了し、提出分をエラーに移管してから、エラーの AST が参照する成功済みソースだけを共有する。意味上の型、制約、名前、特殊化キーは引き続き位置と独立する。

`mod m {}` と空白・コメントだけのモジュール本体は拒否する。外部探索を意図したテスト入力は `mod m;` に変更した。非空のインライン本体と通常の式ブロックは従来の構文を維持する。

追加したパーサーテストは同じ本文の別 ID、未登録 ID、Logos の失敗範囲、全構造化エラーの位置、物理 EOF、二重注釈、空モジュールブロックを検証する。公開 AST のテストは import 別名の無効 ID と削除済み ID の拒否、無位置 AST と復元 ID の受理、Starlet の登録競合を使った所有エラーの Rc 共有を検証する。既存テストは位置付き API と ID の比較に移行し、特殊化失敗や名前解決失敗では rollback 後の永続位置も確認する。

指定の CI 相当コマンドはライブラリ83件、回帰スイート395件の計478件が成功、失敗0件。

## Stage 3B への引き継ぎ

CoreIR の `Pat` は当面 AST の位置を保持する。Stage 3B では CorePat へ変換し、後段の位置伝播と特殊化の定義元・利用元を整理する。VM 固有のデータ構造は位置を保持しない。

全体レビューは PASS、必須修正なし。森さんが実装と確定作業を正式承認した。

後続工程では、特殊化キャッシュ再利用時の使用側 SourceId が各呼び出し元スナップショットを指すことを直接テストする。低レベル登録 API を含む所属保証の適用範囲と、一時 SourceMap 由来の AST が永続状態に混入しないことも確認する。

フェーズ固有 AST への段階的な分離と、診断表示へのソース位置の活用は既定の後続工程に引き継ぐ。

## Stage 3B-0 の承認と Stage 3B-1 の検証

Stage 3B-0 はレビュー PASS、森さんの承認済み。Stage 3B-1 では位置伝播の回帰テスト2件を追加した。位置の欠落・誤伝播は確認されず、実装修正は不要だった。CI 相当テストは単体85件・回帰395件の計480件成功、失敗0件。Stage 3B-1 はレビュー PASS、必須修正なし。森さんが確定を承認した。[Stage 3B 詳細設計と検証結果](stage-3b.md)

## Stage 3B-2 の検証

特殊化キャッシュは正規化した本体と定義側の純粋性を保存する。使用側の位置と注釈は呼び出し元の式に残る。位置走査は保存本体を対象とし、既存の rollback と無効化を検証した。CI 相当テストは単体87件・回帰395件の計482件成功、失敗0件。Stage 3B-2 はレビュー PASS、必須修正なし。森さんが確定を承認した。キャッシュ格納経路は正規化済み payload を渡す。[Stage 3B 詳細設計と検証結果](stage-3b.md)

## Stage 3B-3 / 4 の検証

CorePat への変換は CoreIR lowering の境界で行う。CoreIR と VMIR の生成済みパターン表現は位置から独立し、Lit は runtime の共用型を使う。CI 相当テストは単体89件・回帰395件の計484件成功、失敗0件。Stage 3B-3 / 4 はレビュー PASS、必須修正なし。森さんが確定を承認した。[Stage 3B 詳細設計と検証結果](stage-3b.md)

## Stage 3B-5 の検証

低レベル登録と候補入力は、保存・利用するテンプレートのソース所属を事前検証する。Engine の impl / Starlet 環境への外部アクセスは読み取り専用。変更前に低レベル登録が別 SourceMap の位置を受理することを再現した。CI 相当テストは単体90件・回帰396件の計486件成功、失敗0件。Stage 3B-5 はレビュー PASS、必須修正なし。森さんが確定を承認した。[所属保証の経路と検証結果](stage-3b.md)

## Stage 3B-6 の統合検証

Stage 3B-0 から 3B-5 までは確定済み。統合監査と CI 相当の再実行を完了し、単体90件・回帰396件の計486件が成功した。Stage 3B-6 は最終レビュー PASS、必須修正なし、森さんの確定承認済み。Stage 3B 全体が完了した。Stage 4 はその確定と正式指示を受けて開始する。[受け入れ条件と所属監査](stage-3b.md#stage-3b-6-の統合監査)


## Issue #52 の終了と診断改善の引き継ぎ

Stage 3B までの実装で、登録済みソースと UTF-8 位置、提出単位の所有エラーと rollback、登録時の所属検証、定義由来の特殊化キャッシュ、位置から独立した CoreIR・VMIR を整備した。Stage 4-0 の評価と Stage 4-0a の調査を保存する。段階型分離の実装は今回見送る。[確定仕様](spec.md) · [AST 評価](stage-4.md) · [診断調査](diagnostic-survey.md)

次期開発は Issue #52 の PR が main にマージされた後、新規 Issue・別ブランチ・別 PR で進める。まず、ユーザーコードに起因するコンパイルエラーの位置、直接原因、有用な関連箇所を優先し、SourceMap・SourceSpan と既存の構造化情報を活用する。不必要な文字列化を取り除き、不足情報は発生点に近い伝達・保持から検討する。

検討対象は字句・構文の原因と期待トークン、名前解決・競合・import、型不一致・再帰型・制約の直接の発生元、overload の使用箇所と候補型・宣言位置、純粋性の禁止理由、特殊化の使用・定義箇所、合成構文と書かれた構文の関係、内部エラーとユーザー向けエラーの区別、CLI・REPL・公開 API の共有範囲。

完全な推論・単一化・制約履歴、全候補の試行理由、import・特殊化の全経路、自動修正、汎用の構文由来追跡、実行時の汎用ソースマッピングは必須要件から外す。詳細要求を合意した後に AST、名前解決、型推論、制約管理、エラー型の変更を評価する。現行維持と部分・全面分離はいずれも比較対象となる。

最終 CI 相当テストは単体90件・回帰396件、計486件成功、失敗0件。ローカル main との差分を確認し、ソース基盤と Stage 3B までの実装、関連テスト、設計記録に収まる。Stage 4-Final は最終レビュー PASS、必須修正なし、森さんの正式承認済み。
