# モジュール処理と名前解決

## 現行設計

Stage 0〜3 と Stage 4 の Step A〜E6e.5 は実施済み。E6f の最終検証と文書整理を完了し、全工程を完了した。唯一のコンパイル経路は独立した名前解決を使用する経路である。進捗は[計画](module-resolution-refactoring-plan.md)、検証結果と申し送りは[handoff](module-resolution-refactoring-handoff.md)を参照。

## 責務

- `mod` は inline／file-backed module を発見する。`use` は import、再公開、alias を表す。発見順とコンパイル・評価順は区別する。依存グラフによる並べ替えは行わない。
- `DeclarationIndex` は module、namespace、宣言 occurrence、canonical symbol、origin、trait member の owner を保持する。Starlet の同名 overload は別の宣言として識別する。
- `ImportIndex` は binding と解決済み provider、再公開経路、競合・未解決情報を保持する。名前解決は `ReferenceResolution` で lexical scope、namespace、import、owner を考慮して参照先または候補集合を決める。
- `run`、`run_mod`、`run_items` は共通の submission 処理を使用する。事前検査と discovery の後に索引を構築し、子 module は発見・索引構築済みの AST を使う。bootstrap の builtin は登録時に索引と型環境へ登録する。
- 型推論は解決済み候補の範囲で制約を解く。trait head は推論結果として保持する。実装適用時には候補を限定して照合・特殊化し、trait record は単一 impl の全 member から構築する。推論時の impl 選択結果を template に永続化する方式は撤回した。
- 特殊化キャッシュは Engine 単位で保持する。type、trait、impl、Starlet、module を含む submission では入口でクリアし、子も含め一時キャッシュを使用する。環境変更後の失敗ではクリアし、parse・事前検査の失敗では維持する。低レベル環境を直接変更する場合は事前に `clear_specialization_cache()` を呼ぶ。候補照合・制約検査はキャッシュヒットでも省略しない。
- 同一 module・namespace の競合する通常宣言と module 再定義は事前に拒否する。合法な Starlet overload、異なる namespace・trait owner、非競合 impl、lexical shadowing は許容する。trait head の各パラメータは member 型の集合に現れる必要があり、member 固有の多相型変数も許容する。ADT の phantom type は許容する。

## import の仕様と実装境界

同一 root 内の `use` の循環は許容する。索引は再公開経路を探索し、循環を記録しながら到達可能な provider を扱う。root module を跨ぐ `use` の循環は禁止する仕様とする。現行の循環検出は経路の循環を扱うが、root 境界を跨ぐ循環の禁止を専用に検証する処理は未実装である。block-local `use` は現在の仕様対象外とする。block 内宣言は名前解決時に拒否する。

## 検証と境界

`test-fixtures` は実 boot 結果から独立した Engine を復元する回帰テスト用機能で、製品の boot は変更しない。`performance-tools` は開発用測定バイナリを有効化する。測定は実 boot を使用する。

コンパイルはトランザクションではない。失敗後の索引残存と rollback、REPL reset、長時間セッションのキャッシュ上限、さらなる性能改善は独立した課題とする。公開 AST 入力はパーサー相当の不変条件を満たすことを前提とする。

## 設計の経緯

当初は旧 Resolver と新経路を併用して比較し、推論時の実装選択を保持する案も実装した。Stage 5・6 の目標は Stage 4 の E1〜E6 に統合した。E5a で選択結果の永続化を撤回し、E6c で旧経路を撤去した。E6e.5 で候補照合を維持する Engine 単位のキャッシュを導入した。旧方式の測定・調査記録は handoff と性能評価文書に残す。
