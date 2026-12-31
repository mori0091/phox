# Stage 2A ソース登録と提出の寿命管理

Stage 0・1 を確定したコミットは `068904a4f109904bf4f8808195abbde2b26f1ad9`。本書は同コミットに対する調査と設計提案。合意済みの要件は [設計](spec.md)、工程の全体像は [工程表](plan.md) を参照。レビューで確定した方針と Stage 2A の実装を記録する。Stage 2B / 3A の API は設計案。

## 現行の境界

- [api.rs](../../../src/api.rs) の `run_mod` が parse し、`run_items → submit` と進む。 `submit` の module 分岐では、既存宣言との衝突検査、外部・インライン子の探索、入力 AST の複製、純粋性等の検証が `with_submission_state` より先に行われる。ホスト式も `prepare_host_entry` を先に行う。構文失敗や外部モジュール読み込み失敗では `SubmissionSnapshot` は作られない。
- `with_submission_state` の内側で、index、import、provider、名前解決、推論、制約解決、特殊化、lowering、評価が進む。エラー時には [SubmissionSnapshot](../../../src/api/submission_snapshot.rs) がモジュール、シンボル、推論状態、宣言、impl、starlet、候補、VM globals を復元する。探索表・import と特殊化キャッシュは `api.rs` の対応するスコープが復元する。宣言 ID の発行履歴等は既存の rollback 規則に従う。呼び出し元の `Vec<Item>` は成功時だけ書き戻される。
- `lower_items` は評価前に globals を追加する。`run_prepared` は VM のエラーを `Error::Message` として返すため、評価失敗も外側の rollback に到達する。[module_compilation.rs](../../../src/api/module_compilation.rs) の子モジュール実行は同じ外側の保護下にあり、子ごとに確定しない。[VM](../../../src/vm.rs) は評価ごとに一時状態を作り、globals は共有参照で受ける。標準出力・標準エラーへの既発行の書き込みは巻き戻らないが、そこに生きた SourceId は保持されない。起動時の root 作成や builtin の直接登録には別のスコープがある。
- [error.rs](../../../src/error.rs) の `Error` は所有型で、`Message` のほか式・パターン・スキームを保持する variant がある。通常の parse 失敗、外部モジュールの parse 失敗、VM エラーは入口ごとに文字列化される。[repl.rs](../../../src/repl.rs) は文字列化前の `ParseError::UnrecognizedEof` で継続する。Stage 2A で登録した ID をエラーの文脈に保持できるが、文法由来の位置は Stage 2B / 3A で接続する。

## 登録経路

表中の「提出」は、初回登録から評価結果の確定まで同じ登録追跡を使うことを表す。成功時は engine に保持し、失敗時は rollback 後も報告まで参照可能とする。Stage 2A では既存パーサーに登録本文を借用して渡し、呼び出し境界で ID を保持する。Stage 2B / 3A で同じ境界から grammar parameter に ID を渡す。

| 入口と Stage 1 時点の所有 | Stage 2A の出所・登録・寿命 | 位置付きへの接続 |
| --- | --- | --- |
| [CLI](../../../src/main.rs) がファイルを `String` に読んで `api::eval` を呼ぶ | CLI が `File(PathBuf)` を指定し、engine の提出入口へ本文を移す。読み取り失敗では未登録。 | root 項目の ID。 |
| CLI の `-` が標準入力を `String` に読む | CLI が `Stdin` を指定。同じ提出入口へ渡す。 | root 項目の ID。 |
| `eval → run → run_mod` の `&str` | API 境界で `Api` とし、共通入口で一度だけ登録。`eval` の短命 engine からも所有エラーを返せることが必要。 | root 項目の ID。 |
| REPL が行を積んだ `String` | REPL が `Repl { submission }` を決定。試行ごとにその時点の本文を登録し、追跡は提出確定まで持ち越す。 | 各試行に固有の ID。 |
| REPL の `run_source → parse_expression → run_host_expression` | コマンド部を除いた式を通常入力と同じ提出番号で登録。成功した parse をそのままホスト式経路へ渡す。 | 式の ID。合成ホスト入口は無位置を許す。 |
| REPL の `:load` が `String` を返す | コマンド結果をパスと本文の組にし、実際に読むファイルの出所を保持。初回試行は `File`。継続時の出所は後述。 | 読み取った本体の ID。 |
| [loader](../../../src/api/loader.rs) → [discover_children](../../../src/api/discovery.rs) | loader の `(PathBuf, String)` を外部本体の parse 境界で登録。再帰に同じ追跡を渡す。兄弟や孫で失敗しても、それ以前の当該提出の登録を回収する。 | 本体は別 ID、宣言は親の ID。 |
| インライン `mod` の本体を探索が複製 | 入力テキストの取得も追加登録もない。 | 親と同じ ID を保つ。 |
| `boot → new_core / new_root` | 破棄していた実パスを引き継ぐ。各 root の本文は同じ登録付き提出入口へ。起動自体が失敗した場合は結果を返す engine が存在しない。 | root と外部子の ID。 |
| [bootstrap](../../../src/api/bootstrap.rs) の `Builtin::signature → parse_type` | builtin ごとの静的文字列を `Builtin { name }` で登録。成功時は起動済み engine が保持。純粋な直接登録のプリミティブに本文はない。 | 型パーサーに署名の ID。 |
| 起動時の利用者 root の固定 `use` 文 | `Builtin { name: "user-root imports" }` 等で明示的に登録。子 module 用にコードで組み立てる `PathGlob` は無位置。 | 固定文の ID。 |
| `parse_items / parse / parse_expr / parse_type` | Stage 2A は既存公開関数を維持。入力を登録する処理から既存パーサーを呼ぶ。単独パースの最終 API は呼び出し元のマップと登録済み ID を借用する案。 | Stage 2B / 3A で位置付き API に置換し、生成文法を非公開にする。 |
| `run_items / infer_expr_scheme` のホスト AST | AST 自体からテキスト登録を推測しない。外部探索が起きれば同じ提出追跡に追加する。 | 位置付き AST の全 ID が受け入れ側で参照可能か確認してから状態変更する。 |
| テスト・[起動 fixture](../../../src/api/boot_fixture.rs) | テストの通常起動と共有 fixture の双方で同じ起動経路を使う。capture は本文と元の ID を保存し、restore は登録し直さない。パーサー移行テストは明示的にテストマップへ登録する。 | fixture の AST が元の ID を引けることを検証する。 |

同一入力の登録は入口で一度だけ行う。`eval`、`run`、`run_mod` の委譲では一番内側の登録付き入口だけが登録する。REPL から parse 済み AST を渡す際や、探索済み子を `run_prepared_items` に渡す際には登録し直さない。

## 提出追跡と終了処理

```rust
#[must_use]
struct SubmissionSources {
    registered: Vec<SourceId>,
}

impl SubmissionSources {
    fn register(
        &mut self, map: &mut SourceMap, origin: SourceOrigin, text: Rc<str>,
    ) -> Result<SourceId, SourceIdExhausted>;
    fn discard(self, map: &mut SourceMap);
    fn finish<T>(self, map: &mut SourceMap, result: Result<T, SubmissionErrorKind>)
        -> Result<T, SubmissionError>;
}

struct SubmissionError {
    kind: SubmissionErrorKind,
    sources: SourceMap,
}

enum SubmissionErrorKind {
    Register(SourceIdExhausted),
    Parse { source: SourceId, error: ParseError<usize, Token, LexicalError> },
    ModuleParse { source: SourceId, file: PathBuf, error: ParseError<usize, Token, LexicalError> },
    Compile(Error),
}
```

- 最初の登録前に上位境界で追跡を作る。登録メソッドは発行に成功した ID を即座に追加する。再帰探索には同じ追跡と `&mut SourceMap`（または両方を閉じ込めた登録・parse コールバック）を明示的に渡す。登録後は `SourceMap::get` の短い本文借用を parser に渡し、コンパイル前に借用を終える。
- 同期 API の内部処理を一つの `Result` に集約し、`?` で戻る先を終了処理の内側に限定する。成功では追跡を消費して登録を保持する。失敗では既存の `with_submission_state` が必要な復元を終えた後、エラー側に登録分を移す。未確定とキャンセルのある REPL では追跡をバッファと同じ状態に所有させる。意味情報の rollback は現行の位置のまま維持する。
- 移管には同じ ID と不変スナップショットを指定 ID だけ移せる crate 内メソッド（例 `SourceMap::take_selected(&mut self, ids: impl IntoIterator<Item = SourceId>) -> SourceMap`）を使う。ソース層は選択された項目の移動だけを担当し、提出の境界を知らない。ID の閾値やマップ全体の差分で削除対象を決めない。成功済みの位置や fixture の ID は追跡に追加しない。
- 同じ engine のコンパイルは `&mut self` を持つ同期処理で、現行経路からホストの再入はない。探索と子の評価はネストした独立提出として扱う必要がない。REPL の継続中にはコンパイル処理が走っておらず、複数の失敗結果の共存は終了済みエラーの所有で扱う。想定する回復経路は `Result` と REPL の状態遷移。パニック後の engine 再利用はこの設計の保証に含めない。
- 廃棄または移管の前提は、失敗した AST が caller に公開されず、永続 index、typed template、キャッシュ、globals に失敗分の ID が残らないこと。評価失敗も同じ条件を適用する。将来 rollback を経ず AST を公開する入口が見つかった場合、その入口で ID を解放できるのは参照を回収した後。起動失敗は未公開 engine を廃棄できるため、その場で既存表示を行う場合は報告まで本文を保持する。必要なら起動全体の登録を別途所有エラーに移す。現行の起動失敗時の終了動作は維持する。

## 公開エラーの所有と解放の比較

| 方式 | 所有、解放と負担 |
| --- | --- |
| engine 保持＋明示解放 | エラーには ID リストまたはチケット。報告後に同じ engine に解放を渡す。借用を持たず再利用できるが、解放忘れと engine の取り違えが起こり得る。短命 engine の `eval` には別の所有手段が要る。 |
| 借用 RAII ガード | エラーが engine またはマップを借り、Drop で削除する。可変借用中は次の提出ができず、複数エラーを保持しにくい。内部可変で迂回すると保持期間と排他の管理が複雑になる。 |
| 所有エラー（採用） | rollback 後に失敗分のエントリを engine から取り除き、同じ ID と本文の所有をエラーへ移す。報告中はエラー自身から参照し、報告後にスコープ終了または明示的な `drop(error)` で本文を解放する。engine 登録解除と本文の解放は異なる時点。借用なしで engine を再利用でき、複数エラーはそれぞれのスナップショットを所有する。意図してエラーを保持する間は本文も保持する。 |

採用した所有方式では `SubmissionError::source_map(&self) -> &SourceMap` と `kind()` を提供する。`Display` は従来の表示に委譲し、root parse、外部 parse、runtime の既存の接頭辞・ファイル名を維持する。Stage 2A の parse エラーは ID と相対エラーを所有し、Stage 2B / 3A で検証された `SourceSpan` を追加する。他段階の `Error` の中身と同値性はそのまま使う。

後段の診断が成功済み定義の位置も持つようになった場合、失敗分に加え、報告対象の既存 ID のスナップショットだけを `Rc` でエラー側へ共有する案とする。engine 側の既存エントリは保持し、公開 `eval` の engine が消えた後も同じ ID で参照可能にする。必要 ID の抽出は位置付きエラー導入時に設計する。Stage 2A のエラーは位置のない既存 compile error と parse 入口で判明した ID を扱う。rollback 後は、報告前に engine の登録を解除してよい。通常の Rust の所有権管理で診断に必要な本文を報告完了まで保持し、エラーが破棄されたときに解放する。

## REPL の状態遷移

| 状態・イベント | 処理 |
| --- | --- |
| 待機 → 提出開始 | 実際に parse を開始する入力に対して提出番号を一度割り当てる。表示コマンド、空の `:run`、ファイル読み込み失敗には登録を行わない。番号は REPL が保持し、ラップせず扱う。 |
| パース試行 | 通常はバッファ全体、`:run` は現行 `run_source` の切り出し結果を登録して一度だけ parse する。 |
| `UnrecognizedEof` | エラー報告や成功確定をせず、追跡・番号・バッファ・モードを保持し、継続プロンプトへ進む。行を追加した次の試行は別 ID。 |
| parse 成功 | 同じ追跡のまま AST を module または host 経路に渡す。評価成功で追跡を確定し、本文を残して通常プロンプトに戻る。 |
| parse・コンパイル・評価失敗確定 | 先に意味状態の復元を終える。ソースを所有するエラーを表示し、表示完了後にエラーを drop する。 |
| キャンセル・中断 | 入力読み取りエラーを観測したときは評価前の追跡を破棄してから従来どおり読み取りエラーで終了する。新規操作やシグナル処理は追加しない。 |
| EOF・終了 | 保留入力があれば未評価のまま解放し、現行どおり終了する。 |

`:load` の初回は本文全体をファイル由来として登録する。現行 REPL はファイル本文の `UnrecognizedEof` でも継続入力を受け付ける。続きの行を含む本文を単一ファイルの内容と誤認しないよう、後続試行を `Repl { submission }` とする。REPL 側の追跡では初回のファイル試行も同じ提出番号に属するが、`File(PathBuf)` 自体は提出番号を保持しない。初回のファイル試行と後続試行は一つの追跡で管理する。`:run` は継続中も式モードを維持し、受理済み AST を再パースしない。

## 公開 API と工程

Stage 2A の公開 API は以下。従来の成功型を再利用し、parse・評価の実装本体を共通化する。

```rust
type RunOutput = (vm::Term, TypeScheme);

impl PhoxEngine {
    pub fn run_source(&mut self, origin: SourceOrigin, text: Rc<str>)
        -> Result<RunOutput, SubmissionError>;
    pub fn run_mod_source(&mut self, module: &RefModule, origin: SourceOrigin, text: Rc<str>)
        -> Result<RunOutput, SubmissionError>;
    pub fn run_items(&mut self, module: &RefModule, items: &mut Vec<Item>)
        -> Result<RunOutput, SubmissionError>;
}

pub fn eval_source(origin: SourceOrigin, text: Rc<str>)
    -> Result<RunOutput, SubmissionError>;

// Stage 2B / 3A の入口案。呼び出し元が先に登録する。
pub fn parse_items(sources: &SourceMap, source: SourceId)
    -> Result<Vec<Item>, ParseSourceError>;
```

1. 上位追跡、選択的な移管・破棄と終了処理を追加する。snapshot の復元は既存のエラー経路に委ねる。
2. engine の文字列・AST 入力と探索の登録境界を接続する。旧 `run`、`run_mod`、`eval` は `Api` を指定して委譲する。これらの API は所有エラーを返す。コンパイラ内部の意味エラーは `Error` のまま、提出の公開境界で包む。`infer_expr_scheme` など AST から提出する API も同じ失敗の所有規則を使う。
3. CLI、起動、builtin、REPL の出所と所有テキストを接続する。fixture は実起動から取り込む。探索ユニットテストが直接呼ぶ入口は、明示マップ・追跡を渡すよう更新する。本文の二重登録を避けるテストと、結果確定時のマップ状態のテストを追加する。
4. Stage 2B / 3A で `parse_items`、`parse`、`parse_expr`、`parse_type` を登録済みマップと ID に対応させる。存在しない ID は parse 前に拒否する。単独パースで登録した本文の寿命はマップの所有者が管理し、engine 提出の失敗分として回収しない。生成文法の可視性を下げ、Lexer の相対エラー、grammar parameter、SourceSpan 付きエラーと AST を接続する。standalone resolver はマップ登録を行わず、受け取った AST の位置を伝播する。位置付き AST の受理検査は実行・推論の API 境界に置き、fixture 等の既存 ID は受け入れマップで解決する。`Parsed<T>` は導入しない。

Stage 2A 単独で、登録経路、本文・出所、成功保持、失敗分と既存分の分離、報告中の参照、ID 非再利用、REPL の状態遷移を検証できる。外部宣言と子ノードの位置が別 ID を指すこと、構文・字句エラーと正確な範囲の結合、異なる engine の AST の所属確認は Stage 2B / 3A 以降の検証。追跡と所有エラーは登録単位で動くため、位置変換に合わせた再設計は不要と見込む。

## 回帰テスト計画

| 工程 | ケースと観測点 |
| --- | --- |
| 2A 入力 | ファイル・標準入力・API、通常 REPL、`:run` と `:load`、外部探索、起動ルート・署名・固定 import の本文と出所を確認。入口の委譲とインラインで登録件数が増えず、別のロードで新 ID。 |
| 2A 失敗と所有 | root parse、外部 parse、途中の読み込み失敗、事前検証、型推論、特殊化で失敗させ、報告時には本文参照可能。移管後の engine と別エラーに影響せず、保持中に次の提出が可能。複数のエラーを逆順で drop し、既存の本文が残ること、新規登録が ID を再利用しないことを確認。 |
| 2A 評価 | 宣言と子モジュールの処理後にゼロ除算等の VM エラーを起こし、globals、宣言、import、テンプレート、キャッシュ、元 AST が失敗分を公開しないことを既存 rollback テストと合わせて検証。既に行った I/O の振る舞いも維持。 |
| 2A REPL | 継続試行の ID が別で提出番号が同じ。成功で全試行を保持。失敗・中断・EOF で未確定分だけ解放。通常入力、`:run`、`:load` の表示と継続動作を比較。 |
| 2A 起動 | 実起動のテキストと出所を確認。fixture 復元を複数回行い、同一 ID・本文と独立した新規登録を確認。 |
| 2B / 3A 以降 | 同じオフセットの別ソース、インラインと外部の親子位置、EOF・Unicode・字句エラーの範囲、他 engine AST の拒否・受理、失敗後の位置付き永続状態に廃棄 ID が残らないこと、所有エラーに既存定義の診断位置を共有できることを確認。 |

実装時の全回帰は `cargo test -r --features test-fixtures --lib --test regression-suite --no-fail-fast -- --test-threads=8` を使用する。実行結果は [引き継ぎ](handoff.md) を参照。

## Stage 2B / 3A への引き継ぎ

- 登録境界の ID を生成パーサーへ伝え、Lexer の相対エラーと SourceSpan 付き AST・診断に接続する。現段階の parse 失敗は構造化エラーとソース ID を保持する。
- 位置付き AST の所属検証、および rollback 後に失敗分の ID が永続状態に残らないことを確認する。診断が成功済み定義の位置を持つ場合に限り、必要なスナップショットの共有を設計する。
