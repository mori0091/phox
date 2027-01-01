# Stage 2B / 3A 登録済みパースと AST のソース位置

調査基準は Stage 2A コミット `a92f6ddb11c082806d7b19d9e3080e5ba8bb237d`。合意済み要件は [仕様](spec.md) と [Stage 2A](stage-2a.md) を参照。レビューで、読み取り専用 SourceMap と SourceId の文法引数、範囲不整合の内部エラー扱い、物理 EOF、公開提出境界での所属検証、所有エラーへの選択的共有、空のモジュールブロック廃止、CorePat の Stage 3B 送りを確定した。

## 合意済みの境界

呼び出し側が登録し、LALRPOP の grammar parameter に `SourceId` を渡す。文法アクションで `SourceSpan` を付与する。Lexer はソース相対のバイト位置を扱う。無位置は `None`、有効な空区間は `Some(SourceSpan)`。提出のソース所有と rollback は Stage 2A の方式を維持する。構造化された EOF で REPL の継続を判定する。言語、評価結果、診断表示を維持し、SyntaxId と Syntax Index は導入しない。

## 基準時点のパーサーと確定した接続

[文法](../../../src/grammar.lalrpop) は `grammar;`、外部 location は `usize`、外部エラーは `LexicalError`。[ビルド](../../../build.rs) が LALRPOP を生成し、[lib.rs](../../../src/lib.rs) が `grammar` モジュールを公開する。公開文法規則は Program、ItemList、Item、LocalItemList、LocalItem、Expr、Type。実行コードの生成パーサー呼び出しは [api.rs](../../../src/api.rs) の ItemList、Expr、Type の3箇所。 `parse` は項目リストの別名。REPL の `:run` と式型検査は式入口、builtin 署名は型入口、CLI・起動・外部探索・通常 REPL は項目入口へ進む。[SubmissionSources::parse](../../../src/api/submission_sources.rs) は登録後に短い本文借用を生成するが、現在のコールバックには本文だけが渡る。[外部探索](../../../src/api/discovery.rs) は root と別に登録し、失敗時には外部ファイル名を付加する。

実装は `grammar<'src>(source_id: SourceId, sources: &'src SourceMap);`。 `SourceMap` は読み取り専用。内部文法アクションで `at(sources, source_id, start, end)` を呼び、`Span::new` と `SourceMap::span` で順序・登録・上下限・UTF-8 の両端を検査する。`at` は構文入力から得た有効境界を前提とする内部補助で、失敗はバグとして扱う。任意 offset を扱う公開 API は既存の checked API を使う。生成文法は `lalrpop_mod!(pub(crate) grammar)` 相当とし、単独パース、提出、テストすべてを同じ登録済み入力の入口へ集約する。チェックの失敗経路を文法の明示的なユーザーエラーにする案は、防御を強める一方、全アクションの `=>?` 化とエラー表示の判断が必要になる。

```rust
fn at(sources: &SourceMap, id: SourceId, start: usize, end: usize) -> SourceSpan;
pub fn parse_items(sources: &SourceMap, source: SourceId)
    -> Result<Vec<Item>, ParseSourceError>;
pub fn parse(sources: &SourceMap, source: SourceId)
    -> Result<Program, ParseSourceError>;
pub fn parse_expr(sources: &SourceMap, source: SourceId)
    -> Result<Expr, ParseSourceError>;
pub fn parse_type(sources: &SourceMap, source: SourceId)
    -> Result<RawType, ParseSourceError>;
```

公開入口は先に `get(source)` で本文を一度取り出す。生成呼び出しは例として `ItemListParser::new().parse(source, sources, Lexer::new(snapshot.text()))`。本文と ID を別々に指定する公開経路を作らない。 `SubmissionSources::parse` のコールバックを `FnOnce(&SourceMap, SourceId) -> Result<T, ParseSourceError>` 相当にし、登録直後に ID を記録して呼ぶ。直前に登録した ID の欠落は内部不変条件違反。可変借用を登録後に終え、構文結果・エラーが値として戻った後だけ意味状態を更新する。文法に本文と map の二重検索を避ける検証専用の入力トークンを渡す案もあり得るが、初期案は既存 checked API の再利用を優先する。

## Lexer と構造化エラー

[Lexer](../../../src/syntax/lexer.rs) の `Lexer::next` は Logos の `SpannedIter` から成功時に `(start, Token, end)` を返す。`token?` の早期抜けで失敗の範囲が消える。[token.rs](../../../src/syntax/token.rs) の整数変換エラーと不正トークンは Logos 由来。重複型注釈は文法 Atom の `ParseError::User` で、Lexer が発行するエラーではない。現在は両者とも `LexicalError` に入り、後者だけが相対範囲を持つ。

```rust
struct LocatedLexError { kind: LexicalError, range: Span }
enum ParserActionError {
    Lex(LocatedLexError),
    DuplicateTypeAnnotation { range: Span },
}
type RelativeParseError = ParseError<usize, Token, ParserActionError>;

pub struct LocatedParseError {
    span: SourceSpan,
    cause: RelativeParseError,
}
pub enum ParseSourceError {
    UnknownSource(SourceId),
    Syntax(LocatedParseError),
}
```

Lexer が Logos の失敗の範囲を `LocatedLexError` に格納し、生成パーサーへ渡すアダプターが `ParserActionError::Lex` に変換する。重複型注釈は `annotation.span` の検証済み range から相対範囲を取り出してユーザーエラーにする。エラーと位置を別々に用意し、`Display` では既存の `InvalidToken`、`InvalidInteger(...)`、`DuplicateTypeAnnotation { span: (start, end) }` の表記を維持する。公開エラーから `source()`、`span()`、`is_unrecognized_eof()` と原因を参照できるようにする。REPL は EOF variant を判定し、外部探索は `ModuleParse` のパス接頭辞を従来どおり保持する。

| LALRPOP 0.22.2 の variant | 診断位置 |
| --- | --- |
| `InvalidToken { location }` | 長さの根拠がないので `location..location`。通常の Logos エラーはこの variant に入らず `User` に入る。 |
| `UnrecognizedEof { location, expected }` | 本文末尾 `len..len` を診断位置とする。ライブラリの `location` は末尾 trivia の直前になり得るので、元の表示と構造化エラーには元の location と expected を保持する。空入力の EOF は `0..0`。 |
| `UnrecognizedToken { token: (l, token, r), expected }` | トークン全体 `l..r`。期待トークン一覧を維持。 |
| `ExtraToken { token: (l, token, r) }` | 余分なトークン全体 `l..r`。 |
| `User { error }` | `Lex` は Logos の失敗範囲。 `DuplicateTypeAnnotation` は二つ目の注釈全体。 |

変換は登録済みマップとの境界で一度行う。現行の全エラー variant は位置を特定できるため `LocatedParseError` の範囲は必須。範囲検証の失敗は内部不変条件違反として扱う。マルチバイト文字の途中を丸めない。不正文字、整数変換失敗、閉じていない文字列やコメントは Logos が出した実際の失敗範囲を使用し、独自にトークンを伸長しない。空入力や trivia のみの入力で現在エラーになる文法を変更しない。生成器によって通常入口から到達しない variant は境界変換の単体テストで検証する。`SubmissionErrorKind::{Parse, ModuleParse}` は `LocatedParseError` を保持し、SourceId の重複フィールドを持たない。失敗版の本文はこれまでどおりエラー側のマップを参照する。

## 位置フィールドの全数調査

相対範囲の宣言は **56フィールド**。AST・関連構造が **55**（単一範囲52、任意範囲2、範囲ベクター1）、パースエラーが **1**。表の「対」は `(usize, usize)`、「位置」は `Option<SourceSpan>`。全55フィールドの型変更を 2B / 3A に含める。後段の行は現行のコピー・変換を成立させる機械変更。3B は伝播の意味と CoreIR の依存を扱う。表の利用欄には、位置を参照する処理と、位置を含む構造を保持・再構成する処理を記した。

| 宣言箇所とフィールド | 現型 → 移行型 | 生成元・意味 | 利用・伝播・無位置 |
| --- | --- | --- | --- |
| [ast.rs](../../../src/syntax/ast.rs) `NameOccurrence<T>.span` | 対 → 位置 | 名前のトークンまたは修飾名全体。演算子、式変数、構築子、パターン束縛、型名、配列 rest の名前。 | 語彙・型解決で payload を解決。CoreIR/VMIR は意味値を使う。 `new`、合成名、solver 合成参照は無位置。 |
| [item.rs](../../../src/syntax/ast/item.rs) `Item.span` | 対 → 位置 | 宣言、文、式の外側。区切りのセミコロンを除く。 | resolver と `repr/apply_subst/rename_var` の再構成で保持。末尾の暗黙 unit やホスト項目は無位置。 |
| [decl.rs](../../../src/syntax/ast/decl.rs) `ModuleDecl.name_span` | 対 → 位置 | `DeclMod` の名前 token。 | standalone の `ResolvedItemBody::Module` へコピー。通常コンパイルで子項目を採用しても親の位置。ホスト生成は無位置可。 |
| 同 `ModuleDecl.body_span` | `Option<(usize,usize)>` → 位置 | `ModBlock` の括弧込み全体。 | インライン探索で親と同じ ID。括弧を書かない外部宣言の本体フィールドは `None`。基準時点の空ブロック特例は廃止。外部実体の位置は別 ID。 |
| [path_glob.rs](../../../src/module/path_glob.rs) `PathGlobNode.span` | 対 → 位置 | prefix と枝全体。絶対形は先頭 `::` を含む。 | `flatten` は Path/alias を抽出し位置を落とす。clone で保持。暗黙 import の `new` は無位置。 |
| 同 `PathGlobLeaf::Elem.name_span` | 対 → 位置 | 葉の名前。 | 枝の終端計算と構造上の位置。暗黙モジュール import は無位置。 |
| 同 `PathGlobLeaf::Wildcard.span` | 対 → 位置 | `*` の token 範囲。 | 枝の終端計算。暗黙 prelude import は無位置。 |
| 同 `ImportAlias.name_span` | 対 → 位置 | `as` の後の名前。 | 枝の終端と AST 上の別名。ホスト生成は無位置可。 |
| [expr.rs](../../../src/syntax/ast/expr.rs) `Expr.span` | 対 → 位置 | 各式、括弧込み式、適用、糖衣の外側。 | lexical、型・制約、再構成、特殊化で伝播。部分適用や文字列内部、ホスト式など合成式は無位置。 |
| 同 `TypeAnnotation.span` | 対 → 位置 | `:` から型末尾。 | Atom の重複注釈エラー、Raw → Named の注釈、置換で保持。手構築注釈は無位置可。 |
| 同 `MatchArm.span` | 対 → 位置 | パターンから本体末尾。 | 解決・式再構成・特殊化で arm を作り直す際にコピー。合成 arm は無位置可。 |
| 同 `ExprField.span` | 対 → 位置 | レコードフィールド全体。 | 式再構成で保持。trait record の合成フィールドは無位置。 |
| 同 `ExprField.name_span` | 対 → 位置 | フィールド名のみ。 | 同フィールドの名前位置として保持。推論生成は無位置。 |
| 同 `FieldSelector.span` | 対 → 位置 | ドット後のフィールド名。 | clone・置換で保持し、lowering は名前を使用。ヘルパー生成は無位置。 |
| 同 `TupleSelector.span` | 対 → 位置 | ドット後の添字 token。 | clone・置換で保持し、lowering は添字を使用。ヘルパー生成は無位置。 |
| [pat.rs](../../../src/syntax/ast/pat.rs) `Pat.span` | 対 → 位置 | パターン全体、括弧込み。 | lexical が名前を変換、CoreIR がパターンを複製・投影。合成・ホスト構築は無位置。 |
| 同 `PatField.span` | 対 → 位置 | レコードパターンのフィールド全体。 | CoreIR のパターン投影とパターン複製で保持。合成フィールドは無位置可。 |
| 同 `PatField.name_span` | 対 → 位置 | フィールド名のみ。 | 投影・複製で保持。省略記法では束縛名の位置と一致できる。合成は無位置。 |
| 同 `PatRest.span` | 対 → 位置 | `tail..` または `..` 全体。 | lexical の束縛処理と投影・複製。合成 rest は無位置可。 |

| 宣言箇所とフィールド | 現型 → 移行型 | 生成元・意味 | 利用・伝播・無位置 |
| --- | --- | --- | --- |
| [raw.rs](../../../src/syntax/ast/decl/raw.rs) `RawTypeDef.name_span` | 対 → 位置 | `AdtName` の型名。 | `TypeDef.name_span` へコピー。手構築宣言は無位置可。 |
| 同 `RawTypeParam.span` | 対 → 位置 | `TypeParamDecl` の型変数。 | `TypeParam.span` へコピー。合成パラメータは無位置可。 |
| 同 `RawVariant.span` | 対 → 位置 | 構築子から最後の引数まで。 | `Variant.span` へコピー。型宣言の短縮記法で補う variant は無位置。 |
| 同 `RawVariant.name_span` | 対 → 位置 | 構築子 token。 | `Variant.name_span` へコピー。短縮記法で暗黙生成する構築子は無位置。 |
| 同 `RawType.span` | 対 → 位置 | 型全体・括弧・中間適用。 | variant 引数、trait head 引数、trait member の型範囲。型そのものへは移さない。手構築型は無位置。 |
| 同 `RawTypeField.span` | 対 → 位置 | レコード型フィールド全体。 | RawType の構文位置。解決後はラベルと意味型のみ。合成は無位置。 |
| 同 `RawTypeField.name_span` | 対 → 位置 | フィールド名 token。 | 同上。合成は無位置。 |
| 同 `RawTrait.name_span` | 対 → 位置 | trait 宣言名。 | `NamedTrait.name_span` へコピー。手構築は無位置可。 |
| 同 `RawTraitMember.span` | 対 → 位置 | trait メンバー全体、現行文法の終端を保持。 | `NamedTraitMember.span` へコピー。合成は無位置。 |
| 同 `RawTraitMember.name_span` | 対 → 位置 | メンバー名 token。 | `NamedTraitMember.name_span` へコピー。合成は無位置。 |
| 同 `RawImplMember.span` | 対 → 位置 | impl メンバー全体。 | 解決・推論で named/typed メンバーへ。合成は無位置。 |
| 同 `RawImplMember.name_span` | 対 → 位置 | メンバー名 token。 | named/typed メンバーで保持。合成は無位置。 |
| 同 `RawStarlet.name_span` | 対 → 位置 | `*let` の名前、手続き識別子も同じ。 | named/typed starlet へ。ホスト構築は無位置可。 |
| 同 `RawTraitHead.span` | 対 → 位置 | trait path から型引数末尾。 | `ResolvedTraitHead.span` へコピー。合成 head は無位置。 |
| 同 `RawTraitHead.name_span` | 対 → 位置 | trait path のみ。 | `ResolvedTraitHead.name_span` へコピー。合成 head は無位置。 |
| [type_def.rs](../../../src/syntax/ast/decl/resolved/type_def.rs) `TypeDef.name_span` | 対 → 位置 | RawTypeDef から。 | named 宣言と standalone 出力に保持。型登録は symbol/kind を使用。Raw が無位置なら無位置。 |
| 同 `TypeParam.span` | 対 → 位置 | RawTypeParam から。 | 型・trait 宣言で保持。意味変数は ID。Raw が無位置なら無位置。 |
| 同 `Variant.span` | 対 → 位置 | RawVariant 全体から。 | コンストラクターの登録・lowering は body を使用。Raw が無位置なら無位置。 |
| 同 `Variant.name_span` | 対 → 位置 | RawVariant の名前から。 | named 宣言で保持。Raw が無位置なら無位置。 |
| 同 `VariantArg.span` | 対 → 位置 | RawType の引数範囲から。 | `as_scheme` は `ty` だけ抽出。Raw が無位置なら無位置。 |
| [impl_def.rs](../../../src/syntax/ast/decl/resolved/impl_def.rs) `ResolvedTraitHead.span` | 対 → 位置 | RawTraitHead 全体から。 | `with_head`・置換で保持。意味キーは内部 `TraitHead`。合成・Raw の無位置を許容。 |
| 同 `ResolvedTraitHead.name_span` | 対 → 位置 | RawTraitHead の名前から。 | `with_head`・置換で保持。合成は無位置。 |
| 同 `ResolvedTraitHead.arg_spans` | `Vec<(usize,usize)>` → `Vec<Option<SourceSpan>>` | 各 RawType の範囲を引数順に転記。 | `with_head`・置換・一般化で保持。合成時は引数個数分の `None`。 |
| 同 `NamedImplMember.span` | 対 → 位置 | RawImplMember 全体から。 | typed への推論変換で保持。元が無位置なら無位置。 |
| 同 `NamedImplMember.name_span` | 対 → 位置 | RawImplMember の名前から。 | typed への推論変換で保持。元が無位置なら無位置。 |
| 同 `TypedImplMember.span` | 対 → 位置 | named から。 | impl テンプレート、型変換・特殊化の再構成。合成の `new` は無位置。 |
| 同 `TypedImplMember.name_span` | 対 → 位置 | named の名前から。 | 同上。合成は無位置。 |
| [starlet_def.rs](../../../src/syntax/ast/decl/resolved/starlet_def.rs) `NamedStarlet.name_span` | 対 → 位置 | RawStarlet の名前から。 | 推論で TypedStarlet に継承。元が無位置なら無位置。 |
| 同 `TypedStarlet.name_span` | 対 → 位置 | NamedStarlet から。 | generalize・置換・キャッシュで保持。元が無位置なら無位置。 |
| [types.rs](../../../src/reference_resolution/types.rs) `NamedTrait.name_span` | 対 → 位置 | RawTrait の名前から。 | standalone 出力。登録は意味名・メンバー型を使用。元が無位置なら無位置。 |
| 同 `NamedTraitMember.span` | 対 → 位置 | RawTraitMember 全体から。 | standalone の named trait が保持。元が無位置なら無位置。 |
| 同 `NamedTraitMember.name_span` | 対 → 位置 | RawTraitMember の名前から。 | 同上。元が無位置なら無位置。 |
| 同 `NamedTraitMember.ty_span` | 対 → 位置 | RawTraitMember.ty.span から。 | 意味型とは別に型ソースの範囲を保持。元が無位置なら無位置。 |
| [items.rs](../../../src/reference_resolution/items.rs) `ResolvedItem.span` | 対 → 位置 | Item 全体から。 | standalone の結果。入力が無位置なら無位置。 |
| 同 `ResolvedItemBody::Module.name_span` | 対 → 位置 | 親側の ModuleDecl の名前から。 | standalone の module 節。外部本体へ付け替えない。入力が無位置なら無位置。 |
| 同 `ResolvedItemBody::Module.body_span` | `Option<(usize,usize)>` → 位置 | ModuleDecl の括弧込み範囲から。 | 子探索結果を展開しても外部宣言では無位置。 |
| [token.rs](../../../src/syntax/token.rs) `LexicalError::DuplicateTypeAnnotation.span` | 対 → 相対 `Span` | 文法 Atom が二つ目の注釈の範囲を使用。 | `ParserActionError` に移し、公開境界で位置を検証。従来の表示を維持。 |

文法の `AdtName` の一時的な範囲タプル、`@L/@R`、LALRPOP の location はフィールド集計の外。Procedure は RawStarlet の名前、Proc/ProcCall の Expr と callee の名前、各 Pat、Block の既存位置を使う。 `Stmt`、`RawImpl`、`NamedImpl`、`TypedImpl`、`Lit` 自体には固有の範囲フィールドがない。Path と Symbol は意味名。宣言 index の occurrence や import binding の generation は構文探索上の識別で、バイト範囲とは独立。名前の意味比較や AST の範囲を読むテストを含め、型置換、resolver、CoreIR、VMIR のアクセスも移行対象の検査に含める。

## 位置付与規則

- 括弧は外側のノード範囲を拡張する。 `NameOccurrence` の token 範囲と別の注釈範囲は保持する。型注釈はコロンから型末尾。型の関数・適用は中間ノードにも既存範囲を付ける。
- 中置、パイプ、合成、単項は外側の式と書かれた演算子の token を保持する。二重適用の内側の合成 App、section の内部束縛・生成適用は現行の無位置を維持する。section の外側は区切り込み。書かれた通常の関数適用の各段は個別に位置を持つ。
- 名前や範囲を組み立てるためだけに子の `Option` を展開して加減算しない。`RawVariant` は引数を含む生成規則の右境界、import の葉は名前または alias が終わる構文境界を使う。絶対 import は `::` を含む根位置を再構築する。既存の trivia と区切り文字の含有規則を固定テストで確認する。
- 空の式ブロックは書かれた括弧の範囲を保持し、その中の暗黙 unit と合成 Item は `None`。末尾セミコロンの後に生成する unit も同様。`mod m {}` は構文エラー。空白やコメントだけの本体も拒否する。外部ロードには `mod m;` を使う。書かれた `()` は位置付き。現段階で暗黙ノードに架空の空区間を割り当てない。
- Unicode リテラルの外側は token 全体、埋め込んだ構築子・バイト配列等は無位置。レコードパターンの省略名から生成する束縛は、実際に書かれた名前の同じ位置を保持する。合成ホスト呼び出し、VM 用パターン、solver の代替式は無位置。ホストは位置なしのコンストラクターを引き続き使用できる。
- 共用 AST の全フィールドは任意位置とする。文法内の書かれたトークンや登録済みパースエラーの SourceId は生成時点で必須。独立した Raw AST ができるまで共用ノードの位置の必須化を延期する。

## 公開 AST の検証と所有

`run_items`（`infer_expr_scheme`、`infer_expr_type` の委譲先）の公開入力を、探索や状態変更の前に `validate_source_spans(sources: &SourceMap, items: &[Item]) -> Result<(), InvalidSourceSpan>` 相当で検査する。外部 AST を取るホスト入口を将来公開する場合は Expr に同じ規則を適用する。内部でポジションを検証済みのパーサー経路と、探索で生成した外部 AST は登録経路を信頼できる。standalone resolver は所有・投入を行わず位置をコピーする。結果を実行 API に渡す場合は実行側の所属検証を通す。

`SourceMap::slice(span)` で存在と UTF-8 範囲を確認し、`None` は許容する。同じ ID の fixture 復元を受理する。別マップにしかない ID は本文が同じでも拒否する。公開移送 API は設けない。 `PhoxEngine::register_source` で呼び出し元が新規登録し、`source_map()` と得た ID で単独パースしてから提出できる。

提出型とエラーの AST は共通走査で確認する。standalone resolver の出力専用フィールドは、入力から同じ SourceSpan が伝播することを対応テストで確認する。現行 [Validator](../../../src/api/validation.rs) はインライン本体を探索側に委ね、import は `flatten` で走査する。式の child visitor も部分範囲を網羅しない。これらをそのまま所属検証に使うと、子、import 別名、名前出現などを見落とす。提案は AST 入力専用の小さな読み取り専用再帰。Item、Decl、ExprBody、PatBody、RawTypeBody、PathGlob の variants を網羅し、位置を持つ struct の分解では新フィールドの追加をレビューで検出できるようにする。フィールド表をテストのチェックリストに使う。意味検証で拒否される named/typed 宣言と注釈は、意味状態の変更前に従来と同じ理由で拒否するか、受理可能な variant のみを明示する。拒否した AST をエラーに複製しない。

```rust
// SubmissionErrorKind::InvalidSourceSpan(SourceSpan)
```

エラーは不正な参照を値として報告できるが、その ID を解決できるとの保証は持たない。提出による登録がなければ所有マップは空。公開入力の AST は成功まで書き戻さず、失敗時に渡された位置を変更しない。

### 永続状態と既存ソースへの参照

| 構造 | 2B / 3A の監査、確認方法 |
| --- | --- |
| `DeclarationIndex` / `ImportIndex` | 現行の宣言・import レコードは位置を保持しない。論理パス、名前空間、出現番号と解決経路の比較を維持。失敗後に index/import の差分が公開されないことを既存テストで確認。 |
| 推論環境、impl、starlet | 意味 Type/制約・名前キーは位置を持たない。テンプレートの AST や head ラッパーは位置を持つ。rollback で復元されたテンプレート内の位置 ID がマップから引けること、失敗時のテンプレートが残らないことを検証。 |
| 特殊化キャッシュ | キーは宣言 ID、意味型、trait head。値は位置付き Expr になり得るので、cache restore 後に保持 ID を確認。宣言変更でのクリアと既存の同値性を維持。 |
| 探索結果、モジュール、呼び出し元 | 探索の一時表・子の状態復元、元 `run_items` 入力の不変性を確認。VM globals と VMIR/VM のデータに ID を追加しない。 |
| fixture | 実起動の AST を保持するテンプレートとソースマップを同じ fixture から復元し、同一 ID と本文の整合を確認。 |

構文エラーは失敗提出の登録分を移管する。コンパイルエラーでは、`NoMatchingOverload` の Expr、`UnsupportedLetRecPattern` の Pat、`ConflictStarlet` のテンプレートを同じ位置走査で調べる。失敗分を移管した後、エラーが参照する既存 ID だけを移管先に `Rc` 共有する。エラーのマップがその ID を持つ場合は再挿入しない。engine 側の成功済みエントリは保持する。不正参照を報告する `InvalidSourceSpan` と `UnknownSource` は位置解決の保証の対象外。

## Stage 3B との境界と実装順

1. Lexer の相対エラー、登録済みパーサー入口、位置付きエラー変換を接続する。`validation::procedure_name` の短い字句チェックでは従来どおり token と終端だけを使う。
2. grammar parameter と位置を同時に接続し、55フィールドと全構築点を移行する。解決済み型、`repr/apply_subst/rename_var`、推論・solver・特殊化の構造再構成は既存伝播のまま型を整合させる。`(0,0)` は合成条件に沿って `None` に変える。範囲の意味を変更する機械的な一括置換を避ける。パーサーと共用 AST の変更は同じコンパイル可能な区切りにまとめる。
3. 利用側とテストを登録済みパースへ統一し、公開生成パーサーと旧単独入口を整理する。parse してから同じ engine に投入するテストは、エンジンの登録入口やテスト専用の明示登録を利用する。外部マップだけでパースした AST をそのまま投入する従来型のテストヘルパーは使わない。AST 入力検証と所有エラーの確認を加える。
4. 3B で後段の意味的な位置伝播、特殊化の定義元と利用元の確認、`CorePat` の導入を行う。[CoreIR](../../../src/coreir.rs) の Lam/Match/Let は現在 `Pat` を持ち、グローバルパターン投影と手続き lowering も `Pat` を組み立てる。2B / 3A ではこの枝に限り SourceSpan が値として残る。VMIR の `lower_pat` は Symbol、ラベル、rest を読み、位置を VM 固有 Pat に持ち込まない。3B で AST → CorePat → VM Pat に変え、束縛順とパターン投影を保持する。CoreIR の既存位置検証は入力 AST 側へ移し、CoreIR/VMIR は意味をテストする。
5. 位置必須化、構文型の分離、診断向けの新規由来フィールドは各後続工程の判断とする。

AST の derive された Eq/Hash は従来から範囲込みの構造比較。SourceId を含むと同じ字面の別登録も異なる構文値になり得る。既存テストの意図が構文位置比較か意味比較かを確認し、必要に応じて payload や評価結果を比較する。`Type`、`TraitHead`、`Constraint`、`TypeConstraint`、`Symbol`、`DeclarationId` と特殊化キーに位置を入れない。型・trait の選択は `VariantArg.ty`、`ResolvedTraitHead.head` 等の意味値を使用する。レコード型のフィールド位置や import の範囲を名前解決キーに持ち込まない。

## テスト計画

| 工程 | 追加・更新する回帰 |
| --- | --- |
| 2B / 3A | 同一 offset の別 ID、Unicode の slice と両端、正当な空区間と無位置、本文の異なる任意 ID を渡せない API、未登録 ID の拒否。 |
| 2B / 3A | Logos の無効文字、整数エラー、不完全 token、二重注釈、全 LALRPOP variant、trivia 後の EOF と空入力。位置と元の表示の両方を検証。 |
| 2B / 3A | 通常 REPL・`:run`・`:load` の構造化 EOF と試行 ID、成功保持とエラーへの移管。エラーの複数保持・engine drop 後の slice。 |
| 2B / 3A | `mod m;` の外部探索、`mod m {}` と空白・コメントのみの本体の拒否、式ブロック `{}` の受理、外部宣言と子本体の別 ID、非空インラインの同一 ID、外部構文エラーとファイル名。範囲表に沿って演算子、括弧、注釈、構造内部の範囲と暗黙ノードを検証。 |
| 2B / 3A | 外部 AST 検証。子 module、import alias、型名、rest、フィールド selector などの深い位置だけを別マップのものにして拒否を確認。無位置と fixture の共有 ID は受理。削除済み ID、意味状態変更前の検証を確認。 |
| 2B / 3A | parse、探索、型付け、特殊化、評価 failure 後に元 AST と永続状態を検査し、失敗 ID が残らずエラーからのみ引けること。実起動と fixture の位置付きテンプレートを比較。 |
| 2B / 3A と 3B | 同じ型、制約、名前解決、キャッシュのキー、型推論・trait 選択・評価結果。2B / 3A は既存テストの移行と基本回帰、3B は別ソースの特殊化キャッシュ再利用・定義と利用の位置、CorePat 投影と VM 非依存を検証。 |

実装時は `cargo test -r --features test-fixtures --lib --test regression-suite --no-fail-fast -- --test-threads=8` を実行する。Stage 2B / 3A の実行結果は [引き継ぎ](handoff.md) に記録する。

## 承認された言語仕様変更

空のインライン宣言 `mod m {}` を廃止する。重複モジュール検証では、従来の空ブロックを外部宣言と解釈していたテスト入力を `mod m;` に置換した。外部モジュールを評価するテストも外部宣言に変更し、旧構文の拒否を独立した回帰で検証する。通常の空の式ブロックは従来どおり。

全体レビューは PASS、必須修正なし。森さんが Stage 2B / 3A の実装と確定作業を正式承認した。後続の確認事項は [引き継ぎ](handoff.md) を参照。
