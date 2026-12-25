# AGENTS.md

This file provides guidance to Generative AI (e.g., codex/claude) when working with code in this repository.

## プロジェクト概要

RAIL -- Replace Agent-string Internal Library レイルは, 以下の機能を提供しています:
1. tm に含まれる genjis.el 互換機能 (変数 mule-version の日本語化)
2. FLIM / SEMI のコードネームを 日本語化し, メッセージの User-Agent: フィールドに適用

## ファイル構成

- `rail.el`: 入口. 読み込むと `mule-version` を置き換え, SEMI の読み込み後に `rail-user-agent` を読み込む.
- `rail-common.el`: 置き換えの共通関数.
- `rail-vars.el`: 変数の定義 (`rail-version` もここ).
- `rail-user-agent.el`: FLIM / SEMI のコードネームの置き換え.
- `rail-table-{flim,semi,mule}.el`: コードネームの対応表. **生成物** (後述).
- `contrib/`: 対応表の元データ (`*_VERSION`, `ADD_*_VERSION`) と生成スクリプト (`rail-make-table.el`).
- `test/`: ERT のテスト (`rail-test.el`) と実行用のスクリプト.

## 文字コード

**各ファイルの coding cookie (1 行目の `-*- coding: ... -*-`) を必ず保つこと.**

- `rail-common.el` は `coding: iso-2022-7bit-ss2`.
  中身は ASCII とエスケープシーケンスで, 文字を `?.DN~` のような形で書いている.
- `rail-table-*.el` は `coding: ctext`.
- UTF-8 前提の編集ツールでエスケープシーケンスを含む行を書き換えると壊れる.
  そうした行は書き換えず, 必要なら Emacs で開いて編集するよう人に頼むこと.

## 生成物 (手で編集しない)

- `rail-table-{flim,semi,mule}.el`: `contrib/` の `*_VERSION` から `make` で生成される.
  対応表を直すときは `contrib/` の元データを直す. 生成物はコミットしない.
- `ChangeLog`: `make cl` で git log から生成される.
- `*.elc`, `.test-elpa/`: ビルドとテストで生成される (`.gitignore` 済み).

## 開発コマンド

### ビルドとリリース
```bash
# バイトコンパイル (対応表の生成も含む)
make

# リリースアーカイブ (tar.gz) の作成
make release

# 生成物のクリーンアップ
make distclean
```

### テスト
```bash
# ERT (Emacs Regression Testing) テストの実行
make test
```

### 実行前の注意

- `make`, `make test` は `test/test-helper.el` を読み込み,
  MELPA から semi を `.test-elpa/` にインストールする.
  初回はネットワークに接続するので, 実行する前に人に確認すること.
- 以下は頼まれた時だけ実行すること.
  - `make release`: リポジトリの外 (`../rail-VERSION.tar.gz`) に書き出す.
    `git archive HEAD` を使うので, コミットしていない変更は含まれない.
  - `make clean`, `make distclean`, `make maintainer-clean`: 生成物や `.test-elpa/` を削除する.

## バージョン

バージョンは次の 2 か所にある. 上げる時は両方を揃えること.

- `rail.el` の `;; Version:` ヘッダ
- `rail-vars.el` の `rail-version`

## Git 運用

### コミットメッセージ

- コミットメッセージに `Co-Authored-By:` などのトレーラーを**付けない**こと.
- 既存の履歴に合わせて英語で書く.
- メッセージは 1 行目に要約, 関連 Issue があれば末尾に `(Issue #NNN)` を付ける.
