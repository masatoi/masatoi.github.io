# masatoi.github.io

[masatoi.github.io](https://masatoi.github.io/)のソースです。日々の技術的なメモなどを書いているブログで、Common Lispの話題が多めです。

[Jekyll](https://jekyllrb.com/)で生成し、GitHub Pagesで公開しています。

## 手元で確認する

`.ruby-version`に書かれたバージョンのRubyが必要です。

```bash
bundle install
bundle exec jekyll serve
```

起動したら http://localhost:4000 を開きます。`bundle exec`を付けないと、gemのバージョンの違いでエラーになることがあります。

## 記事を書く

次のコマンドで、`_posts/`に今日の日付のひな形ができます。`title`はファイル名にも使われるので、英語で指定し、あとからファイルの中の`title`を書き換えます。

```bash
bundle exec rake post title="my new post"
```

| 項目 | 内容 |
|---|---|
| `title` | 記事のタイトル |
| `description` | 検索結果やSNSで共有したときに出る説明文。空の場合は、本文の最初の段落が使われる |
| `tags` | タグ。例: `[lisp, emacs]` |

- トップページには、記事の冒頭の段落が新しい順に表示されます。
- 日付が未来の記事は公開されません。日時は日本時間で扱われます。
- 画像は`images/`に置きます。

## 公開する

プルリクエストを作るとビルドを確認し、`master`にマージすると自動で公開します。設定は`.github/workflows/`にあります。

## 主なファイル

| 場所 | 内容 |
|---|---|
| `_config.yml` | サイト全体の設定 |
| `_posts/`、`_drafts/` | 記事と下書き |
| `_includes/themes/twitter/` | ページの見た目 |
| `_plugins/post_summary.rb` | 記事の冒頭から説明文を作る処理 |

## ライセンス

テンプレートには[Jekyll-Bootstrap](https://github.com/plusjade/jekyll-bootstrap)を使っています。`LICENSE`はこのテンプレートのものです。
