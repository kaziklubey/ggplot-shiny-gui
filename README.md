# ggplot Shiny GUI

R/Shinyを使った、論文用Graphと複数パネルFigureの編集アプリです。SVG・PNG・PDF、および**編集可能なPowerPoint（PPTX）**への書き出しに対応します。

**Version: v4.40**（2026-12-18整理）  
**ベース:** `ggplot-shiny-gui-v4.30-graph-compare-candidate6`（v4.30 Undo/Recovery candidate5 の機能を含む）。このZIPは**GitHubへの手動アップロード用**で、GitHubへの公開・Windowsでの最終検証はまだ行っていません。

## Windowsで起動

1. Rをインストールし、`Rscript.exe` がPATH上か `%ProgramFiles%\R\R-*` にあることを確認する。
2. ソース一式を展開し、`ggplot-shiny-gui` 内の `run.bat` をダブルクリックする。
3. 初回は `req.txt` のRパッケージが不足していれば追加インストールされる。ネット接続とインストール権限が必要な場合がある。
4. 通常は `http://127.0.0.1:4006` で起動する。ポート変更は `GGPLOT_GUI_PORT`、起動時のGitHub更新確認を止める場合は `GGPLOT_GUI_SKIP_UPDATE_CHECK=1` を設定する。

コマンドラインでは、アプリのルートから `Rscript run.R .` を実行できます。

## 主な操作

**Graph：** 上部の「新規作成」「別Projectから取り込む」「複製」を使い、単一のGraph Editorで編集します。Plotの項目は「データ・フィルター・集計 → Mapping → グラフの構成 → グラフの見た目 → 横軸 → 縦軸 → 凡例 → タイトル」。注釈を描くこともできます。

**グラフを並べる（v4.40）：** Graph Previewの操作から、編集中の1枚と比較先**最大2枚**を並べられます。比較先をクリックすると編集対象が切り替わり、選択中の1枚に青枠が付きます。倍率は50～200%。比較表示を閉じても各Graphの編集内容は独立しており、**比較先・倍率はProjectには保存されません**。横幅が不足すると一時的に単体表示へ戻りますが、比較の選択は保持されます。

**Figure：** `Panel配置`でGraphを並べ、明示的にGraphを読み込みます。`Canvas / 間隔`でRow別列幅・特定Panel間の余白を調整し、`Figure調整`で凡例、文字サイズや注釈を調整できます。FigureのGraphは元Graphとは独立したスナップショットです。

**Undo/Redo（v4.40）：** Graphごと・Figureごとに最大**30手**。セッション内限定で、Projectを開き直しても履歴は持ち越しません。入力欄にフォーカス中のUndoは入力欄自身を優先します。

**Projectの保存：** `.ggplotpack` を開く・保存することができます。設定が未保存なら「保存先を記憶する」は既定でON、明示して保存したON/OFFは維持されます。**Projectファイルには実験データが含まれる可能性があります**。

**一時保存・復元（v4.40）：** `run.bat` / `run.R` からのローカル起動のみ。編集が落ち着いて約3秒後に、元Projectを上書きせずアプリ専用領域に復旧用下書きを作成します。ブラウザを閉じるだけなら下書きを保持し、確認して「Projectを閉じる」を実行すると該当作業の下書きを破棄します。保存完了が確認できた内容に対応する下書きのみ整理し、保存中の新たな編集や書き込み確認できないダウンロード時の下書きは残します。複数ウィンドウの下書きは別管理です。**クラッシュ直前の数秒間の編集は残らない場合があります**。

**書き出し（v4.40）：** 対応ブラウザでProjectの保存先を記憶した場合、Graph・Figure・Projectの色パレットの書き出しダイアログは同じフォルダから開始できます。画像の既定ファイル名に日時を付与します。未保存Project・非対応ブラウザでは通常のダウンロードに戻ります。編集可能PPTXには個体点の描画範囲外処理とFigure縮小時の座標調整が含まれます。

## フォルダ構成

| パス | 役割 |
| --- | --- |
| `R/`, `www/` | アプリ実装（GraphState、Figure、描画、ブラウザ処理） |
| `global.R`, `server.R`, `ui.R` | Shiny起動の入口 |
| `run.R`, `run.bat`, `check_update.ps1`, `req.txt` | ローカル起動・必要パッケージ・更新確認 |
| `tests/` | 静的・JavaScript・R回帰テスト（今後の改修用に保持） |
| `docs/ARCHITECTURE.md`, `docs/RELEASE_CHECKLIST.md` | 設計上の不変条件・公開前の確認項目 |
| `anovakun_489*.txt` | Statisticsの一部に必要なANOVA-kunリソース |

## テスト

Python 3とNode.jsがある場合、アプリルートで `python tests/run_static_checks.py` を実行できます。Rと必要パッケージがある環境では `Rscript tests/test_r_parse.R`、`Rscript tests/test_edit_history.R`、`Rscript tests/test_project_recovery_store.R` などの回帰テストを実行してください。**ブラウザ操作・Windows保存ダイアログ・PowerPoint実機表示の確認は別途必要です**（`docs/RELEASE_CHECKLIST.md`）。

## GitHubブラウザからアップロードする場合

ZIPを**展開してから**アプリ本体のファイルとフォルダをリポジトリへアップロードしてください。`ggplot-shiny-gui` フォルダが余分な1階層にならないように注意。Git操作向けの設定ファイル・開発候補の履歴・自動CIは、この簡易アップロード版から省いています。**`.ggplotpack`等の保存Project・研究データはアップロードしないでください**。ブラウザからのアップロードでは`.gitignore`による自動除外はありません。

**再配布について:** このパッケージにプロジェクトのライセンスは設定していません。特に同梱ANOVA-kunリソースは再配布条件を確認してから公開リポジトリへ登録してください。アプリの実行用コピーからは依存関係を考慮せず削除しないでください。

変更履歴は [`RELEASE_NOTES.md`](RELEASE_NOTES.md)、設計上の不変条件は [`docs/ARCHITECTURE.md`](docs/ARCHITECTURE.md) を参照。
