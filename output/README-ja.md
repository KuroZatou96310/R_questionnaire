# 環境構築マニュアル（Windows）

## 1. 事前準備

Docker Desktop をインストールし、起動します。初回のビルドにはインターネット接続が必要です。

## 2. ZIP ファイルの展開

questionnaire.zip を右クリックし、「すべて展開」を選択します。展開したフォルダーの中で Dockerfile が見えることを確認します。エクスプローラーのアドレスバーに powershell と入力し、Enter キーを押します。

## 3. 初回の起動

以下のコマンドを順番に実行します。1 行目の末尾のピリオドも入力してください。ビルドが正常に完了してから、2 行目を実行します。

```powershell
docker build -t shiny-server .
docker run -d --name questionnaire -p 3838:3838 -v questionnaire-data:/srv/shiny-server/data shiny-server
```

アンケートと回答は Docker のボリューム questionnaire-data に保存されます。このボリュームを削除すると保存内容も失われます。

## 4. 動作確認

ブラウザで http://localhost:3838/admin/ を開き、アンケート作成画面が表示されることを確認します。

- アンケート作成　http://localhost:3838/admin/
- アンケート回答　http://localhost:3838/answer/
- アンケート分析　http://localhost:3838/analytics/
- QRコード生成　http://localhost:3838/access/

localhost は起動したパソコン自身を指します。別の端末に回答用URLを配布する場合は、その端末から接続できるサーバーのアドレスを使用してください。

## 5. 停止と次回の起動

停止するときは以下を実行します。

```powershell
docker stop questionnaire
```

次回は Docker Desktop を起動してから、以下を実行します。

```powershell
docker start questionnaire
```

## 6. 起動できない場合

- Docker に接続できない場合は、Docker Desktop の起動が完了しているか確認します。
- コンテナ名が使用中の場合は、docker ps -a で既存のコンテナを確認します。前回作成した questionnaire が停止中の場合は、手順 5 で起動します。
- ポート 3838 が使用中の場合は、手順 3 の 2 行目で 3838:3838 を 3839:3838 に変更し、ブラウザでも http://localhost:3839/admin/ を開きます。
