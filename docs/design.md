# skuaka の設計

## 認証（OIDC）

- Authorization Code + PKCE（S256）+ nonce + state。ログイン途中の状態（state・code_verifier・nonce・戻り先）は DB の `login_state` に置き、
  15分・1回だけ使える（複数ノードのどこに戻ってきてもよい）。
- ID トークンは、トークンエンドポイントから受け取ったうえで **署名も検証する**（JWKS の RS256/384/512・ES256/384/512、HS256/384/512 はクライアントシークレット）。
  `alg=none` は拒否。鍵が見つからなければ JWKS を取り直す（IdP の鍵の入れ替え）。そのうえで `iss`・`aud`（複数なら `azp`）・`exp`・`nonce` を確かめる。
- セッションはランダムな値の Cookie（HttpOnly・SameSite=Lax・https なら Secure）。DB にはその SHA-256 だけを保存する。ID トークンそのものは
  保存せず、アプリの一覧（ランチャーの表示名・ロゴ）とアカウントの確かめに要る項目（`iss`・`aud`・`sub`・`sbirds_*`）だけを `session.sso_claims` に持つ。
- CSRF: GET 以外の API は `X-Skuaka` ヘッダーが必要（ほかのサイトのフォームからは付けられない）。
- ログインや連携の後の戻り先は `SafePath`（サーバーと画面で共通）で同じサイトのパスだけに絞る。`//`・`\`・タブや改行を含むものは `/` にする。
- 応答には `X-Content-Type-Options`・`X-Frame-Options: DENY`・`Referrer-Policy` と CSP を付ける（`SecurityHeaders`）。API とエラーの画面は
  何も読み込ませない CSP、画面の配信はスクリプトを自分のサイトと `index.html` の直書き（SHA-256 のハッシュ）だけに絞る CSP。https で公開
  しているときは HSTS も付ける。リクエストの本文は 2MB まで（`ApiRoutes.MaxBody`）。
- ログインしなくても使える入口（ログインの `/auth/…`、OAuth の `/oauth/authorize`・`/oauth/token`・`/oauth/revoke`、公開リンクの `/api/public/…`・`/ics/…`）は、IP ごとに1分あたりの回数を制限する
  （`RateLimit`。超えたら 429 と `Retry-After`）。利用者の IP は、`TRUSTED_PROXIES` のプロキシから来た要求だけ `X-Forwarded-For` を右から
  たどって決める（左側はクライアントが書けるので使わない）。IPv6 は /64 ごとにまとめる。数はノードごとのメモリで数える。
- 管理者（`app_user.is_admin`）はログインのときに IdP のグループで決めるので、管理の操作（会議室・備品の登録、利用者の管理）は画面のセッションからだけ受け付ける
  （`RouteSupport.admin`。期限のない API トークンで、管理者から外された後も操作できないように）。
- 利用者の無効化（`PUT /api/admin/users/{id}/disabled`。設定の画面の「利用者の管理」）: `app_user.disabled` を立て、セッション・API トークン（連携のトークンを含む）・
  プッシュ通知の端末を消し、その人が設定した通知先を止める。無効な人はログイン・共有の相手・公開リンク（持ち主が無効なら見せない）・リマインダーから外す。
  IdP（sruru）からの無効化の知らせ（SCIM など）は受けていないので、IdP で外した人はここで無効にする。しなくても、API トークンは持ち主が
  `API_TOKEN_LOGIN_DAYS`（既定 90 日）ログインしていなければ使えない。
- 開発用のログイン（`DEV_LOGIN`）は名前だけでだれにでもなれるので、`PUBLIC_URL` が localhost か、sweka のプレビュー（`DEPLOY_ENV=preview`）のときしか起動しない。
- ログインの失敗や外部サービスのエラーの詳細（検証に失敗した項目・中継先の URL など）はログにだけ出し、画面には出さない。
- ログアウトも、Cookie で送られたときは `X-Skuaka` ヘッダーが要る（ほかのサイトからログアウトさせない）。
- ログアウトは、IdP の `end_session_endpoint` があればそこへ（`client_id`・`post_logout_redirect_uri` 付き。`id_token_hint` は渡さない）。なければ skuaka のログイン画面へ。
- ユーザーは `sub` で識別し、ログインのたびに名前・メール・アイコンを IdP の値に合わせる。初めてのログインで自分のカレンダーを作る。
- 自分で保存したアイコンは `user_avatar` に画像のまま置き、IdP のアイコン（`avatar_url`）より優先する。画面で 256×256 にしてから送り、
  サーバーは先頭のバイトで PNG・JPEG・GIF・WebP だけを受け付ける（SVG はスクリプトを含められるので断る. 1MB まで）。
  表示する URL は `UserCols.avatar`（SQL）で決め、保存した画像は `/api/users/{id}/avatar?v={avatar_version}`。版を URL に付けるので、
  長くキャッシュしても変えればすぐ切り替わる。画像はログインした人だけが読める（`nosniff`・`default-src 'none'` 付き）。

## API トークンと MCP

- API トークンは `skuaka_` + 30バイトの乱数。DB（`api_token`）には SHA-256 と先頭の数文字（画面の表示用）だけを保存する。
  スコープは `read`（GET だけ）と `write`。有効期限は任意。最後に使った日時は1分に1回だけ書く。
- `Authorization: Bearer` の要求は CSRF の確認（`X-Skuaka`）をしない（ブラウザが自動では付けないため）。トークンが正しくなければ 401（`WWW-Authenticate: Bearer`）。
- トークンの作成・一覧・失効は Cookie のセッションからだけ（トークンでトークンを増やせないように）。
- 秘密の値（公開リンク・購読の URL・Webhook の URL と署名の鍵）は、参照のみのトークン・read の連携には返さない（読み書きできるトークンは、それらを作り直せるので返す）。
  - 購読の URL と stui の受信 Webhook の URL は伏せて返す（ホストと末尾の 4 文字. sbirds-lib の `SecretBox.maskUrl`）。伏せた形のまま保存されたら今の URL のまま。
  - Webhook の署名の鍵は、作ったとき・作り直したとき（`POST /api/hooks/{id}/secret`）の応答でだけ返す（一覧では `hasSecret` だけ）。
- DB に暗号化して持つ秘密の値（`APP_SECRET` の鍵. sbirds-lib の `SecretBox` の v2. 文脈は「表.列:id」. `Secrets`）:
  `calendar_hook.url_enc`・`secret_enc`、`calendar.public_token_enc`・`source_url_enc`、`integration_token.token_enc`。
  公開リンクの値は、引くためのハッシュ（`public_token_hash`. `SecretBox.hash`）も持つ。
  - 起動のときに裏で 1 回（sbirds-lib の `SecretRewrap.run`. 列の一覧は `SecretJobs`. `job_lock` で 1 ノードだけ）、平文の列（V13 より前のもの）を
    暗号化して移して平文の列を空にし（`SecretRewrap.Plain`. 公開リンクの値はハッシュも）、前の形式（v1）・前の鍵（`APP_SECRET_PREVIOUS`）の暗号文を今の鍵で書き直す。平文の列は、移し終えたことを確かめてから次の版で消す。
- MCP は `POST /mcp` の JSON-RPC（Streamable HTTP。応答は JSON で SSE は使わない。通知には 202）。認証は API トークンだけ。
  各ツールは同じトークンで REST API を内部から呼ぶので、権限・入力の確認は REST API と同じになる（MCP 専用の権限の確認を持たない）。
  参照のみのトークンには、変更するツールを `tools/list` に出さず、呼ばれても断る。
- MCP のツールは日時をトークンの持ち主のタイムゾーンで受け渡し、REST API の UTC の文字列に直す。`update_event` は今の予定に指定した項目だけを重ね、
  `version` を付けて送る（ほかの人の変更とぶつかれば 409 がそのまま返る）。

## 予定と繰り返し

- 時刻のある予定は `start_at`・`end_at`（timestamptz、終わりを含まない）、終日の予定は `start_date`・`end_date`（date、終わりの日を含む）。
- 繰り返しは iCalendar の RRULE の一部（FREQ・INTERVAL・BYDAY・BYMONTHDAY・BYMONTH・BYSETPOS・UNTIL・COUNT）を文字列で保存し、**表示のたびにサーバーで展開する**
  （RFC 5545 のとおり、期間（日・週・月・年）ごとに候補の日を作り、BYMONTH・BYMONTHDAY・BYDAY で広げるか絞り、最後に BYSETPOS で選ぶ. `Expand.periodDates`）
  （予定の `timezone` を基準にするので、夏時間をまたいでも現地の時刻を保つ）。除いた回は `exdates`（その回の元の開始）。
- 期間で探すため、最初の回の始まり `range_start` と最後の回の終わり `range_end`（終わりのない繰り返しは null）を保存時に計算する。
  展開は表示する期間の少し前の周期から始める（何年も続く毎日の予定でも、昔の回を数えない。回数の指定があるときだけは最初から数える）。
- 見える予定は「メンバーのカレンダーの予定」と「ゲストとして招待された予定」を union で先に絞ってから読む（それぞれ索引が使える）。
- 繰り返しの変更・削除:
  - この予定: 元の予定の `exdates` にその回を入れ、（変更なら）新しい1回だけの予定を作る
  - これ以降: 元の予定の繰り返しをその回の前日で終わらせ（UNTIL）、（変更なら）その回から始まる新しい予定を作る
  - すべて: 元の予定を変える。ある回を動かしたときは、繰り返しの最初の回を同じ日数だけずらす
- 楽観ロック: 「すべて」の変更は `version` が違えば 409。
- 「この予定」「これ以降」の回（`occurrence`）は、繰り返しの回として読めるものだけを読み直した形で使う（読めなければ 400。除ける回は1つの予定に1000まで）。
- 当たる日の無い繰り返し（2月30日など）は保存しない。展開は、当たる日の無い期間が3000続いたら打ち切る（`Expand.MaxEmptyPeriods`）。
  日付は1900〜2200年だけを扱う（`Span.inRange`）。
- 上限: カレンダーは1人100個（購読を含む. `CalendarStore.MaxOwned`）、購読は1人20件、1つのカレンダーの予定は50000件（取り込みを含む. `EventStore.MaxEventsPerCalendar`）。
  購読の「今すぐ読み直す」は、前に読んでから2分は断る（429）。

## リマインダー

- 30秒ごとに、次の通知の時刻（`event.reminder_at`）が来た予定と、保存し直してまだ計算していない予定（null）だけを索引で読み、
  (前回の確認, 今] に来た通知を送って、次の時刻を書く（次の回がなければ infinity。終わりのない繰り返しで400日先まで回がなければ、その時刻に探し直す）。
  保存・取り込みで予定が変わると `reminder_at` を null に戻す。書くときは `version` を確かめ、読んだ後に保存し直されていれば書かない。
- 複数ノードで動いても、`reminder_sent` に先に印を付けたノードだけが送る。

## 権限

- カレンダーの `calendar_member`: owner（所有者。共有・配信・削除）/ edit（予定の作成・変更・削除）/ view（閲覧）/
  team（チームに公開されたカレンダーを自分で加えた印。権限は `calendar.team_access` に従う）。
- チームへの公開 `calendar.team_access`: none / busy（予定あり・なしのみ）/ view（詳細）。team の行の実際の権限は
  `Member.role`（SQL の case 式）で求め、公開をやめた（none）カレンダーの team の行は何も見せない（行は残すので、また公開すれば戻る）。
- busy の予定は `VisibleEvent.of` で題名・説明・場所・色・通知・ゲストの人数を伏せ、詳細ではゲストと繰り返しの決まりも返さず、主催者はカレンダーの所有者にする（予定を入れた人を伏せる）。
  ゲストとして招待されていれば伏せない。題名などで探すときは busy のカレンダーを経路から外す（伏せた内容に当たらないように）。
- 予定が見えるのは、そのカレンダーのメンバーか、ゲスト（`event_attendee`）。ゲストは返事だけができる。
- 公開リンク（`calendar.public_token_hash`・`public_token_enc` と `public_access`）: 推測できない値を知っている人だけが、ログインせずに読める（所有者が作り直し・停止できる）。
  閲覧のページ `/p/{token}`（画面はログインしたときと同じ部品を閲覧だけで使う。`Store.guest`）と、`/api/public/{token}`・`/ics/{token}.ics`。
  予定は `VisibleEvent.of(row, Some(public_access), None, 0)` で、チームへの公開と同じく busy なら伏せる。ゲストの一覧と主催者は返さない。

## 会議室・備品の予約

- `resource`（kind: room / equipment、受付中か `active`）と、予定との結び付き `event_resource`（予定・会議室を消すと一緒に消える）。
  登録・変更・削除は管理者だけ（`app_user.is_admin`。OIDC のグループが `ADMIN_GROUPS` に入っているかで、ログインのたびに決め直す）。
- 予定の作成・変更・分割と同じトランザクションで `ResourceSql.book` を呼ぶ: 予約を書き、押さえたものの行を id の順に `for update` でロックしてから、
  ほかの予定の予約と重ならないかを確かめる。重なれば `BookingConflictError` で全体を戻し、409（SKUAKA-6005）と相手の予定・予約した人を返す。
  ロックするので、同じものを同時に押さえても後の方が断られる。終わりと始まりが同じなら重ならない。
- 重なりは繰り返しを回に展開して比べる（`Booking.firstOverlap`. 2つの回の列を同時にたどる）。確かめるのは昨日から、終わりのない繰り返しは730日先まで。
  全部が過ぎた予定は確かめない（過去の予定を直せなくならないように）。
- `resources` を省いた変更は押さえたものを今のまま保ち、日時が変われば確かめ直す。重なりが増えない変更（会議室の URL の書き足し・繰り返しを切る）は確かめない。
  受付を止めた（active でない）ものは新しく押さえられないが、押さえている予定はそのまま変えられる。
- 予約の一覧（`GET /api/resources/bookings`）は、見られない予定（busy を含む）の題名を「予約あり」に伏せ、予約した人だけを返す。

## 外部のカレンダーの取り込み

- iCalendar（RFC 5545）を `IcsParse`（core）で読む。Google カレンダー・Outlook・Apple のカレンダーが書き出すものを想定し、
  折り返し・エスケープ・TZID（IANA の名前と、Outlook の Windows の名前の主なもの）・浮動の時刻（利用者のタイムゾーンで読む）・終日（DTEND は含まない）・
  DURATION・RRULE（UNTIL は予定のタイムゾーンの日付に直す）・EXDATE・RECURRENCE-ID・STATUS:CANCELLED を扱う。
  繰り返しの一部の回の変更（RECURRENCE-ID）は、元の予定の `exdates` に入れ、別の予定（UID は「元の UID#その回のキー」）にする。
  skuaka で表せない RRULE の指定（BYYEARDAY・BYWEEKNO・BYHOUR など）は省いて近似し、件数を返す。VALARM（通知）・ATTENDEE（ゲスト）は取り込まない。
- 取り込んだ予定は `event.source_uid`（カレンダーごとに一意）に元の UID を持ち、取り込み直すと上書きする（変わった行だけ. 重ならない）。
- ファイルの取り込み（`POST /api/calendars/{id}/import`）: 予定を入れられるカレンダーに一度だけ写す。写した予定はふつうの予定として変更できる。
  本文の上限はほかの API（2MB）と分け、`IcsImport.MaxBytes`（10MB）にする。
- URL の購読（`calendar.source_url_enc`）: 読めたらカレンダーを作る。予定は読み取りだけ（`Member.eventRole` で所有者でも view にし、`CalendarRow.writable` で予定を入れさせない）。
  `CalendarImporter.loop` が5分ごとに `ICS_SYNC_MINUTES`（既定60分）より前に読んだ購読を `claimDue`（`for update skip locked`. 複数ノードでも二重に読まない）で取り、
  読み直して、元から消えた予定を消す。失敗の理由は `source_error` に残し、予定はそのまま（理由は所有者にだけ返す. 接続先の詳細はログにだけ出す）。
  1件ずつ失敗を受け止める（壊れた購読が、同じ回のほかの購読を止めない）。`IcsParse` は壊れた値（あふれる DURATION・範囲の外の日付）の予定を飛ばし、
  NUL などの制御文字を落とす。応答の ETag・Last-Modified を `source_etag` に覚え、次は条件付きで読む（304 なら読み直さない. 「今すぐ読み直す」は条件を付けない）。
  取り込みの書き込みは、まとめて1回のバッチにする。
- SSRF の対策: 購読の URL は http(s) だけで、ホスト名を解決して内部のアドレス（localhost・プライベート・リンクローカル（クラウドのメタデータ）・CGNAT・ユニークローカルなど）なら読みに行かない
  （sbirds-lib の `NetGuard`。つなぐときも確かめた IP にそのままつなぐ）。転送（3xx）は3回まで追い、転送先も同じく確かめる。大きさは10MB・60秒まで。
  `ICS_ALLOW_PRIVATE_URLS=true` は社内のネットワークだけを許し、loopback・リンクローカルは許さない。手元の URL は `ICS_ALLOW_INTERNAL` に書いたものだけ（開発用）。
- iCalendar の配信（`/ics/{token}.ics`）は、予定の数・最後の変更・カレンダーの名前と公開の範囲から ETag を作り、変わっていなければ 304 にする。

## 画面

- Scalactive（Vue 風の `.st` 単一ファイルコンポーネント）。画面の日時はブラウザのタイムゾーンで、API とは ISO 8601 の UTC の文字列でやり取りする。
- 表示中の期間の予定（展開済み）をまとめて読み、表示するカレンダーの絞り込みは画面で行う（すぐ切り替わる）。
- 日本の祝日は画面で計算する（祝日法。春分・秋分は近似式）。

## Web 会議（skaka）との連携

- 各ユーザーが設定の画面で連携する: `/api/integrations/skaka/connect` で state と PKCE の verifier を DB（`integration_state`. 10分・1回だけ）に置いて
  skaka の許可の画面へ。`/callback` で認可コードをトークン（`skaka_…`）に替え、`APP_SECRET` の鍵（AES-256-GCM）で暗号化して `integration_token` に保存する。
  連携をやめると skaka の `/oauth/revoke` も呼ぶ。
- 会議室は予定の API（`EventReq.withMeeting`）で作る（MCP の `create_event`・`update_event` も同じ）。予定を保存してから skaka の `POST /api/rooms` を呼び、
  場所に URL を足す（空なら URL だけ、あれば「{場所} / {URL}」. `Meeting`）。作れなくても予定は残し、理由を `EventDto.meetingError` で返す。
  場所に既に skaka の URL があれば作らない。
- 「すべて」の変更で題名・日時が変わったら、場所の URL のコードで `PUT /api/rooms/{code}/event` を呼ぶ（失敗しても保存は止めない）。
- skaka が 401 を返したらトークンの失効なので、保存したトークンを消して「連携が切れた」と扱う。
- 連携の開始・戻り・やめる・状態（`/api/integrations/{skaka|stui}/…`）は `LinkRoutes`、トークンの保存・交換・失効は sbirds-lib の `sbirds.links.LinkClient`（stui と同じ）。

## チャット（stui）との連携と、カレンダーの通知先

stui との連携は skaka と同じ形（`STUI_URL`・`STUI_CLIENT_ID`・`STUI_CLIENT_SECRET`、スコープ `read write`）。stui への投稿は sbirds-lib の `sbirds.links.StuiClient`
（stui の `POST /api/apps/notify`. 文書は stui の docs/integrations.md）。

- **DM**: 連携した人には、プッシュ通知と同じ時に、stui のボット「skuaka」から DM を送る（`EventNotifier`）。
  リマインダー（`reminderTargets` の人. 欠席の人を除く）と招待（新しく加えたゲスト）。個人の設定（`app_user.chat_reminders`・`chat_invites`. 既定は受け取る）で止められる。
  裏で送り、届かなくてもほかの通知は止めない（送り直さない）。stui が 401 を返したら連携を外す。
- **カレンダーの通知先**（`calendar_hook`. カレンダーの設定の「通知先」. 所有者と変更の権限がある人が設定する）:
  - 送り先を決めた人（`created_by`。作った人・最後に変えた人）と、stui の連携を使う人（`owner_id`）が、無効にされておらず、まだ所有者か変更の権限を持っているときだけ積み、送る
    （`HookStore.allowed`）。共有から外す・閲覧に下げると、その人の通知先は止まる（`enabled = false`。一覧に設定した人を出す）。積んだ後に外されたら、送らずに諦める
  - `stui`: 設定した人（`owner_id`）の連携で、その人が参加しているチャンネルに投稿する（保存のときに stui の `GET /api/channels` で参加を確かめる）。
    チャンネルを変えずにほかの人が名前などを変えても、投稿する人は変わらない。その人が連携をやめる・チャンネルを抜けると、送れずに諦める（理由を残す）
  - `stui_hook`: stui の受信 Webhook の URL（`…/hooks/{トークン}`）に `{"text", "username": "skuaka"}` を送る。URL は秘密の値なので API では伏せて返す。
    `STUI_URL` で始まる URL は `STUI_INTERNAL_URL` に替えて送る
  - `url`: 任意の URL に JSON を POST する（sbirds-lib の `sbirds.links.Webhook`）。ヘッダーは `X-Skuaka-Event`（できごと）・`X-Skuaka-Delivery`（送信の ID. 送り直しても同じ）・
    `X-Skuaka-Signature`（`sha256=` + 本文を `secret` で HMAC-SHA256 した16進）。https だけ（`WEBHOOK_ALLOW_HTTP` で http も）
  - 送り先は送るたびに確かめ、内部のアドレス（localhost・プライベートな IP・メタデータ）には `WEBHOOK_ALLOW_INTERNAL` に書いたもの（と stui のホスト）にしか送らない
- **できごと**（`events` で選ぶ）: `event.reminder`（予定に付けた通知の時刻. 通知の付いた時刻のある予定だけ）・`event.created`・`event.updated`・`event.deleted`
  （画面・REST API・MCP からの変更. 別のカレンダーへ移したら、元のカレンダーには削除として送る. iCalendar の取り込み・購読の読み直しでは送らない）。「テストを送る」は `ping`。
- **本文**（`HookPayload`）: `{type, calendar: {id, name}, actor?: {id, name}, event: {id, title, description, location, allDay, start, end, timezone, recurring,
  when（予定のタイムゾーンでの「12月4日（金） 10:00〜11:00」）, url}, minutes?（リマインダーの何分前）, scope?（繰り返しの予定の変更・削除の範囲 this|following|all）}`。
  stui にはこれを文にして送る。`url` は予定を開くリンク（`/?event={ID}&date={その回の日}`. 画面はその日を開いて詳細を出す. 削除したら `/?date=…`）
- **送信待ち**（`calendar_hook_delivery`）: 予定の保存の後に積み、10秒ごとに送る（複数ノードでも `SKIP LOCKED` で重ならない）。
  失敗したら30秒から倍々（最大1時間）で送り直し、8回で諦める。送っても無駄なもの（410・連携が切れた・チャンネルに投稿できない・内部のアドレス）は送り直さない。
  送り終えた記録は30日で消す。通知先ごとに最後の送信と最近の20件を画面で見られる。リマインダーは `reminder_sent` に先に印を付けたノードだけが積む
