# Unreleased
- `post_single` sends `?collaborators` on carousels too, on the parent container; they were dropped for posts with more than one item. `create_carousel_container` takes `?collaborators`.
- `post_single ?media_info`, `post_thread ?media_info_per_post`, `post_story ?media_info` and `post_reel ?video_info` take `Social_media_info.t` declarations. A declared kind decides `image_url` vs `video_url` for single posts, every carousel child and Stories (a `Gif` is an image), skips the extension preflight, and a Reel declared as an image is refused before any request. URL-only, an extensionless URL is still posted as a video, so extensionless images now need a declaration rather than failing at the API. A list whose length differs from the URLs is an `Option_conflict` validation error before any request. `classify_media_url` reads the shared social-core extension table (AVI still `Unsupported`), with identical results. `validate_story` and `validate_video` stay URL-only checks. New optional arguments are source-compatible for direct calls, but code that ascribes the provider module to an exact signature, or passes these functions as first-class values of an exact type, must be updated.
- Add direct messages: `get_conversations_page_detailed` (`GET /{ig_user_id}/conversations?platform=instagram`, newest 20 messages per conversation inline) and `send_message_detailed` (`POST /{ig_user_id}/messages`, text up to `max_message_bytes` = 1000 bytes, refused without a request when empty or longer), on the account's API host. Add `Api.Manage_messages` (`instagram_business_manage_messages` / `instagram_manage_messages`) and `OAuth.Scopes.messaging`.
- Add the Instagram API with Unified Login (Facebook Login for Business). `Api.t` (`Instagram_login | Unified_login`) selects host (`graph.instagram.com` vs `graph.facebook.com`), app-secret env (`INSTAGRAM_APP_SECRET` vs `FACEBOOK_APP_SECRET`) and permission names (`instagram_business_*` vs `instagram_*`). New `Make_coordinated_for (Choice)` and `Make_credentials_only_for (Choice)`; `Make_coordinated` / `Make_credentials_only` stay the Instagram Login specialization, unchanged. Result types (`media_item`, insights records) move to the top level and are re-exported by every functor application, so applications share them. `refresh_token` is refused on Unified Login (system-user tokens do not expire).
- Add `Unified_oauth`: `authorize_url ~config_id`, code exchange on `graph.facebook.com/oauth/access_token`, `/me/assigned_instagram_accounts`, `client_business_id` and per-account profile reads, all with `appsecret_proof`.
- `Unified_oauth.get_assigned_accounts` follows `paging.next` (graph.facebook.com and the same edge only, re-signed with `appsecret_proof`, at most 20 pages), so a portfolio that shares more accounts than one page holds returns all of them.
- Add `Audio` and `search_audio` / `search_audio_for_account` (`GET /ig_audio`, an empty query returns trending audio), Unified Login only. `post_reel` and `create_video_container` take `?audio` (`Audio.configuration`, validated: numeric id, `audio_volume` 1-100, `video_volume` 0-100) and send `audio_configuration`. Audio on Instagram Login is refused without a request. A container refused with error 2207082 (silent video with audio attached) is retried once with `video_volume` 0.
- `CONFIG` inherits the social-core change: `encrypt` / `decrypt` are no longer required members (no SDK operation called them). Configurations that still define them keep compiling.


- Add `Posts.list_fields`: the fields parameter the user-media listing requests (every `Posts.post` field except `username`). `get_user_media_page`, `get_user_media_page_detailed` take `~fields` optionally and default to it; `get_user_media` already requested exactly this selection. Explicit `~fields` callers are unchanged.
- Add `OAuth.Scopes.insights` (`instagram_business_manage_insights`) and `OAuth.Scopes.comment_management` (`instagram_business_manage_comments`): per-operation scope requirements as scope strings, for comparing against a granted-scope string.

- Add the typed `thumbnail_url` (video poster frame) and `media_product_type` (`FEED`/`REELS`/`STORY`/`AD` surface) fields to `Posts.post`, so user-media listings no longer need raw-JSON re-parsing for callers that classify reels/stories or fall back to a video poster. Field additions are additive; existing readers and `raw` are unchanged.

- Add `reply_to_comment_detailed`, `get_comments_page_detailed`, `get_comment_replies_page_detailed` and `get_user_media_page_detailed`, preserving Graph error details for every HTTP error kind, numeric Retry-After and trace headers. A 2xx answer the operation cannot read (no created id, a page without readable `data`) is a `Malformed_response` keeping its status; a paging URL on another host or edge is a `Validation_failure` that sends no request. Retained diagnostics redact whole text carrying a secret (`redact_sensitive_diagnostics`). The legacy APIs retain their contracts; detailed and legacy share request construction and response parsing.
- Parse typed comments and posts with the new `social-core` `Social_json_reader` primitives instead of per-file copies. Reader leniency is unchanged (nonempty strings for comments, any string for post fields).

- Add `ensure_valid_token_with_outcome ~with_refresh_lock` reporting reused or renewed-and-persisted tokens through an explicit completion boundary. Existing APIs remain compatible; credential-only functors never write health.

# Changelog

- Add `Make_credentials_only` for coordinated credential operations without account-health callbacks. Legacy functors retain their behavior.

## Unreleased

- Add `COORDINATED_CONFIG` and `Make_coordinated` to serialize account refreshes through persistence, reload credentials under the lock, and avoid duplicate refreshes from overlapping callers. Existing functors remain compatible.

- Added token-based user post pages with caller-selected fields, checked Meta page URLs/cursors, typed common fields and complete raw JSON per item. Existing readers are unchanged.

All notable changes to this project will be documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.0.0/),
and this project adheres to [Semantic Versioning](https://semver.org/spec/v2.0.0.html).

## [0.0.1] - Unreleased

### Fixed

- Insights readers ignore fractional, non-finite, and out-of-range numeric counts rather than truncating them to misleading integers. Integral floats remain supported.

- Treat the documented Story code-10 "not enough viewers" insights response as unavailable data (empty metrics), while preserving actual permission errors. Report Instagram Business Login permissions for publishing, insights, profile counts, and comments.

### Fixed

- **The `Insights` parsers no longer fail a whole response over one empty value.** `parse_media_insights` skips an entry with neither `values[0].value` nor `total_value.value`, `parse_account_totals` skips an entry without an integer `total_value.value`, and `parse_follower_changes` skips a day without an integer `value`. Before, each of these made the read an `Internal_error`, so one metric or day without a figure cost the caller all the others. `Error` remains for a body that is not JSON or has no `data` array.

### Added

- **Typed insights (`Insights`, module `Instagram_standalone_v25_insights`)**:
  - `get_media_metrics ~post_id ~access_token ~media_product ?metrics` (+ `_for_account`): lifetime media insights per `media_product_type` (`Insights.Feed | Reels | Story`), defaults `Insights.default_media_metrics`. Asking for a metric the product does not support (`Insights.supported_media_metrics`) is a `Validation_error` before any request, because Meta fails the whole call.
  - `get_account_totals ~id ~access_token ~since ~until ?metrics` (+ `_for_account`): `metric_type=total_value&period=day`, defaults `views, reach, accounts_engaged, total_interactions, likes, comments, shares, saves, replies`. Account `views` is documented with `total_value` only.
  - `get_daily_follower_changes` (+ `_for_account`): the `follower_count` insight as `Insights.follower_change = {end_time; change}` per day.
  - `get_account_counts` (+ `_for_account`): absolute `Insights.account_counts = {followers_count; follows_count; media_count}` from the profile.
  The two follower numbers are typed apart so a daily change cannot be stored as the total. Sources: https://developers.facebook.com/docs/instagram-platform/reference/instagram-media/insights, https://developers.facebook.com/docs/instagram-platform/api-reference/instagram-user/insights, https://developers.facebook.com/documentation/instagram-platform/instagram-graph-api/reference/ig-user. **Verify live**: `follower_count` is no longer in Meta's IG User insights table (only a limitation mentions it); one `get_daily_follower_changes` call should confirm it still answers and whether a day's value is new followers or a net change. Also one `get_media_metrics` call per product (`views` and `total_interactions` are marked "in development").
- `get_media_insights ?media_product` (also on `get_media_insights_canonical` and `get_media_insights_for_account`): with `Story`, only `views, reach, shares` are requested (Meta rejects `saved`, `likes`, `comments` for stories). Without it the request is unchanged.
- **`OAuth.Make(Http).exchange_code_full`**: the code exchange keeping the whole answer, `OAuth.token_exchange = {credentials; user_id; permissions : string list option; expires_in}`. Reads both the documented `{"data":[{...}]}` shape and the flat one, with `permissions` as a comma-joined string or an array; `credentials.scope` carries the granted permissions. Replaces the `?on_response` side channel for recovering `permissions`. `exchange_code` is unchanged.
- **`OAuth.Make(Http).get_me ~access_token ?fields ?app_secret`**: token-based typed profile (`OAuth.profile`: `id`, `user_id`, `username`, `name`, `account_type`, `profile_picture_url`, `followers_count`, `follows_count`, `media_count`, `biography`, `website`), flat or data-wrapped answer. Defaults to the fields the Instagram Login guide documents (`OAuth.profile_fields`); `biography`/`website` must be requested explicitly. Pure parsers `OAuth.parse_token_exchange` / `OAuth.parse_profile`.
- **`OAuth.authorize_url ~client_id ~redirect_uri ~state ~scopes ?enable_fb_login ?force_reauth ?extra_params ()`**: the one documented Business Login builder (plain comma-separated `scope`). `enable_fb_login` and `force_reauth` are sent only when given. Host unchanged (`api.instagram.com`).
- **Deprecated**: `OAuth.get_authorization_url` and `Make.get_oauth_url` (both send the undocumented `params[scope]=[...]`); use `OAuth.authorize_url`. Both unchanged.
- **Typed media comments and replies with paging** (`Comments`, with `.mli`): `comment = { id; text; username; timestamp; hidden; parent_id; like_count; replies : comment Meta_graph_paging.page option }`. `get_comments_page ~media_id ~access_token ?replies_limit ?position ?limit` reads `GET /{media_id}/comments` with the `replies.limit(N){...}` expansion (default 50), so each comment carries the first page of its replies; `get_comment_replies_page ~comment_id` reads `GET /{comment_id}/replies` for the rest. `?limit` is clamped to 1..50 (Instagram's per-page maximum). `?position` takes `After`/`Before` cursors or a `paging.next` URL (top-level or `replies.paging.next`), followed only on `graph.instagram.com` and for the matching edge, with the echoed `access_token` dropped; the token is sent as a Bearer header with `appsecret_proof`.
- **Comment moderation**: `reply_to_comment ~comment_id ~access_token ~message` (`POST /{comment_id}/replies`, returns the new id; Instagram only threads replies under top-level comments), `set_comment_hidden ~comment_id ~access_token ~hidden` (`POST /{comment_id}` `hide`), `delete_comment` (`DELETE /{comment_id}`). `{"success": false}` is an `Api_error`.
- `_for_account` variants of the five calls above, on the stored (auto-refreshed) token.
- No comment-like call: Instagram's API documents no endpoint for liking a comment.
- **`Make_nonblocking (Config : NONBLOCKING_CONFIG)`**: the provider with
  container polling waiting through `Social_core.SLEEP`
  (`sleep : seconds:float -> (unit -> unit) -> (string -> unit) -> unit`),
  which a cooperative runtime implements without blocking. With Lwt:
  `let sleep = Social_lwt.Lwt_adapter.sleep`. A timer the runtime cannot
  schedule fails the post. `BASE_CONFIG` holds everything else `CONFIG`
  required.
- **`get_permalink ~media_id ~access_token`** and **`get_permalink_for_account ~account_id ~media_id`**: fetch an object's `permalink` by id (`GET /{id}?fields=permalink`, with `appsecret_proof` when an app secret is configured). The result is `string option api_result`: `Ok None` when Meta returns no permalink for an object that exists. The pure parser is exported as `parse_permalink_response`.

### Deprecated

- **`CONFIG.sleep : float -> (unit -> 'a) -> 'a` and `Make`.** The
  polymorphic return type can only be implemented by blocking the calling
  thread, which freezes an Lwt or Eio program for the whole backoff (up to
  13 s per poll). `Make` keeps working unchanged and now delegates to
  `Make_nonblocking`; migrate by replacing `sleep` and the functor name.

### Fixed

- The `follower_count` canonical series is `Follows`, not `Followers` (social-core `Analytics_normalization`): it is a per-day change, and normalizing it as the follower total let one day's change overwrite the total in consumers. `account_audience_insights.follower_count` is documented as such.
- **Graph errors are classified by the table shared with Facebook and
  Threads** (`Meta_graph_error`, see social-core). `parse_api_error` and
  `OAuth.parse_api_error` delegate to it. Behaviour changes, types unchanged:
  - **190 without a subcode is now `Auth_error Token_invalid`** (every 190
    used to be `Token_expired`). 463 and 467 stay `Token_expired`; 458 and 460
    are `Token_revoked`. Consumers that write account health through
    `Health_status.of_error` will record `token_revoked` instead of
    `token_expired` for a 190 that carries no expiry subcode.
  - 9 (publishing limit), 17, 341, 368 and 80000-80014 are `Rate_limited`
    (were `Api_error`). `Rate_limited.limit` is now `None`; it used to claim
    `Some 25`, a publishing quota that is not the limit Graph reported.
  - 3 and 201-298 are `Insufficient_permissions`.
  - 100 with subcode 33 is `Resource_not_found`; 506 is `Duplicate_content`.
  - An HTTP 429 is `Rate_limited` whatever the body.
  - `Api_error.request_id` now carries the body's `fbtrace_id`.
  - Media errors Instagram labels `OAuthException` (9004, 352, 36003, ...)
    stay `Api_error`; they are not token errors.
