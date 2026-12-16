# Unreleased
- **Fewer billed requests on retry and failure.** X bills per request, so the posting path now tells a consumer which failures a retry can fix and lets it keep what already went through:
  - **Breaking:** the media upload functions (`upload_media`, `upload_media_chunked`, `upload_media_with_mode`, `get_media_processing_status`, `wait_for_media_processing`, `ensure_media_processing_ready`) report a typed `Error_types.error` instead of a string. An HTTP answer goes through `parse_api_error` (a 4xx other than 429 is permanent, 429 is `Rate_limited`, 5xx a retryable `Api_error`), a file X refuses after processing is `Validation_error [Media_unsupported_format _]`, a processing poll that never finishes is `Network_error Timeout`, a transport failure `Network_error (Connection_failed _)`. `post_single` / `post_thread` pass these through: before, every one of them became `Connection_failed`, so a consumer retried a 400 "bad media" (re-downloading and re-uploading each time).
  - A media endpoint 401/403 is credential evidence (`Auth_error`) only when X says so in a JSON problem body. Without a JSON body (an HTML page from a proxy or edge block) it is `Internal_error`; a JSON 403 about the app's access tier or usage cap (`client-forbidden`, `usage-capped`, or a detail about tiers, limits or enrollment) is `Rate_limited` until `x-rate-limit-reset` (a day when absent). Neither says anything about the account's token.
  - A transport failure of POST /2/tweets (timeout, reset connection) is `Network_error (Outcome_unknown _)` (new in social-core): the HTTP client cannot say whether X received the request, so the tweet may exist and a retry could post it twice. `is_retryable` is false for it. A failure the HTTP client marks as never sent (`Social_transport_failure.Not_sent`: refused connect, failed name lookup; `Cohttp_client` in social-lwt marks these) stays a retryable `Connection_failed`.
  - The create's continuation fires exactly once. An exception raised downstream of it, which HTTP clients such as `Cohttp_client` hand back to the request's error continuation, is no longer reported as a second, `Outcome_unknown` outcome of a tweet that was created.
  - A 400 on POST /2/tweets whose problem body names the `media.media_ids` parameter, for a request that attached ids, is `Resource_not_found "media_ids ..."`: the ids expired (X keeps uploads about 24 hours) or are not this account's. A fresh upload fixes it.
  - Add `upload_media_from_url ~account_id ~url ?alt_text () on_result` (`string outcome`: the media id, `Partial_success` with `Alt_text_failed` when only the alt text failed). A caller can store the id and create the post later, for example on a retry, with `post_single_with_media_ids` / `post_thread_with_media_ids` instead of uploading again.
  - `post_thread` and `post_thread_with_media_ids` take `?reply_to_id`: the first tweet replies to it, so a thread that stopped can be resumed in place with the remaining texts. A media or validation failure mid-thread keeps the ids already posted (before, a validation failure dropped them).
  - **Breaking:** a thread that stopped after posting no longer reports `Enrichment_skipped` with the rendered error; its warnings end with the new typed `Thread_stopped { index; error }`. A consumer that read the stop from `Enrichment_skipped` must match `Thread_stopped`.
  - Chunked uploads send 4 MiB per APPEND (`media_upload_chunk_size_bytes`), not 1 MiB: a quarter of the requests per video.
  - Whitespace-only alt text no longer costs a POST /2/media/metadata request: alt text is trimmed and a blank one is not sent. `normalize_alt_text` is the rule, at the package top level (and on every instance), so a caller that stores alt text agrees with what is sent.
- `CONFIG` inherits the social-core change: `encrypt` / `decrypt` are no longer required members (no SDK operation called them). Configurations that still define them keep compiling.

- X's duplicate-content 403 now maps to `Duplicate_content`: POST /2/tweets answers a re-post of identical text with HTTP 403 and the problem+json body `{"title":"Forbidden","detail":"You are not allowed to create a Tweet with duplicate content.","type":"about:blank","status":403}` (the 403 shape documented at <https://docs.x.com/x-api/posts/creation-of-a-post>). Previously that answer fell through as a plain `Api_error 403`, which consumers reading the status as a permission statement would flag as an auth failure asking for a reconnect; it is the content that was refused, not the grant.


- Token-endpoint refresh failures keep their kind: `refresh_access_token_typed` reports a dead refresh grant (RFC 6749 `invalid_grant`, or Twitter's `invalid_request` "value passed for the token was invalid") as `Auth_error Token_invalid`, transport failures as `Network_error`, and every other rejection as `Auth_error (Refresh_failed _)` with the message `refresh_access_token` has always produced. `acquire_credentials`/`ensure_valid_token` now deliver these typed failures instead of wrapping every refresh error in `Refresh_failed`, so consumers can distinguish "reconnect this account" from a transient outage. The string `refresh_access_token` remains and renders the same rejection text (transport failures now render through `Error_types.error_to_string`). App-level codes (`invalid_client`, `unauthorized_client`) deliberately stay `Refresh_failed`: they are not evidence about the user's stored token. New pure helper `OAuth.dead_refresh_token_error ~status_code body`.

- `Twitter_char_counter` moved to social-core as `Social_text_counter` so the shared capability table can count text per platform; the old module name is a deprecated alias with the identical API.

- One shared read-retry policy for every remote media download (post, thread, quote, reply) through `social-core` `Social_http_retry.read_with_retry`, replacing four private copies that disagreed: transport failures are now retried on every path, permanent 4xx answers fail on the first response instead of being retried, and 429/5xx waits run exponential backoff (0.5 s doubling, 8 s per delay, 20 s total) honoring a 429's `Retry-After` up to 10 s. Failure messages keep the URL: `Failed to fetch media from <url> (status: <n>)` / `... : <transport error>`.

- Add `ensure_valid_token_with_outcome ~with_refresh_lock` reporting reused or renewed-and-persisted tokens through an explicit completion boundary. Existing APIs remain compatible; credential-only functors never write health.

# Changelog

- Add `Make_credentials_only` for coordinated credential operations without account-health callbacks. Legacy functors retain their behavior.

- Add `COORDINATED_CONFIG` and `Make_coordinated` for account credential renewal held under a caller-provided lock through durable persistence.

All notable changes to this project will be documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.0.0/),
and this project adheres to [Semantic Versioning](https://semver.org/spec/v2.0.0.html).

## [0.0.1] - Unreleased

- `User.error_of_response` accepts optional `now` for deterministic retry-delay calculation; existing calls continue using system time.

### Security

- PKCE verifiers came from `Stdlib.Random`, which is predictable. They now
  come from the OS CSPRNG via `Oauth_pkce` (still 64 characters).
  `generate_code_challenge` delegates to `Oauth_pkce.challenge_s256`.
- OAuth 1.0a nonces are drawn from `Secure_random` (still 64 hex characters).
  Linking the package no longer calls `Random.self_init` as a module-init side
  effect; programs that relied on that to seed their own `Random` must seed
  it themselves.

### Changed

- **Breaking (Config implementers):** `CONFIG` now requires
  `sleep : seconds:float -> (unit -> unit) -> (string -> unit) -> unit`
  (`Social_core.SLEEP`). The media-processing poll used to block the whole
  process with `Unix.select` while waiting `check_after_secs`; under Lwt or
  Eio that froze every other request. It now waits through `Config.sleep`.
  Lwt users: `let sleep = Social_lwt.Lwt_adapter.sleep`.

- Forbidden 403 responses now carry Twitter's verbatim `detail` text via
  the new `platform_message` field on `Insufficient_permissions`. See
  `social-core/CHANGES.md` for the breaking variant change.

### Added

- **Token-based `GET /2/users/me`, typed**: `OAuth.Make(Http).get_me ~access_token ?user_fields` (OAuth 2.0 user token) and `Oauth1a.Make(Http).get_me ~consumer_key ~consumer_secret ~token ~token_secret ?user_fields` (signed OAuth 1.0a), both returning `User.t` (`id`, `username`, `name`, `description`, `profile_image_url`, `location`, `url`, `created_at`, `protected`, `verified`, `verified_type`, `public_metrics`) from `api.x.com`. New module `Twitter_user` (re-exported as `Social_twitter_v2.User`) holds the type, parser (`tweet_count`, or `post_count`) and error mapping (401 `Token_invalid`, 403 `Insufficient_permissions ["tweet.read"; "users.read"]`, 429 `Rate_limited` with the `x-rate-limit-reset` delay). The account-bound `Make.get_me` (raw JSON) is unchanged.
#### Character Counting (`Char_counter` module)
- **`count`** - Count characters according to Twitter's rules (URLs=23, CJK/emoji=2)
- **`is_valid`** - Check if text fits within 280 character limit
- **`remaining`** - Get remaining characters available
- Reply mention handling (excluded from count when `is_reply=true`)
- Proper Unicode support for CJK characters and emojis

#### Tweet Operations
- **`post_single`** - Post single tweets with media support
- **`post_thread`** - Post threads with proper reply chaining
- **`delete_tweet`** - Delete tweets by ID
- **`get_tweet`** - Get tweet by ID with expansions and field selection
- **`search_tweets`** - Search recent tweets with pagination support
- **`get_user_timeline`** - Get user's tweets with pagination
- **`reply_to_tweet`** - Reply to tweets with media support
- **`quote_tweet`** - Quote tweets with media support
- **Expansions support** - All read endpoints support v2 expansions
- **Field selection** - Support for tweet_fields, user_fields, etc.

#### User Operations
- **`get_user_by_id`** - Get user information by ID
- **`get_user_by_username`** - Get user information by username
- **`get_me`** - Get authenticated user information
- **`follow_user`** - Follow users
- **`unfollow_user`** - Unfollow users
- **`block_user`** - Block users
- **`unblock_user`** - Unblock users

#### Analytics
- **`get_account_analytics`** - Account metrics via `/2/users/me` + `public_metrics`
- **`get_post_analytics`** - Post metrics via `/2/tweets/{id}` + `public_metrics`
- Added optional `metric_set` parameter for `get_post_analytics` and `get_post_analytics_canonical`:
  - `Public_metrics_only` (default, backward-compatible behavior)
  - `Expanded_metrics` (requests `non_public_metrics`, `organic_metrics`, `promoted_metrics`)
  - `Expanded_metrics_with_fallback` (automatically retries with public-only metrics when expanded metrics are forbidden/unavailable)
- Added typed parsing for expanded post metric objects (when present), including fields such as `url_link_clicks`, `user_profile_clicks`, and `video_view_count`
- Added canonical analytics conversion helpers for social-core metric normalization

#### Payload Parity
- Added optional tweet payload parity fields on write helpers:
  - `reply_settings`
  - `community_id`
- Wired parity fields through `post_single`, `reply_to_tweet`, and `quote_tweet`
- Added request-contract + parser tests for analytics and payload parity fields

#### Engagement Operations
- **`like_tweet`** - Like tweets
- **`unlike_tweet`** - Unlike tweets
- **`retweet`** - Retweet tweets
- **`unretweet`** - Remove retweets
- **`bookmark_tweet`** - Bookmark tweets
- **`remove_bookmark`** - Remove bookmarks

#### Media Upload
- **`upload_media`** - Simple media upload for images
- **`upload_media_chunked`** - Chunked upload for large videos (up to 512MB)
- **Alt text support** - Add accessibility descriptions to media
- **INIT/APPEND/FINALIZE workflow** - Proper 3-phase upload for large files

#### Authentication
- OAuth 2.0 with PKCE authentication
- Token refresh with 30-minute expiration buffer
- Credential management

#### Developer Experience
- **`parse_pagination_meta`** - Helper to extract pagination metadata
- **`parse_rate_limit_headers`** - Parse rate limit info from API responses
- **`rate_limit_info` type** - Structured rate limit information
- **`pagination_meta` type** - Structured pagination metadata
- **Pagination support** - next_token/pagination_token parameters on all list endpoints

#### Structured Error Handling
- Posting operations use `outcome` type with Success/Partial_success/Failure
- Non-posting operations use `api_result` type with Ok/Error
- Partial success for posts where media upload partially fails

#### Architecture
- CPS (Continuation Passing Style) implementation
- Runtime agnostic
- HTTP client agnostic
- Integrated with social-core
