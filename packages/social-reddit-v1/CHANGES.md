# Unreleased
- `post_single ?media_info`, `post_to_subreddits ?media_info`, `submit_gallery_post ?media_info` and `submit_video_post ?video_info ?thumbnail_info` take `Social_media_info.t` declarations. A declared kind chooses the image post or the native video upload with no URL guessing. For a declared item the upload lease's `filepath` is the declared filename (else `video`, `poster` or `image` plus the extension of its MIME type, none for a type the table does not know) and `mimetype` the declared MIME type (else a download type that fits the kind, else `video/mp4` / `image/jpeg` / `image/gif`): a signed URL's signature segment never becomes the file name. A declared item whose download is the other media family or not media at all (an HTML or JSON error page) is refused as a validation error (an optional poster is skipped instead). A poster declared as a video is dropped; a video declared in a gallery, a `video_info` declared as an image, and a list whose length differs from the URLs are validation errors before any request. URL-only behaviour is unchanged; `is_likely_video_url` / `is_likely_image_url` read the shared social-core extension table, which looks at the last path segment only (a host-only URL such as `https://cdn.mp4` no longer counts as a video). New optional arguments are source-compatible for direct calls, but code that ascribes the provider module to an exact signature, or passes these functions as first-class values of an exact type, must be updated.
- `CONFIG` inherits the social-core change: `encrypt` / `decrypt` are no longer required members (no SDK operation called them). Configurations that still define them keep compiling.


- Add `ensure_valid_token_with_outcome ~with_refresh_lock` reporting reused or renewed-and-persisted tokens through an explicit completion boundary. Existing APIs remain compatible; credential-only functors never write health.

# Changelog

- Add `Make_credentials_only` for coordinated credential operations without account-health callbacks. Legacy functors retain their behavior.

- Add `COORDINATED_CONFIG` and `Make_coordinated` for account refresh locks held through persistence, with credential reload under the lock. Existing functors remain compatible.

## Unreleased

- Added token-only moderated subreddit pages, flair templates and subreddit details (`get_moderated_subreddits_with_token`, `get_subreddit_flairs_with_token`, `get_subreddit_about_with_token`). Typed results preserve optional fields and raw JSON; requests use the configured per-app User-Agent. Existing account readers are unchanged.

## 0.1.0 (Unreleased)

- Identity-read 403 permission errors now retain Reddit’s message for callers.

Initial release of the Reddit API v1 client.

### Added

- **`OAuth.Make(Http).get_me ?user_agent ~access_token`**: token-based `GET /api/v1/me` returning `user_info Error_types.api_result` with typed failures (401 `Token_invalid`, 403 `Insufficient_permissions ["identity"]`, 429 `Rate_limited` with `x-ratelimit-reset`, otherwise `Api_error` with the body). `get_user_info` (string errors) is unchanged. Pure `OAuth.parse_me` / `OAuth.me_error`.

### Changed

- The `User-Agent` is configurable. Reddit requires a per-app agent
  (`<platform>:<app ID>:<version> (by /u/<username>)`) and throttles generic
  ones; the SDK hard-coded its own. `Make` now reads `REDDIT_USER_AGENT` via
  `Config.get_env` per request (falling back to the new top-level
  `default_user_agent`), and `OAuth.Make.exchange_code` / `refresh_token` /
  `get_user_info` / `revoke_token` take `?user_agent`. The token-endpoint and
  revoke calls (`OAuth.Make`, `Make.exchange_code`, automatic refresh) sent
  no `User-Agent` at all before; they now send one. Additive: existing calls
  compile and behave as before apart from the added header.
- `SUBREDDIT_NOTALLOWED`/`SUBREDDIT_NOEXIST` and bare 403 responses now
  carry Reddit's verbatim `message`/`error` text via the new
  `platform_message` field on `Insufficient_permissions`. See
  `social-core/CHANGES.md` for the breaking variant change.

### Features

- **OAuth 2.0 authentication**
  - Authorization URL generation with scopes
  - Token exchange with Basic Auth
  - Token refresh for long-lived access
  - Token revocation

- **Post submission**
  - Self-posts (text with title and body)
  - Link posts (title with URL)
  - Image posts (title with image URL)
  - Crossposting between subreddits
  - Flair support (get available flairs, set on posts)
  - NSFW and spoiler flags

- **Subreddit management**
  - List moderated subreddits
  - Get subreddit flairs
  - Check flair requirements

- **Post management**
  - Delete posts

- **Validation**
  - Title length validation (max 300 chars)
  - Body length validation (max 40,000 chars)
  - Media size validation
  - URL validation

- **Error handling**
  - Rate limit detection with retry-after parsing
  - Authentication errors
  - Subreddit permission errors
  - API error mapping to SDK error types
