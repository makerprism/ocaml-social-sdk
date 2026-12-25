# ocaml-social-sdk

[![CI](https://github.com/makerprism/ocaml-social-sdk/actions/workflows/ci.yml/badge.svg)](https://github.com/makerprism/ocaml-social-sdk/actions/workflows/ci.yml)
[![License: MIT](https://img.shields.io/badge/License-MIT-yellow.svg)](https://opensource.org/licenses/MIT)
[![OCaml](https://img.shields.io/badge/OCaml-%3E%3D4.14-orange)](https://ocaml.org/)

OCaml SDK for social media APIs. Post content, manage media, handle threads across Twitter, LinkedIn, Bluesky, Mastodon, Facebook, Instagram, Threads, YouTube, Google Business Profile, Pinterest, Reddit, and TikTok. Runtime-agnostic design works with Lwt, Eio, or sync code.

> **Warning: Experimental Software**
>
> This SDK is **not production-ready**. It was primarily built using LLMs and is under active development. We are working towards making these libraries stable and usable.
>
> **What has been used successfully:**
> - OAuth 2.0 flows for Twitter, LinkedIn, Bluesky, and Mastodon
> - Posting (write) functionality for Twitter, LinkedIn, Bluesky, and Mastodon
>
> Other functionality (Facebook, Instagram, YouTube, Pinterest, TikTok, Threads, Reddit, and broader read/analytics flows) now has automated unit/contract coverage in this repository, but still has limited production validation. Use at your own risk and expect breaking changes.

## Packages

| Package | Description |
|---------|-------------|
| `social-core` | Core interfaces and types (runtime-agnostic) |
| `social-lwt` | Lwt runtime adapter with Cohttp |
| `social-refresh` | Shared token refresh orchestration types |
| `social-twitter-v2` | Twitter API v2 |
| `social-bluesky-v1` | Bluesky/AT Protocol |
| `social-linkedin-v2` | LinkedIn API v2 |
| `social-mastodon-v1` | Mastodon API |
| `social-facebook-graph-v25` | Facebook Graph API v25 (Pages) |
| `social-instagram-standalone-v25` | Instagram API v25: Instagram Business Login (`graph.instagram.com`) or Unified Login via Facebook Login for Business (`graph.facebook.com`), including Reel audio |
| `social-threads-v1` | Threads API v1 |
| `social-youtube-data-v3` | YouTube Data API v3 |
| `social-google-business-v4` | Google Business Profile API v4 |
| `social-google-oauth` | Shared Google OAuth 2.0 (PKCE, token exchange and refresh) for the Google packages |
| `social-pinterest-v5` | Pinterest API v5 |
| `social-reddit-v1` | Reddit API v1 |
| `social-tiktok-v1` | TikTok Content Posting API |
| `social-facebook-graph-v21` | **Deprecated.** Facebook Graph API v21. Use `social-facebook-graph-v25` |
| `social-instagram-standalone-v21` | **Deprecated.** Instagram Business Login API v21. Use `social-instagram-standalone-v25` |
| `social-instagram-graph-v21` | **Deprecated.** Instagram Graph API v21 via Facebook Login (`graph.facebook.com`). No v25 package yet |

Meta makes Graph API v21.0 unavailable on **2027-01-21** (see Meta's [Graph API versions](https://developers.facebook.com/docs/graph-api/changelog/versions) page). After that date Meta upgrades calls to the oldest available version, so the v21 packages may keep answering, but on newer semantics. They stay in the repository and still build, but they get no new features.

## Installation

### Using Dune Package Management (recommended)

Add to your `dune-project`:

```scheme
(pin
 (url "git+https://github.com/makerprism/ocaml-social-sdk")
 (package (name social-core)))

(pin
 (url "git+https://github.com/makerprism/ocaml-social-sdk")
 (package (name social-lwt)))

(pin
 (url "git+https://github.com/makerprism/ocaml-social-sdk")
 (package (name social-twitter-v2)))
```

Then run:
```bash
dune pkg lock
dune build
```

## Usage

### Posting to Twitter

```ocaml
open Social_twitter_v2

let client = Twitter_v2.create
  ~bearer_token:"your_bearer_token"
  ~api_key:"your_api_key"
  ~api_secret:"your_api_secret"
  ~access_token:"your_access_token"
  ~access_token_secret:"your_access_token_secret"
  ()

let post = Twitter_v2.create_post client
  ~text:"Hello from OCaml!"
  ()
```

### Posting to LinkedIn

```ocaml
open Social_linkedin_v2

let client = Linkedin_v2.create
  ~access_token:"your_access_token"
  ~person_id:"your_person_urn"
  ()

let post = Linkedin_v2.create_post client
  ~text:"Excited to share this update!"
  ()
```

### Posting to Bluesky

```ocaml
open Social_bluesky_v1

let client = Bluesky_v1.create
  ~handle:"your.handle.bsky.social"
  ~app_password:"your_app_password"
  ()

let post = Bluesky_v1.create_post client
  ~text:"Hello Bluesky from OCaml!"
  ()
```

### Posting to Reddit

```ocaml
open Social_reddit_v1

module Reddit = Reddit_v1.Make(Your_config)

let () = Reddit.submit_self_post
  ~account_id:"account123"
  ~subreddit:"your_subreddit"
  ~title:"Hello from OCaml!"
  ~body:"Posted using ocaml-social-sdk"
  ()
  (fun outcome ->
    match outcome with
    | Error_types.Success post_id -> 
        Printf.printf "Posted: %s\n" post_id
    | _ -> ())
```

### Declaring what a media URL is

Threads v1, Instagram standalone v25, Facebook Graph v25 Stories, Pinterest v5,
Reddit v1 and LinkedIn v2 must know whether a media URL is an image or a video
before they build the request.
Without help they guess from the URL's file extension, and the guess fails
for URLs that have none: signed media-proxy URLs such as
`https://media.example.com/serve/<key>/<expires>/<sig>`, CDN links,
query-string URLs. If you know what each item is, say so with a
`Social_media_info.t` (social-core). A declared kind is final: the URL is not
consulted to choose image or video.

Every affected posting function takes it under the same name, next to the URL
it describes:

| URL parameter | Declaration |
| --- | --- |
| `~media_urls` | `?media_info : Social_media_info.t option list`, one entry per URL (`None` = guess that one from its URL) |
| `~media_urls_per_post` | `?media_info_per_post : Social_media_info.t option list list`, one list per post |
| `~media_url` / `~video_url` / `?thumbnail_url` | `?media_info` / `?video_info` / `?thumbnail_info : Social_media_info.t` |

A non-empty list with a different length than its URLs is an
`Option_conflict` validation error, returned before any request. Omitting the
parameter keeps the URL-only behaviour, with one edge case: Pinterest and Reddit
now read the extension of the URL's last path segment only, so a host-only URL
such as `https://cdn.mp4` no longer counts as a video. The deprecated v21
packages (Facebook Graph v21, Instagram Graph v21, Instagram standalone v21) take
no declaration and still guess from the extension.

```ocaml
let video = Social_media_info.video   (* also: image, gif, of_kind *)
let image = Social_media_info.image

(* Threads: media_type=VIDEO for the first child, IMAGE for the second *)
Threads.post_carousel ~account_id ~text:"Our weekend"
  ~media_urls:[ signed_clip_url; signed_photo_url ]
  ~media_info:[ Some video; Some image ]
  on_result

(* Facebook: a video Story although the URL has no extension *)
Facebook.post_story ~account_id ~media_url:signed_clip_url ~media_info:video on_result

(* Reddit: the upload lease is named clip.mov / video/quicktime instead of
   the URL's signature segment. make returns a validation error for a MIME
   type that contradicts the kind. *)
let clip =
  Result.get_ok
    (Social_media_info.make ~kind:Platform_types.Video
       ~mime_type:"video/quicktime" ~filename:"clip.mov" ())

Reddit.post_single ~account_id ~subreddit:"ocaml" ~title:"Demo"
  ~media_urls:[ signed_clip_url ] ~media_info:[ Some clip ] () on_result
```

Where the SDK downloads and re-uploads the bytes (Reddit, Pinterest), a
declaration stands in for a download served as `application/octet-stream`, but
a download that is the other kind of media, or no media at all (an HTML or JSON
error page), is refused with a validation error instead of being uploaded.

`Platform_types.Gif` is posted as `media_type=GIF` on Threads and as an image
everywhere else. LinkedIn also keeps its own `?media_kinds` (with `Document`);
pass one or the other, not both. For callers that only have a URL,
`Social_media_info.guess_kind` reads the one extension table the providers
share and returns `None` rather than a default when the URL does not say.

Bluesky, Mastodon, X and YouTube take no declaration: they decide from the
downloaded file's `Content-Type`, so a media proxy must send an accurate one.

### Reading provider error codes

Every package returns `Error_types.error`. When a failure has no more specific
constructor it is an `Api_error` that keeps the response body;
`Social_provider_error_detail.of_error` reads the provider's code, subcode, type,
message and trace id back out of it, whatever the platform:

```ocaml
match Social_provider_error_detail.of_error err with
| Some { code = Some "url_ownership_unverified"; _ } -> (* TikTok *) ...
| Some { code = Some "100"; subcode = Some 2207028; _ } -> (* Instagram *) ...
| Some _ | None -> ...
```

Facebook, Instagram and Threads classify Graph errors with one shared table,
`Social_meta_graph_error` (`of_body`, `classify`, `to_error`), which is also usable on
bodies your application fetched itself.

Their paged list reads (Threads reply reads, Facebook and Instagram comment
pages) return one `Social_meta_graph_paging.page` (`data`, `paging` cursors, `next_url`,
`previous_url`) and take a `?position`: `First`, `After cursor`,
`Before cursor`, or `Page_url next_url`. Use cursors to rebuild the request
with your own options, or hand back the `paging.next` URL Meta returned; the
SDK only follows it to the API's own host and edge and swaps in your
credentials. Stop when `next_url` is `None` (`Social_meta_graph_paging.next_after`
returns the cursor only while a next page exists).

### With Lwt Runtime

```ocaml
(* An HTTP client for provider configs; Make_with_options adds a
   per-request deadline. *)
module Http = Social_lwt.Cohttp_client.Make

(* A non-blocking timer for configs that take Social_core.SLEEP *)
let sleep = Social_lwt.Lwt_adapter.sleep
```

## Architecture

The SDK follows a runtime-agnostic design:

1. **Core** (`social-core`): Pure OCaml types, interfaces, and utilities
2. **Runtime Adapters** (`social-lwt`): HTTP client implementations
3. **Shared Orchestration** (`social-refresh`): Optional token-refresh decision/orchestration helpers
4. **Platform SDKs** (`social-*`): Platform-specific API implementations

### Features

- **Content Validation**: Platform-specific validation (character limits, media types)
- **URL Extraction**: Parse and handle URLs in content
- **Media Upload**: Support for images, videos, and GIFs
- **Thread Posting**: Post threads/reply chains on supported platforms (Twitter, Bluesky, Mastodon, Threads)
- **Structured Errors**: one `Error_types.error` for every platform, `Error_types.classify_error` (auth / transient / permanent), `Health_status.of_error`, and `Social_provider_error_detail` for the provider's own code

## Supported Platforms

| Platform | OAuth | Post | Media | Threads | Stories | Shorts/Reels | Read | Analytics |
|----------|-------|------|-------|---------|---------|--------------|------|-----------|
| Twitter v2 | ✅ | ✅ | ✅ | ✅ | - | - | ⚠️ | ⚠️ |
| Bluesky | ✅ | ✅ | ✅ | ✅ | - | - | ⚠️ | ⚠️ |
| LinkedIn | ✅ | ✅ | ✅ | - | - | - | ⚠️ | ⚠️ |
| Mastodon | ✅ | ✅ | ✅ | ✅ | - | - | ⚠️ | ⚠️ |
| Facebook | ✅ | ✅ | ✅ | - | ⚠️ | ⚠️ | ⚠️ | ⚠️ |
| Instagram | ✅ | ✅ | ✅ | - | ⚠️ | ✅ | ⚠️ | ⚠️ |
| Threads | ✅ | ✅ | ✅ | ✅ | - | - | ⚠️ | ⚠️ |
| YouTube | ✅ | ✅ | ✅ | - | - | ✅ | ⚠️ | ⚠️ |
| Pinterest | ⚠️ | ⚠️ | ⚠️ | - | - | - | ⚠️ | ⚠️ |
| Reddit | ⚠️ | ⚠️ | ⚠️ | - | - | - | ⚠️ | - |
| TikTok | ✅ | ✅ | ✅ | - | - | ✅ | ⚠️ | ⚠️ |

✅ = Used successfully in production workflows, ⚠️ = Implemented with automated tests but limited production validation, ❌ = Not implemented (API available), - = Not applicable

For endpoint-level request/response contract coverage, see `docs/parity-http-matrix.md`.

## Development

Build the project:

```bash
dune build
```

If the build fails due to missing dependencies, regenerate the lockfile first:

```bash
dune pkg lock
dune build
```

## Token-based Instagram and Threads post pages

`Social_instagram_standalone_v25.Make_nonblocking(Config).get_user_media_page
~ig_user_id ~access_token ~fields ?position ?limit callback` and
`Social_threads_v1.Make(Config).get_user_posts_page ~threads_user_id
~access_token ~fields ?position ?limit callback` return a provider-specific
`Posts.post Social_meta_graph_paging.page` result. Include `id` in `fields`;
use `post.raw` for additional fields and expansions. `position` accepts
`First`, `After`, `Before`, or a checked `Page_url`. No stored account is
required. Threads synthesizes next URLs for cursor-only pages until an
empty page; Instagram retains Meta's returned next URL.

## License

MIT

---

General-purpose social media API libraries, maintained by [Makerprism](https://makerprism.com).


### Coordinating Threads credential refresh

Use `Social_threads_v1.Make_coordinated (Config)` with a
`COORDINATED_CONFIG.with_refresh_lock` hook to serialize account refresh across
workers, readers and publishers. The hook receives `account_id`, the operation,
and success/error callbacks. Run the operation under your account lock, keep the
lock through asynchronous credential persistence, and deliver success only after
commit. Use `ensure_account_credentials ~allow_refresh:true
~refresh_window_seconds:604800 ~account_id` in a proactive worker; it reloads and
rechecks expiry under the same lock. Do not wrap the worker in a second lock.
The existing `Make (Config)` remains compatible and does not provide coordination.

### Coordinated Instagram refresh

Use `Social_instagram_standalone_v25.Make_coordinated` with a
`COORDINATED_CONFIG` to share an account lock across workers, readers and
publishers. `with_refresh_lock` must hold the lock until persistence completes
and release it before delivering success or failure. Credential loading and
expiry checks run inside the lock. Existing `Make_nonblocking` and `Make`
remain available for consumers managing coordination themselves.

### Account-health ownership

Use provider `Make_credentials_only` (or `Make_credentials_only_with_options`
for Bluesky/LinkedIn options) when the caller owns account health. These entry
points retain coordinated token refresh and persistence but never invoke
`CONFIG.update_health_status`. Mastodon uses the same name without a refresh
lock. Existing `Make`/`Make_coordinated` entry points retain legacy health
notifications for compatibility. A successful token lookup can reuse local
credentials without contacting the provider; it is not proof of account health.

For an explicit acquisition fact, use
`Orchestrator.ensure_credentials_with_outcome` or a provider's
`ensure_valid_token_with_outcome ~with_refresh_lock`. The latter returns
`string Social_credential_outcome.t`: `Reused token` performed no write;
`Renewed token` follows successful renewal and persistence, even when the
provider returns identical token text. Existing plain-result APIs are unchanged.
Threads accepts the same refresh-window, force-refresh and allow-refresh options.
Facebook and Mastodon acquisition only reports reuse.

The outcome API takes its lock callback explicitly because the compatibility
`CONFIG.with_refresh_lock` is typed for the original credential result.
The supplied boundary must hold the lock through persistence and deliver final
success only after commit. Its operation receives the typed outcome before
commit, allowing consumers to include their own related writes atomically.
An operation's `Renewed` is provisional until that boundary commits; a failed
write or commit is an error, never a successful `Renewed` result. Credential-only
functors do not invoke health callbacks on either path.

### Detailed Meta operation failures

Facebook, Instagram and Threads comment operations expose additive
`*_detailed` variants (`reply_to_comment_detailed`, `like_object_detailed`,
`get_comments_page_detailed`, `get_comment_replies_page_detailed`,
`get_user_media_page_detailed`, `get_page_posts_page_detailed`,
`create_text_container_detailed`, `publish_container_detailed`,
`check_container_status_detailed`, `get_conversation_page_detailed`,
`get_user_posts_page_detailed`) with the same arguments and success values as
their legacy counterparts, but `Social_meta_graph_error.failure` on failure.
`Http_failure` retains the legacy error kind alongside `detail`, `graph` and
optional numeric `retry_after_seconds`, including for auth, rate-limit,
missing-resource and duplicate errors. Use `Social_meta_graph_error.classify`
on `graph` for provider facts; retry and account-health policy belongs to callers.
A 2xx answer the operation cannot read (no created id, `{"success":false}`,
a page without readable `data`) is a `Malformed_response` keeping its status;
a request the API refuses to send (empty id, a `paging.next` URL on another
host or edge) is a `Validation_failure`. Transport failures are separate.
The write APIs do not retry; Threads read retries keep their existing
configuration and the envelope describes the last attempt. Diagnostics are
redacted (whole retained text when it carries a secret) and never logged by
these APIs. HTTP-date Retry-After values are not interpreted.
The legacy APIs remain supported with their original error contracts.

### Attached media on replies

Threads `thread_post.media`, Facebook `Comments.comment.media`,
Mastodon `Entities.status.media`, and Bluesky `Views.post_view.media`
expose `Social_reply_media.t list` (default `[]` when absent).
Items provide a closed `Image | Video | Animated | Other` kind, display URL,
optional original/full-size URL, alt text and dimensions. Bluesky dimensions
are aspect-ratio components. See each package README for provider limitations.
Literal record constructors need `media = []`; existing field readers are unchanged.

### LinkedIn Page community management

`social-linkedin-v2` reads and answers the comments on a Page's own posts
with a token (`get_comments_page`, `create_comment` as the Page with an
optional `parent_comment_urn`; LinkedIn nests one level; a page reports
the elements it could not read in `skipped_elements` instead of failing),
reads reaction and
comment counts (`get_social_metadata`), resolves commenters
(`get_member_profile`, `get_image_download` for the profile picture) and
reads lifetime organic statistics per post (`get_share_statistics`, posts
LinkedIn leaves out count zero). LinkedIn lets callers cache another
member's profile data for at most 24 hours and store member comments for at
most 48 hours; the SDK stores nothing.

### Direct messages (Instagram and Messenger)

`Social_meta_messaging` (social-core) types the Conversations API and Send
API for both inboxes. Instagram: `get_conversations_page_detailed` and
`send_message_detailed` (either login, the account's host). Facebook Page:
`get_page_conversations_page_detailed` and `send_page_message_detailed`.
Meta returns details for the 20 newest messages of a conversation only, and
a business may only answer a person who wrote first, inside the messaging
window (`Response`) or within 7 days with the Human Agent tag
(`Human_agent`). Text only; failures use `Social_meta_graph_error.failure`.

Instagram Comment APIs expose no commenter attachment field: `media` refers
to the parent post, so Instagram comment types remain unchanged.
