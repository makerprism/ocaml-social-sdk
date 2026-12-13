(** {1 What a media item is, as declared by the caller}

    Several write-side APIs must know whether a media URL is an image or a
    video before they can build the request (Threads and Instagram
    container [media_type], Facebook and Instagram Stories, the Pinterest
    video cover, the Reddit upload lease). Left to themselves they guess
    from the URL's file extension, and the guess fails for URLs that have
    none: signed media-proxy URLs such as
    [https://media.example.com/serve/<key>/<expires>/<sig>], CDN links,
    query-string URLs.

    A caller usually knows exactly what each item is (from its own upload
    or database), so it states it with a [Social_media_info.t]. The value
    carries no URL: it rides next to the URL the caller already passes, so
    every existing URL-only signature stays as it is. Posting functions
    take it under one spelling in every package:

    - [?media_info : Social_media_info.t option list] next to
      [~media_urls], one entry per URL ({!align} states the rule);
    - [?media_info_per_post : Social_media_info.t option list list] next
      to [~media_urls_per_post] ({!align_per_post});
    - [?<name>_info : Social_media_info.t] next to a single [~<name>_url]
      (for example [?media_info] with [~media_url], [?video_info] with
      [~video_url], [?thumbnail_info] with [?thumbnail_url]).

    Where a provider has an entry, the declared kind is final: the URL is
    not consulted to decide image versus video, and a declared kind is not
    checked against the provider's list of URL extensions. Providers that
    have no image/video distinction to make (or that read the downloaded
    [Content-Type]) do not take it.

    The read-side counterpart, media attached to a post that was already
    published, is {!Social_reply_media.t}. *)

type kind = Platform_types.media_type
(** [Image], [Video] or [Gif]. [Gif] exists because Threads posts GIFs as
    their own media type; every other provider posts a [Gif] as an
    image. *)

type t
(** A declared kind with an optional MIME type and filename. Abstract so
    the MIME type is always normalized and consistent with the kind (see
    {!make}). *)

val of_kind : kind -> t
(** [of_kind kind] declares [kind] and nothing else: the common case. *)

val image : t
(** [of_kind Image]. *)

val video : t
(** [of_kind Video]. *)

val gif : t
(** [of_kind Gif]. *)

val make :
  kind:kind -> ?mime_type:string -> ?filename:string -> unit ->
  (t, Error_types.validation_error) result
(** [make ~kind ?mime_type ?filename ()] also declares the MIME type and
    filename, which providers that upload bytes use instead of what they
    would otherwise take from the download or the URL (today: the Reddit
    upload lease, the Pinterest image and video uploads).

    [mime_type] is trimmed, lowercased and stripped of parameters
    (["Video/MP4; codecs=avc1"] becomes ["video/mp4"]). [filename] is
    trimmed. Blank values count as absent. [Error (Media_unsupported_format
    _)] when the MIME type is not of the form [type/subtype], when it
    contradicts [kind] ([Image] takes [image/*], [Gif] takes [image/gif],
    [Video] takes [video/*]), or when the filename is ["."] or [".."], is
    longer than 255 bytes, or contains a path separator or a control
    character. Contradictions are refused here so that no provider has to
    decide which half of an inconsistent declaration to believe. *)

val kind : t -> kind
val mime_type : t -> string option
val filename : t -> string option

(** {1 Guessing from a URL}

    For callers that have nothing but a URL. Nothing here defaults: [None]
    means the input does not say, and the caller must decide what to do
    about that. *)

val extension_of_url : string -> string option
(** [extension_of_url url] is the lowercased extension, with its dot, of
    the last segment of [url]'s path (query string and fragment ignored),
    for example [Some ".mp4"] for
    [https://cdn.example.com/a/Clip.MP4?sig=x.jpg]. [None] when the last
    segment has no dot. Uses {!Content_validator.url_file_extension}. *)

val kind_of_extension : string -> kind option
(** [kind_of_extension ext] looks [ext] up (case-insensitive, leading dot
    optional) in the one extension table the SDK's providers share:
    [.jpg], [.jpeg], [.png], [.webp], [.heic], [.heif], [.avif] are
    [Image]; [.gif] is [Gif]; [.mp4], [.mov], [.m4v], [.webm], [.mpeg],
    [.mkv], [.avi] are [Video]. Anything else is [None]. A provider
    accepts only the subset its API documents; it passes that subset to
    {!guess_kind}. *)

val kind_of_mime_type : string -> kind option
(** [kind_of_mime_type "video/mp4; codecs=avc1"] is [Some Video].
    [image/gif] is [Gif], other [image/*] are [Image], [video/*] are
    [Video], anything else (including [application/octet-stream]) is
    [None]. *)

val guess_kind : ?extensions:string list -> string -> kind option
(** [guess_kind ?extensions url] is {!kind_of_extension} of
    {!extension_of_url}[ url], restricted to [extensions] when given
    (spelled like {!kind_of_extension} accepts them: [".mp4"], ["mp4"] and
    [".MP4"] are the same entry). [None] when the URL has no extension, an
    unknown one, or one outside [extensions]. Prefer declaring the kind
    with {!t} when you know it. *)

(** {1 For provider packages}

    Applications do not need these: they are how the posting packages
    apply a declaration, kept here so every package applies it the same
    way. *)

val align :
  media_urls:string list -> t option list ->
  (t option list, Error_types.validation_error) result
(** [align ~media_urls infos] is the rule every [?media_info] list
    follows. An empty list declares nothing and is [Ok] with one [None]
    per URL. Otherwise it must have exactly one entry per URL, in the same
    order; [None] marks an item whose kind the provider should infer from
    the URL as it does without [?media_info]. Any other length is
    [Error (Option_conflict _)], returned before any HTTP request: a
    shorter list would leave the reader guessing whether an entry was
    forgotten or deliberately left out, and a longer one has no URL to
    describe. *)

val align_per_post :
  media_urls_per_post:string list list -> t option list list ->
  (t option list list, Error_types.validation_error) result
(** [align_per_post ~media_urls_per_post infos_per_post] is {!align} for
    threads: an empty outer list declares nothing; otherwise it has one
    inner list per element of [media_urls_per_post], and each inner list
    follows {!align} against that post's URLs. *)

val upload_mime_type :
  detected:string option -> t -> (string, Error_types.validation_error) result
(** [upload_mime_type ~detected info] is the MIME type to upload [info]'s
    item with, given the type the download reported ([detected],
    normalized like {!make} does):

    - missing, malformed, [application/octet-stream] or [binary/*] (the
      download says nothing): the declared MIME type, else the kind's
      default ([image/jpeg], [image/gif], [video/mp4]);
    - a type that fits the declared kind: the declared MIME type, else
      [detected];
    - an image or video type that does not fit the kind (a declared
      [Video] served as [image/png]): [Error (Media_unsupported_format
      _)], because the declaration and the bytes contradict each other;
    - anything else ([text/html], [application/json], ...): [Error
      (Media_unsupported_format _)], because the download is not media
      (typically an error page) and must not be uploaded as if it were.

    The result type makes the refusal impossible to ignore. *)

val upload_filename : stem:string -> mime_type:string -> t -> string
(** [upload_filename ~stem ~mime_type info] is the declared filename if
    any, else [stem] plus the extension the table pairs with [mime_type]
    (["video" ~mime_type:"video/quicktime"] gives ["video.mov"]), else
    [stem] alone, so the name never claims a format the MIME type does not
    have. Never derived from a URL, so a signed URL's signature segment
    cannot become the filename. *)
