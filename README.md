# 🍡 `anilist`

`anilist` queries AniList's GraphQL API and prints the JSON response to stdout.

```sh
anilist media --id 1 --fields title.romaji,episodes
```

```json
{"data":{"Media":{"title":{"romaji":"Cowboy Bebop"},"episodes":26}}}
```

## Queries

Separate fields with commas. Use dots for nested fields like `title.romaji`.
Put each argument after its field. In the first query, `--per-page` applies
to `page` and `--search` applies to `media`.

```sh
anilist page --per-page 5 media --search bebop --type enum:ANIME \
  --fields id,title.romaji
anilist user --name fuwn --fields statistics.anime.count
anilist schema --type Media
```

After selecting the page number, use `--field media` to search for titles
on the same page.

```sh
anilist page --per-page 5 --fields page-info.current-page \
  --field media --search bebop --fields title.romaji
```

`anilist` recognises numbers, booleans, `null`, JSON arrays, and objects.
Use `string:001` to keep leading zeros, `enum:ANIME` for an enum, or `json:`
to force JSON parsing.

Use `var:id` to refer to a variable and `...core` to include a fragment.

```sh
anilist query --variable-definition '$id: Int!' --variable id=1 \
  media --id var:id --fields ...core \
  --fragment core:Media --fields id,title.romaji
```

`--selection-set` is an alias for `--fields`. If the value contains `(`,
`anilist` sends the whole value as GraphQL. Put dotted paths in a separate
`--fields` option. Use argument flags for values containing `/`.
Run `anilist --help` for more options.

## Scripts

- `anilist` exits 0 for HTTP 2xx responses. Check the JSON for GraphQL `errors`
  before using `data`. For other HTTP statuses or transport failures,
  `anilist` writes to stderr and exits 1.
- Repeat `--header 'Name: Value'` to send extra headers.
- `ANILIST_GRAPHQL_ENDPOINT` defaults to `https://graphql.anilist.co`.
- `ANILIST_REQUEST_TIMEOUT_SECONDS` defaults to 30, including the response body.
  Set it to a positive, finite number of seconds.

## Install

Use an opam switch with OCaml 5.0 or later and Dune 3.22 or later.
The build requires OpenSSL. The tests require Python 3.

```sh
opam install . --deps-only --with-test
dune build
dune runtest
dune install --release
```

The Docker build also runs the tests.

```sh
docker build -t fuwn/anilist .
docker run --rm fuwn/anilist media --id 1 --fields title.romaji
```

[`scripts/build-docker-image.sh`](scripts/build-docker-image.sh) builds locally.
Only `--push` publishes `latest` and a UTC date tag. The defaults are
`IMAGE_NAME=fuwn/anilist` and `PLATFORMS=linux/amd64,linux/arm64`.

Licensed under [AGPL-3.0-only](LICENSE).
