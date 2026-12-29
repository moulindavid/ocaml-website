# OCaml website

With an OCaml 5.4 opam switch active, install the build dependencies and preview the site:

```sh
opam install . --deps-only
opam exec -- dune exec bin/main.exe
python3 -m http.server 8000 -d output
```

## Dependency updates

- `website.opam` defines the minimum OCaml dependency versions for both local builds and CI. Run `opam update` and `opam upgrade` in the site switch to get newer compatible versions.
- GitHub Actions are pinned to commit SHAs in `.github/workflows/deploy.yml`. Dependabot checks for updates weekly.
- KaTeX is pinned to 0.19.4 in `lib/renderer.ml`, which includes the fix for [CVE-2026-103923](https://github.com/advisories/GHSA-238p-pmpm-9mq7). When upgrading it, update the version and all three Subresource Integrity hashes together. Compute each hash from the corresponding file in the npm release's `dist/` directory with `openssl dgst -sha384 -binary FILE | openssl base64 -A`, and verify the CDN serves the same bytes.
