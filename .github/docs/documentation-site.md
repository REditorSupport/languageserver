# Maintain the R languageserver documentation

The home page at `https://reditorsupport.github.io/languageserver/` starts with the five-minute walkthrough and the editor feature index. Feature guides show the R code, cursor position, editor command, and expected result. Use editor-specific steps where the client affects what the reader sees.

## Where to make a change

| Material | Source |
| --- | --- |
| Server launch and host integration | The roxygen blocks on `run()` in `R/languageserver.R` and `run_embedded()` in `R/embedded.R` |
| Settings, backends, and editor capabilities | `R/doc-settings.R`, `R/doc-backends.R`, and `R/doc-capabilities.R`. These topics appear in installed R help, CRAN and R-universe manuals, and the pkgdown reference. |
| Installed walkthrough | `vignettes/quick-start.Rmd`, available with `vignette("quick-start", package = "languageserver")` |
| Provider descriptions and worked examples | `vignettes/articles/provider-*.Rmd`, linked by provider from the capabilities topic and the README |
| Shared features and task guides | `vignettes/articles/*.Rmd`. A shared feature such as member indexing links to the relevant subsection of each provider, and each subsection links back. |
| Homepage, navigation, and release notes | `pkgdown/index.md`, `_pkgdown.yml`, and `NEWS.md` |

Use ordinary fenced R code for editor examples so building the docs preserves what readers should type. For new providers, describe the editor action and its behavior in R, give a worked example, and list the protocol methods in inline code. The documentation check compares both the capabilities topic and the provider guides with the registered methods. For new settings, document the typed R default and what changing it does. Regenerate the Rd files with `roxygen2::roxygenise(roclets = "rd")` and commit the source and generated help together.

## Build and check

Use R with Pandoc and the packages in `Config/Needs/website` installed. From the repository root, run:

```sh
Rscript .github/build-site.R
Rscript .github/check-site-links.R docs
```

The build helper installs each source into its own temporary R library and checks its help against the installed package before rendering. For a local preview, set the site URL before running **both** commands above and serve the output at that URL. For example, to use a server on loopback port 4174:

```sh
export PKGDOWN_SITE_URL=http://127.0.0.1:4174/languageserver/
```

Leaving the variable unset builds for the URL in `_pkgdown.yml`. pkgdown uses the chosen origin for search results, redirects, and the 404 page. The installed help and vignette use public URLs for online guides. Only those authored links need to be made relative in a preview or development build so they open the matching guide.

To test the installed walkthrough, build and install the source tarball with `R CMD build .` and `R CMD INSTALL <tarball>`. Check `help("languageserver-settings", package = "languageserver")` and the walkthrough in the resulting installation. The other articles are built for the website.

## Release and development builds

While the latest release tag predates the guides, publish the current source at the site root in pkgdown’s unreleased mode. The navigation links to a single release compatibility article. It records what readers of the pre-site CRAN release can use and how to try a newer build.

Once the latest published release includes a pkgdown configuration, Pages builds the root site from that exact tag and publishes a second build of `master` under `/dev/`. Both are deployed in one artifact. The build selects these modes explicitly because `DESCRIPTION` can report the same version on the release and development branches. Write help and guides for the behavior in their checkout, and record version-specific changes in `NEWS.md`. The compatibility article records the historical baseline.

To exercise both versions locally, pass the output directory and a checkout of the release tag to `Rscript .github/build-site.R <destination> <release-source>`. A successful Release workflow refreshes the published site after the new tag is available.
