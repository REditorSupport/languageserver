<div class="guide-intro">
<div>

# Language tools for your R editor

The **languageserver** package helps you complete calls, follow definitions, and refactor R code in VS Code, Neovim, Emacs, and other editors.

<div class="d-flex flex-wrap gap-2 my-4">
<a class="btn btn-primary" href="articles/quick-start.html">Five-minute walkthrough</a>
<a class="btn btn-outline-primary" href="reference/languageserver-capabilities.html">Explore the features</a>
</div>

[Set up my editor](articles/editors.html)

</div>
<figure class="signature-example">
<figcaption>center.R</figcaption>
<pre><code>center &lt;- function(values) {
  values - mean(values)
}

center(</code></pre>
<p><span>Signature Help</span> <code>center(<strong>values</strong>)</code></p>
</figure>
</div>

## Work with R code

| In your editor | Try it |
| --- | --- |
| Navigate and refactor | [Follow a function into another file](articles/navigation.html), find its callers, and rename a parameter. |
| Diagnose and format | [Read a lint finding](articles/diagnostics-formatting.html) and format a selection with your project's style. |
| Work in R Markdown and Quarto | [Complete a name inside an executable R chunk](articles/literate.html) in a document that mixes code and prose. |
| Configure the server | [Look up a setting](reference/languageserver-settings.html) or [supply a custom formatting style or backend](reference/languageserver-backends.html). |
| Try development features | [Use a roxygen type hint to complete a member](articles/roxygen-type-hints.html) or [connect a notebook editor to an embedded R server](articles/embedded.html). |

For the launch options in your installed version, open `?languageserver::run` in R. CRAN 0.3.22 predates these guides, so use the links above for its walkthrough and settings. Package builds that include the guides also provide `vignette("quick-start", package = "languageserver")` and `help("languageserver-settings", package = "languageserver")` offline.
