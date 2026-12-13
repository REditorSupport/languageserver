<div class="guide-intro">
<div>

# Language tools for your R editor

The **languageserver** package helps you complete calls, follow definitions, and refactor R code in VS Code, Neovim, Emacs, and other editors.

<div class="d-flex flex-wrap gap-2 my-4">
<a class="btn btn-primary" href="articles/quick-start.html">Five-minute walkthrough</a>
<a class="btn btn-outline-primary" href="reference/languageserver-capabilities.html">Browse editor providers</a>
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
| Inspect an object | See what [completion, hover, and Signature Help](articles/provider-assistance.html) can tell you about its [fields and methods](articles/member-indexing.html). |
| Navigate and refactor | [Follow a function into another file](articles/navigation.html), find its callers, and rename a parameter. |
| Diagnose and format | [Read a lint finding](articles/diagnostics-formatting.html) and format a selection with your project's style. |
| Work in R Markdown and Quarto | [Complete a name inside an executable R chunk](articles/literate.html) in a document that mixes code and prose. |
| Configure the server | [Look up a setting](reference/languageserver-settings.html) or [supply a custom formatting style or backend](reference/languageserver-backends.html). |
| Edit a glue string | [Complete a name, follow its definition, and rename it inside braces](articles/glue-expressions.html). |
| Integrate an editor | [Connect a notebook editor to an embedded R server](articles/embedded.html). |
| Build an R source tool | [Query R syntax](reference/syntax_query_compile.html) to find matching calls and their locations without running the code. |

To check which features are available in an older installation, use the [release compatibility guide](articles/development.html#compare-feature-availability). For help matching a package that ships these guides, open `vignette("quick-start", package = "languageserver")` or `help("languageserver-settings", package = "languageserver")` in R.
