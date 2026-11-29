\name{languageserver_extension}
\alias{languageserver_extension}
\title{Register the example Polars analysis provider}
\usage{languageserver_extension()}
\value{A version 1 extension descriptor containing the package and selector
identities and the schema inference and column reference callbacks.}
\description{
Provides static completion and definition information for literal column names
in \code{pl$col()} inside frame queries. The provider needs only the source of
the edited document and the syntax interface supplied by the language server.
}
\details{
Named arguments to \code{pl$DataFrame()} and \code{pl$LazyFrame()} introduce
columns. The provider carries those names through \code{filter()},
\code{lazy()} and \code{collect()}. It follows literal column names in
\code{select()} and \code{with_columns()}, including named outputs and
literal aliases on recognized single-output expressions. An expanding
selector may yield zero columns even when given an alias. Adding a column under an
existing name replaces that column's declaration location.

The four recognized scans (CSV, Parquet, IPC and NDJSON) start with unknown
columns. An explicit projection after a scan can establish output names. File
contents and arbitrary R expressions are never evaluated. A dynamic selector
or wildcard leaves the result partially known, and an unsupported frame
operation ends inference. The provider only interprets a selector inside its
own enclosing frame query.
}
