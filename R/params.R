# Use @inheritParams server-objects on helpers that take a source document or
# its workspace. Choose the optional or view topics below when appropriate.
# Keep document and doc separate: a grouped roxygen parameter is inherited
# only when the receiving function has both names.

#' Source documents and their workspace
#'
#' @name server-objects
#' @param workspace (`Workspace`) Workspace that owns the documents and their indexes.
#' @param document (`Document`) Source document being inspected or updated.
#' @param doc (`Document`) Source document being inspected or updated.
#' @keywords internal
NULL

#' Optional workspace access during a provider request
#'
#' @name optional-workspace-view
#' @param workspace (`Workspace | list | NULL`) Workspace or request-local workspace
#'   view when available. Lookups that need workspace information may be skipped
#'   when it is absent.
#' @keywords internal
NULL

#' Workspace access during a provider request
#'
#' @name workspace-view
#' @param workspace (`Workspace | list`) Workspace or a request-local list providing
#'   the workspace lookups needed for this operation. Embedded glue expressions
#'   use a view of their host workspace. Early completion can use cached lookups.
#' @keywords internal
NULL

#' Optional source documents and workspaces
#'
#' @name optional-server-objects
#' @param workspace (`Workspace | NULL`) Workspace when one is available.
#' @param document (`Document | NULL`) Source document when one is available.
#' @param doc (`Document | NULL`) Source document when one is available.
#' @keywords internal
NULL
