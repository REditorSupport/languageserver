#include "search.h"
#include "reader.h"
#include "stdin.h"
#include "message_buffer.h"
#include "semantic.h"
#include "encoding.h"
#include "token.h"
#include "match.h"
#include "completion.h"
#include "index.h"
#include "navigation.h"
#include "signature.h"
#include "call_hierarchy.h"
#include "json.h"
#include "member.h"
#include "parse_xml.h"
#include "document-tree.h"
#include "syntax-query.h"
#include "syntax-query-language.h"
#include <R_ext/Visibility.h>

#ifdef _WIN32

# include <fcntl.h>
# include <io.h>
# include <stdio.h>

#else

#include <unistd.h> /* for getppid */

static int ppid = -1;

SEXP process_is_detached(void) {
    if (ppid == -1) {
        ppid = (int) getppid();
    }
    return Rf_ScalarInteger(ppid != (int) getppid());
}
#endif

static const R_CallMethodDef CallEntries[] = {
    {"ls_query_language_roots", (DL_FUNC) &ls_query_language_roots, 2},
    {"ls_query_language_scan", (DL_FUNC) &ls_query_language_scan, 3},
    {"ls_query_language_rows", (DL_FUNC) &ls_query_language_rows, 1},
    {"ls_query_select_rows", (DL_FUNC) &ls_query_select_rows, 5},
    {"ls_query_child_pairs", (DL_FUNC) &ls_query_child_pairs, 5},
    {"ls_query_children", (DL_FUNC) &ls_query_children, 4},
    {"ls_query_cached_rows", (DL_FUNC) &ls_query_cached_rows, 2},
    {"ls_query_match_rows", (DL_FUNC) &ls_query_match_rows, 7},
    {"ls_query_snapshot_tree", (DL_FUNC) &ls_query_snapshot_tree, 1},
    {"ls_query_snapshot_r", (DL_FUNC) &ls_query_snapshot_r, 2},
    {"ls_query_accepted_r", (DL_FUNC) &ls_query_accepted_r, 2},
    {"ls_query_index", (DL_FUNC) &ls_query_index, 1},
    {"ls_query_match", (DL_FUNC) &ls_query_match, 6},
    {"ls_tree_new", (DL_FUNC) &ls_tree_new, 1},
    {"ls_tree_new_bounded", (DL_FUNC) &ls_tree_new_bounded, 3},
    {"ls_tree_release", (DL_FUNC) &ls_tree_release, 1},
    {"ls_tree_declined", (DL_FUNC) &ls_tree_declined, 1},
    {"ls_tree_ready", (DL_FUNC) &ls_tree_ready, 1},
    {"ls_tree_edit", (DL_FUNC) &ls_tree_edit, 4},
    {"ls_tree_cursor", (DL_FUNC) &ls_tree_cursor, 2},
    {"ls_tree_byte_offset", (DL_FUNC) &ls_tree_byte_offset, 2},
    {"ls_tree_body_statement", (DL_FUNC) &ls_tree_body_statement, 2},
    {"ls_tree_structure", (DL_FUNC) &ls_tree_structure, 1},

    {"ls_tree_read_expression", (DL_FUNC) &ls_tree_read_expression, 2},
    {"ls_tree_selection_bounded", (DL_FUNC) &ls_tree_selection_bounded, 3},
    {"ls_tree_selection", (DL_FUNC) &ls_tree_selection, 2},
    {"ls_tree_gap", (DL_FUNC) &ls_tree_gap, 2},
    {"ls_tree_plain_token", (DL_FUNC) &ls_tree_plain_token, 2},
    {"ls_tree_read_name", (DL_FUNC) &ls_tree_read_name, 2},
    {"find_unbalanced_bracket", (DL_FUNC) &find_unbalanced_bracket, 4},
    {"new_bracket_scan_cache_c", (DL_FUNC) &new_bracket_scan_cache_c, 0},
    {"find_unbalanced_bracket_cached_c", (DL_FUNC) &find_unbalanced_bracket_cached_c, 5},
    {"response_json_c", (DL_FUNC) &response_json_c, 2},
    {"enclosed_by_quotes", (DL_FUNC) &enclosed_by_quotes, 2},
    {"detect_comments", (DL_FUNC) &detect_comments, 2},
    {"uncomment_lines_c", (DL_FUNC) &uncomment_lines_c, 4},
    {"missing_closing_delimiters_c", (DL_FUNC) &missing_closing_delimiters_c, 1},
    {"stdin_read_char", (DL_FUNC) &stdin_read_char, 1},
    {"stdin_read_line", (DL_FUNC) &stdin_read_line},
    {"stdin_read_raw", (DL_FUNC) &stdin_read_raw, 1},
    {"stdin_wait", (DL_FUNC) &stdin_wait, 1},
    {"new_message_buffer_c", (DL_FUNC) &new_message_buffer_c, 0},
    {"message_buffer_append_c", (DL_FUNC) &message_buffer_append_c, 2},
    {"message_buffer_fetch_c", (DL_FUNC) &message_buffer_fetch_c, 1},
    {"message_buffer_pending_c", (DL_FUNC) &message_buffer_pending_c, 1},
    {"symbol_assignment_fallback_c", (DL_FUNC) &symbol_assignment_fallback_c, 1},
    {"range_provider_fallback_c", (DL_FUNC) &range_provider_fallback_c, 1},
    {"encode_semantic_tokens_c", (DL_FUNC) &encode_semantic_tokens_c, 5},
    {"code_point_to_unit_c", (DL_FUNC) &code_point_to_unit_c, 2},
    {"code_point_from_unit_c", (DL_FUNC) &code_point_from_unit_c, 2},
    {"ls_position_cache", (DL_FUNC) &ls_position_cache, 0},
    {"ls_position_cache_clear", (DL_FUNC) &ls_position_cache_clear, 1},
    {"ls_position_columns", (DL_FUNC) &ls_position_columns, 4},
    {"scan_token_c", (DL_FUNC) &scan_token_c, 3},
    {"scan_backtick_completion_c", (DL_FUNC) &scan_backtick_completion_c, 2},
    {"scan_closed_string_completion_c", (DL_FUNC) &scan_closed_string_completion_c, 2},
    {"scan_string_completion_c", (DL_FUNC) &scan_string_completion_c, 2},
    {"match_with_c", (DL_FUNC) &match_with_c, 2},
    {"fuzzy_find_c", (DL_FUNC) &fuzzy_find_c, 2},
    {"completion_parse_index_c", (DL_FUNC) &completion_parse_index_c, 8},
    {"completion_select_c", (DL_FUNC) &completion_select_c, 4},
    {"metadata_syntax_c", (DL_FUNC) &metadata_syntax_c, 1},
    {"member_binding_c", (DL_FUNC) &member_binding_c, 4},
    {"member_hint_paths_c", (DL_FUNC) &member_hint_paths_c, 4},
    {"member_function_key_c", (DL_FUNC) &member_function_key_c, 1},
    {"ls_posting_block", (DL_FUNC) &ls_posting_block, 2},
    {"ls_posting_files", (DL_FUNC) &ls_posting_files, 3},
    {"ls_posting_directory", (DL_FUNC) &ls_posting_directory, 1},
    {"ls_posting_file", (DL_FUNC) &ls_posting_file, 3},
    {"top_level_statements_c", (DL_FUNC) &top_level_statements_c, 2},
    {"syntax_xml_c", (DL_FUNC) &syntax_xml_c, 1},
    {"syntax_index_c", (DL_FUNC) &syntax_index_c, 2},
    {"member_complete_items_c", (DL_FUNC) &member_complete_items_c, 3},
    {"navigation_index_c", (DL_FUNC) &navigation_index_c, 1},
    {"syntax_enclosing_c", (DL_FUNC) &syntax_enclosing_c, 2},
    {"navigation_select_c", (DL_FUNC) &navigation_select_c, 6},
    {"navigation_find_token_c", (DL_FUNC) &navigation_find_token_c, 6},
    {"reference_resolve_local_c", (DL_FUNC) &reference_resolve_local_c, 8},
    {"signature_info_c", (DL_FUNC) &signature_info_c, 1},
    {"active_parameter_c", (DL_FUNC) &active_parameter_c, 7},
    {"new_signature_call_cache_c", (DL_FUNC) &new_signature_call_cache_c, 0},
    {"signature_call_bracket_c", (DL_FUNC) &signature_call_bracket_c, 5},
    {"semantic_token_delta_c", (DL_FUNC) &semantic_token_delta_c, 2},
    {"semantic_token_range_c", (DL_FUNC) &semantic_token_range_c, 3},
    {"semantic_read_range_c", (DL_FUNC) &semantic_read_range_c, 4},
    {"range_line_bounds_c", (DL_FUNC) &range_line_bounds_c, 3},
    {"call_hierarchy_containers_c", (DL_FUNC) &call_hierarchy_containers_c, 2},
#if !defined(_WIN32)
    {"process_is_detached", (DL_FUNC) &process_is_detached},
#endif
    {NULL, NULL, 0}
};

void attribute_visible R_init_languageserver(DllInfo *dll) {
#ifdef _WIN32
    _setmode(_fileno(stdout), _O_BINARY);
#endif
    R_registerRoutines(dll, NULL, CallEntries, NULL, NULL);
    R_useDynamicSymbols(dll, FALSE);
}
