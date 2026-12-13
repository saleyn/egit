#pragma once
//------------------------------------------------------------------------------
// What clone, fetch and push share beyond credentials (git_credentials.hpp):
// extra HTTP headers.
//------------------------------------------------------------------------------

#include <string>
#include <vector>

/**
 * The `headers` option, `[<<"Name: value">>, ...]`, as libgit2's
 * `custom_headers`. libgit2 only keeps the pointers for the duration of
 * the call: this owns the strings until then.
 *
 * libgit2 checks the headers themselves when it uses them: a malformed one,
 * or one it sets itself (Host, User-Agent, Content-Type...), fails the
 * operation with its message.
 */
struct CustomHeaders {
  std::vector<std::string> values;
  std::vector<char*>       ptrs;

  git_strarray array() {
    ptrs.clear();
    for (auto& v : values)
      ptrs.push_back(v.data());

    return git_strarray{
      .strings = ptrs.empty() ? nullptr : ptrs.data(),
      .count   = ptrs.size()
    };
  }
};

/**
 * Reads the `headers` option of `opts` into `out`. Options that are not a
 * map, or have no `headers`, have none. False when `headers` is not a list
 * of non-empty binaries.
 */
inline bool parse_headers(ErlNifEnv* env, ERL_NIF_TERM opts, CustomHeaders& out)
{
  ERL_NIF_TERM list;

  if (!opts || !enif_is_map(env, opts) || !enif_get_map_value(env, opts, ATOM_HEADERS, &list))
    return true;

  ERL_NIF_TERM head;
  ErlNifBinary bin;

  while (enif_get_list_cell(env, list, &head, &list)) {
    if (!enif_inspect_binary(env, head, &bin) || bin.size == 0)
      return false;
    out.values.push_back(bin_to_str(bin));
  }

  return enif_is_empty_list(env, list);
}
