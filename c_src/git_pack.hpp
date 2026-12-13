//-----------------------------------------------------------------------------
// Packs without a git server: build a pack of the objects reachable from
// some commits and not from others, and index a received pack into the
// repository's object database.
//-----------------------------------------------------------------------------
#pragma once

#include <cstdio>
#include <git2/pack.h>
#include <git2/indexer.h>
#include <git2/odb.h>

// A list of hex oid binaries into oids. False on anything else.
static bool parse_oid_list(ErlNifEnv* env, ERL_NIF_TERM list, std::vector<git_oid>& out)
{
  ERL_NIF_TERM head;

  while (enif_get_list_cell(env, list, &head, &list)) {
    std::string str;
    git_oid     oid;
    if (!term_to_str(env, head, str) || git_oid_fromstr(&oid, str.c_str()) != GIT_OK)
      return false;
    out.push_back(oid);
  }
  return enif_is_empty_list(env, list);
}

// Write the objects reachable from Wants and not from Haves to a pack at Path.
// A have the repository does not hold is skipped: the receiver may have
// commits the sender never saw.
ERL_NIF_TERM lg2_pack_build(
  ErlNifEnv* env, git_repository* repo, ERL_NIF_TERM wants, ERL_NIF_TERM haves, std::string const& path)
{
  std::vector<git_oid> want_oids, have_oids;

  if (!parse_oid_list(env, wants, want_oids) || want_oids.empty()) [[unlikely]]
    return raise_badarg_exception(env, wants);
  if (!parse_oid_list(env, haves, have_oids)) [[unlikely]]
    return raise_badarg_exception(env, haves);

  SmartPtr<git_odb> odb(git_odb_free);
  if (git_repository_odb(&odb, repo) != GIT_OK) [[unlikely]]
    return make_git_error(env, "Could not open the object database");

  SmartPtr<git_revwalk> walk(git_revwalk_free);
  if (git_revwalk_new(&walk, repo) != GIT_OK) [[unlikely]]
    return make_git_error(env, "Could not create a revision walker");

  for (auto& oid : want_oids)
    if (git_revwalk_push(walk, &oid) != GIT_OK)
      return make_git_error(env, std::format("Cannot walk from {}", oid_to_str(oid)));

  for (auto& oid : have_oids) {
    if (!git_odb_exists(odb, &oid))
      continue;
    if (git_revwalk_hide(walk, &oid) != GIT_OK)
      return make_git_error(env, std::format("Cannot hide {}", oid_to_str(oid)));
  }

  SmartPtr<git_packbuilder> pb(git_packbuilder_free);
  if (git_packbuilder_new(&pb, repo) != GIT_OK) [[unlikely]]
    return make_git_error(env, "Could not create a pack builder");

  if (git_packbuilder_insert_walk(pb, walk) != GIT_OK)
    return make_git_error(env, "Could not add the commits to the pack");

  git_buf buf = GIT_BUF_INIT;
  ScopeCleanup free_buf([&buf]() { git_buf_dispose(&buf); });

  if (git_packbuilder_write_buf(&buf, pb) != GIT_OK)
    return make_git_error(env, "Could not write the pack");

  auto file = fopen(path.c_str(), "wb");
  if (!file)
    return make_error(env, std::format("Cannot open {}: {}", path, strerror(errno)));

  auto written = fwrite(buf.ptr, 1, buf.size, file);
  auto closed  = fclose(file);

  if (written != buf.size || closed != 0) {
    remove(path.c_str());
    return make_error(env, std::format("Cannot write {}", path));
  }

  ERL_NIF_TERM key = ATOM_OBJECTS;
  ERL_NIF_TERM val = enif_make_uint64(env, git_packbuilder_object_count(pb));
  ERL_NIF_TERM map;
  enif_make_map_from_arrays(env, &key, &val, 1, &map);
  return enif_make_tuple2(env, ATOM_OK, map);
}

// Index the pack at Path into the repository's objects/pack: the pack and its
// .idx. A pack that does not index leaves nothing there.
ERL_NIF_TERM lg2_pack_index(ErlNifEnv* env, git_repository* repo, std::string const& path)
{
  SmartPtr<git_odb> odb(git_odb_free);
  if (git_repository_odb(&odb, repo) != GIT_OK) [[unlikely]]
    return make_git_error(env, "Could not open the object database");

  auto pack_dir = std::string(git_repository_commondir(repo)) + "objects/pack";

  auto file = fopen(path.c_str(), "rb");
  if (!file)
    return make_error(env, std::format("Cannot open {}: {}", path, strerror(errno)));
  ScopeCleanup close_file([file]() { fclose(file); });

  git_indexer_options opts = GIT_INDEXER_OPTIONS_INIT;
  SmartPtr<git_indexer> idx(git_indexer_free);

  // The odb completes a thin pack from the repository's own objects.
  if (git_indexer_new(&idx, pack_dir.c_str(), 0, odb, &opts) != GIT_OK) [[unlikely]]
    return make_git_error(env, "Could not create an indexer");

  git_indexer_progress stats{};
  char chunk[65536];
  size_t n;

  while ((n = fread(chunk, 1, sizeof(chunk), file)) > 0)
    if (git_indexer_append(idx, chunk, n, &stats) != GIT_OK)
      return make_git_error(env, "Invalid pack");

  if (ferror(file))
    return make_error(env, std::format("Cannot read {}", path));

  if (git_indexer_commit(idx, &stats) != GIT_OK)
    return make_git_error(env, "Invalid pack");

  git_odb_refresh(odb);

  ERL_NIF_TERM keys[] = { ATOM_OBJECTS, ATOM_RECEIVED };
  ERL_NIF_TERM vals[] = {
    enif_make_uint(env, stats.indexed_objects),
    enif_make_uint(env, stats.received_objects),
  };
  ERL_NIF_TERM map;
  enif_make_map_from_arrays(env, keys, vals, 2, &map);
  return enif_make_tuple2(env, ATOM_OK, map);
}
