//-----------------------------------------------------------------------------
// libgit2 "cherry-pick" - apply a single commit to current branch
//-----------------------------------------------------------------------------
#pragma once

#include <git2/cherrypick.h>

ERL_NIF_TERM lg2_cherry_pick(ErlNifEnv* env, git_repository* repo, std::string const& commit_oid_str)
{
  git_oid commit_oid;
  if (git_oid_fromstr(&commit_oid, commit_oid_str.c_str()) != GIT_OK)
    return make_git_error(env, std::format("Invalid commit OID: {}", commit_oid_str));

  SmartPtr<git_commit> commit(git_commit_free);
  if (git_commit_lookup(&commit, repo, &commit_oid) != GIT_OK)
    return make_git_error(env, std::format("Failed to lookup commit {}", commit_oid_str));

  SmartPtr<git_index> index(git_index_free);
  if (git_repository_index(&index, repo) != GIT_OK) [[unlikely]]
    return make_git_error(env, "Could not open repository index");

  if (git_index_read(index, 0) != GIT_OK) [[unlikely]]
    return make_git_error(env, "Could not read repository index");

  // As git does, refuse while the index has unmerged entries (an unfinished
  // merge or cherry-pick). git_cherrypick refuses them only at its checkout,
  // after writing MERGE_MSG and CHERRY_PICK_HEAD, and its cleanup then
  // deletes MERGE_MSG: the unfinished merge's message would be lost.
  if (git_index_has_conflicts(index))
    return make_error(env, "Cherry-pick not possible: the index has unmerged entries");

  git_cherrypick_options options = GIT_CHERRYPICK_OPTIONS_INIT;

  if (git_cherrypick(repo, commit, &options) != GIT_OK)
    return make_git_error(env, "Failed to cherry-pick commit");

  // A conflict is not an error of git_cherrypick: it is left in the index,
  // the repository's own, which git_cherrypick updated.

  if (!git_index_has_conflicts(index))
    return ATOM_OK;

  // One path per conflict, not one per stage.
  std::vector<ERL_NIF_TERM> conflicts;
  SmartPtr<git_index_conflict_iterator> it(git_index_conflict_iterator_free);
  if (git_index_conflict_iterator_new(&it, index) != GIT_OK) [[unlikely]]
    return make_git_error(env, "Could not list the conflicts");

  const git_index_entry* ancestor;
  const git_index_entry* ours;
  const git_index_entry* theirs;
  while (git_index_conflict_next(&ancestor, &ours, &theirs, it) == GIT_OK) {
    auto entry = ours ? ours : theirs ? theirs : ancestor;
    conflicts.push_back(make_binary(env, std::string_view(entry->path)));
  }

  return enif_make_tuple2(env, ATOM_CONFLICT, make_list(env, conflicts));
}
