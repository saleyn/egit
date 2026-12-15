//-----------------------------------------------------------------------------
// Linked worktrees, as `git worktree add <path> <branch>`: a second working
// tree of the repository with another local branch checked out.
//-----------------------------------------------------------------------------
#pragma once

#include <git2/worktree.h>

ERL_NIF_TERM lg2_worktree_add(
  ErlNifEnv* env, git_repository* repo, std::string const& name, std::string const& path,
  std::string const& branch)
{
  SmartPtr<git_reference> ref(git_reference_free);
  if (git_branch_lookup(&ref, repo, branch.c_str(), GIT_BRANCH_LOCAL) != GIT_OK)
    return make_git_error(env, std::format("Cannot find branch {}", branch));

  git_worktree_add_options opts = GIT_WORKTREE_ADD_OPTIONS_INIT;
  opts.ref = ref.get();

  SmartPtr<git_worktree> wt(git_worktree_free);
  if (git_worktree_add(&wt, repo, name.c_str(), path.c_str(), &opts) != GIT_OK)
    return make_git_error(env, std::format("Cannot add worktree {} at {}", name, path));

  return ATOM_OK;
}
