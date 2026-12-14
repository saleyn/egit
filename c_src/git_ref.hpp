//-----------------------------------------------------------------------------
// Set or delete a reference under refs/ directly, as `git update-ref` does:
// neither HEAD nor the index nor the working tree is touched.
//-----------------------------------------------------------------------------
#pragma once

#include <git2/refs.h>

// Only names under refs/: HEAD would be detached, and ORIG_HEAD and the like
// are not refs this module moves.
static bool is_refs_name(std::string const& name)
{
  return name.starts_with("refs/");
}

ERL_NIF_TERM lg2_ref_set(
  ErlNifEnv* env, git_repository* repo, std::string const& name, std::string const& oid_str, bool force)
{
  if (!is_refs_name(name))
    return make_error(env, std::format("Not a reference under refs/: {}", name));

  git_oid oid;
  if (oid_str.size() != GIT_OID_SHA1_HEXSIZE || git_oid_fromstr(&oid, oid_str.c_str()) != GIT_OK)
    return make_error(env, std::format("Invalid object id {}", oid_str));

  SmartPtr<git_reference> ref(git_reference_free);
  if (git_reference_create(&ref, repo, name.c_str(), &oid, force, nullptr) != GIT_OK)
    return make_git_error(env, std::format("Cannot set {}", name));

  return ATOM_OK;
}

ERL_NIF_TERM lg2_ref_delete(ErlNifEnv* env, git_repository* repo, std::string const& name)
{
  if (!is_refs_name(name))
    return make_error(env, std::format("Not a reference under refs/: {}", name));

  // git_reference_remove succeeds on a missing reference.
  SmartPtr<git_reference> ref(git_reference_free);
  if (git_reference_lookup(&ref, repo, name.c_str()) != GIT_OK)
    return make_git_error(env, std::format("Cannot find {}", name));

  if (git_reference_delete(ref) != GIT_OK)
    return make_git_error(env, std::format("Cannot delete {}", name));

  return ATOM_OK;
}
