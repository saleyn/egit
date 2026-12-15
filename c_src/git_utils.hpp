#pragma once

#include <atomic>
#include <cstdint>
#include <cstring>
#include <tuple>
#include <string>
#include <memory>
#include <type_traits>
#include <erl_nif.h>
#include "git_atoms.hpp"

#ifdef HAVE_SRCLOC
#include <source_location>
#endif

#if ERL_NIF_MAJOR_VERSION > 2 || (ERL_NIF_MAJOR_VERSION == 2 && ERL_NIF_MINOR_VERSION >= 17)
# define AM_ENCODING ERL_NIF_UTF8
#else
# define AM_ENCODING ERL_NIF_LATIN1
#endif

static ErlNifResourceType* GIT_REPO_RESOURCE;

// A repository opened by a NIF, owned by the Erlang resource that wraps it.
//
// The repository is closed when the process that opened it exits
// (resource_down), while other processes may still hold the resource. A NIF
// using the repository holds it open with RepoRef, so that closing never frees
// it under a running NIF: the last one to leave frees it, and later calls get
// {error, closed}.
struct GitRepoPtr {
  static GitRepoPtr* create(git_repository* p) {
    auto rp = static_cast<GitRepoPtr*>(enif_alloc_resource(GIT_REPO_RESOURCE, sizeof(GitRepoPtr)));

    #ifdef NIF_DEBUG
    fprintf(stderr, "=egit=> Allocated NIF resource %p (%p) [%d]\r\n", p, rp, __LINE__);
    #endif

    if (!rp) [[unlikely]]
      return nullptr;

    new (rp) GitRepoPtr(p);
    return rp;
  }

  ~GitRepoPtr() { free_repo(); }

  git_repository const* get() const { return m_ptr.load(); }
  git_repository*       get()       { return m_ptr.load(); }

  ERL_NIF_TERM to_enif_resource(ErlNifEnv* env) {
    ERL_NIF_TERM resource = enif_make_resource(env, (void*)this);

    #ifdef NIF_DEBUG
    fprintf(stderr, "=egit=> Moved repo ownership %p [%d]\r\n", this, __LINE__);
    #endif

    enif_release_resource((void*)this); // Grant ownership to the resource
    return resource;
  }

  // The owner exited: no NIF may use the repository from now on. It is freed
  // here if no NIF is using it, or else by the last one to leave.
  void close() {
    if ((m_state.fetch_or(CLOSED) & ~CLOSED) == 0)
      free_repo();
  }

  // A NIF starts using the repository: false if it is closed.
  bool enter() {
    if (m_state.fetch_add(1) & CLOSED) [[unlikely]] {
      leave();
      return false;
    }
    return true;
  }

  // A NIF is done with the repository.
  void leave() {
    if (m_state.fetch_sub(1) == (CLOSED | 1))
      free_repo();
  }

private:
  GitRepoPtr(git_repository* p) : m_ptr(p) {}

  // Frees the repository once, whichever of close(), leave() and the
  // destructor gets there first.
  void free_repo() {
    if (auto p = m_ptr.exchange(nullptr)) {
      #ifdef NIF_DEBUG
      fprintf(stderr, "=egit=> Releasing repository pointer %p (%p) [%d]\r\n", p, this, __LINE__);
      #endif
      git_repository_free(p);
    }
  }

  static constexpr uint32_t CLOSED = 1u << 31;

  std::atomic<git_repository*> m_ptr;
  std::atomic<uint32_t>        m_state{0};  // CLOSED, and the NIFs using it
};

/*
#define SMART_PTR(var, deleter) \
  std::unique_ptr<std::remove_pointer<decltype(var)>::type, void(*)(decltype(var))> p ## var(var, deleter)
*/

template <typename T>
struct SmartPtr {
  using type = T;
  typedef void(*Deleter)(T*);

  explicit SmartPtr(Deleter del, T* p = nullptr) : m_ptr(p), m_del(del) {
    assert(m_del);
  }

  ~SmartPtr() {
    if (m_ptr) { m_del(m_ptr); m_ptr = nullptr; }
  }

  T**      operator&()        { return &m_ptr; }
  T&       operator*()        { assert(m_ptr); return *m_ptr; }
  T const* operator->() const { return m_ptr;  }
  T*       operator->()       { return m_ptr;  }
  bool     operator!()  const { return m_ptr == nullptr; }

  // Cast operator
  operator const T*()   const { return (const T*)m_ptr;  }
  operator T*()         const { return m_ptr;            }
  operator bool()       const { return m_ptr != nullptr; }

  T const* get()        const { return m_ptr; }
  T*       get()              { return m_ptr; }

  // Release ownership
  T*       release()          { auto p = m_ptr; m_ptr = nullptr; return p; }

  void     swap(SmartPtr<T>& src) { std::swap(m_ptr, src.m_ptr); }

  template <typename U>
  U cast() { return reinterpret_cast<U>(m_ptr); }
private:
  T*      m_ptr;
  Deleter m_del;
};

struct GitStrArray {
  GitStrArray() : m_array{} {}
  ~GitStrArray() { if (m_array.strings) git_strarray_dispose(&m_array); }

  git_strarray*       operator&()        { return &m_array; }
  git_strarray&       operator*()        { return m_array;  }
  git_strarray const* operator->() const { return &m_array; }
  git_strarray*       operator->()       { return &m_array; }
  bool                operator!()  const { return m_array.strings == nullptr; }

  git_strarray const* get()        const { return &m_array; }
  git_strarray*       get()              { return &m_array; }

  // Cast operator
  operator const git_strarray*()   const { return &m_array; }
  operator bool()        const { return !this->operator!(); }

  size_t   size()        const { return m_array.count; }

  const char* operator[](size_t idx) const { return m_array.strings[idx]; }
private:
  git_strarray m_array;
};


template <typename T>
struct ScopeCleanup {
  ScopeCleanup(T fun) : m_fun(fun) {}
  ~ScopeCleanup() { m_fun(); }
private:
  T m_fun;
};

inline std::tuple<ERL_NIF_TERM, unsigned char*>
make_binary(ErlNifEnv* env, size_t size)
{
  ERL_NIF_TERM term;
  auto   p = enif_make_new_binary(env, size, &term);
  return std::make_tuple(term, p);
}

inline ERL_NIF_TERM make_binary(ErlNifEnv* env, std::string_view const& str)
{
  auto [term, p] = make_binary(env, str.length());
  memcpy(p, str.data(), str.length());
  return term;
}

inline bool term_to_str(ErlNifEnv* env, ERL_NIF_TERM term, std::string& out, bool prohibit_empty = true) {
  ErlNifBinary bin;
  if (!enif_inspect_binary(env, term, &bin) || (prohibit_empty && bin.size == 0))
    return false;
  out = std::string((const char*)bin.data, bin.size);
  return true;
}

inline std::string bin_to_str(ErlNifBinary const& bin) {
  return std::string((const char*)bin.data, bin.size);
}

inline ERL_NIF_TERM oid_to_bin_term(ErlNifEnv* env, git_oid const* oid, int abbrev = GIT_OID_SHA1_HEXSIZE)
{
  assert(abbrev <= GIT_OID_SHA1_HEXSIZE);
  char buf[GIT_OID_SHA1_HEXSIZE+1];
  git_oid_tostr(buf, abbrev+1, oid);
  return make_binary(env, std::string_view(buf, abbrev));
}

inline std::string oid_to_str(git_oid const& oid, int abbrev = GIT_OID_SHA1_HEXSIZE)
{
  auto out = std::string(abbrev, '\0');
  git_oid_tostr(out.data(), abbrev+1, &oid);
  return out;
}

inline std::string oid_to_str(git_oid const* oid, int abbrev = GIT_OID_SHA1_HEXSIZE) {
  return oid_to_str(*oid, abbrev);
}

inline std::string oid_to_str(git_object const* oid, int abbrev = GIT_OID_SHA1_HEXSIZE) {
  return oid_to_str(git_object_id(oid), abbrev);
}

// A full hex object id: exactly GIT_OID_SHA1_HEXSIZE hex characters.
// git_oid_fromstr() reads the first 40 characters and ignores the rest, so a
// longer string would be cut short rather than refused.
inline bool str_to_oid(std::string const& str, git_oid& oid) {
  if (str.size() != GIT_OID_SHA1_HEXSIZE)
    return false;
#ifdef GIT_EXPERIMENTAL_SHA256
  return git_oid_fromstrn(&oid, str.data(), str.size(), GIT_OID_SHA1) == GIT_OK;
#else
  return git_oid_fromstrn(&oid, str.data(), str.size()) == GIT_OK;
#endif
}

inline std::string atom_to_str(ErlNifEnv* env, ERL_NIF_TERM atom) {
  unsigned int len;
  if (!enif_get_atom_length(env, atom, &len, AM_ENCODING))
    return "<bad-atom-len>";
  std::string s(len, '\0');
  if (!enif_get_atom(env, atom, s.data(), len+1, AM_ENCODING)) [[unlikely]]
    return std::format("<bad-atom:{}>", atom);
  return s;
}

#ifdef HAVE_SRCLOC
// The file name without its directories. Not basename(3): glibc and bionic
// declare a GNU one in <string.h>, Darwin only the POSIX one in <libgen.h>,
// which takes a non-const char*.
inline const char* src_file_name(const char* path)
{
  const char* slash = strrchr(path, '/');
  return slash ? slash + 1 : path;
}

inline ERL_NIF_TERM src_info(ErlNifEnv* env, const std::source_location& loc)
{
  char buf[128];
  snprintf(buf, sizeof(buf), "%s:%d", src_file_name(loc.file_name()), loc.line());
  return make_binary(env, buf);
}
#endif

inline ERL_NIF_TERM fmt_git_error(ErlNifEnv* env, std::string const& pfx
#ifdef HAVE_SRCLOC
  , const std::source_location& loc
#endif
)
{
  char        buf[256];
  const char* delim = "";
  const char* err   = "";

  if (git_error_last())
    err = git_error_last()->message;

  if (git_error_last() && !pfx.empty())
    delim = ": ";

#ifdef HAVE_SRCLOC
  snprintf(buf, sizeof(buf), "%s%s%s [%s:%d]", pfx.c_str(), delim, err, src_file_name(loc.file_name()), loc.line());
#else
  snprintf(buf, sizeof(buf), "%s%s%s", pfx.c_str(), delim, err);
#endif
  return make_binary(env, buf);
}

inline ERL_NIF_TERM raise_git_exception(ErlNifEnv* env, std::string const& pfx
#ifdef HAVE_SRCLOC
  , const std::source_location loc = std::source_location::current()
#endif
)
{
  return enif_raise_exception(env, fmt_git_error(env, pfx
#ifdef HAVE_SRCLOC
  , loc
#endif
  ));
}

inline ERL_NIF_TERM raise_badarg_exception(ErlNifEnv* env, ERL_NIF_TERM err
#ifdef HAVE_SRCLOC
  , const std::source_location loc = std::source_location::current()
#endif
)
{
#ifdef HAVE_SRCLOC
  return enif_raise_exception(env, enif_make_tuple3(env, ATOM_BADARG, err, src_info(env, loc)));
#else
  return enif_raise_exception(env, enif_make_tuple2(env, ATOM_BADARG, err));
#endif
}

inline ERL_NIF_TERM make_git_error(ErlNifEnv* env, std::string const& pfx
#ifdef HAVE_SRCLOC
  , const std::source_location loc = std::source_location::current()
#endif
)
{
  return enif_make_tuple2(env, ATOM_ERROR, fmt_git_error(env, pfx
#ifdef HAVE_SRCLOC
  , loc
#endif
  ));
}

inline ERL_NIF_TERM make_error(ErlNifEnv* env, std::string_view const& err)
{
  return enif_make_tuple2(env, ATOM_ERROR, make_binary(env, err));
}

inline ERL_NIF_TERM make_error(ErlNifEnv* env, ERL_NIF_TERM err)
{
  return enif_make_tuple2(env, ATOM_ERROR, err);
}

template <typename T>
inline bool parse_if(ErlNifEnv*, ERL_NIF_TERM match_term, const ERL_NIF_TERM kv[], T& val);

template <>
inline bool parse_if(ErlNifEnv* env, ERL_NIF_TERM match_term, const ERL_NIF_TERM kv[], std::string& val)
{
  ErlNifBinary bin;
  auto res = enif_is_identical(kv[0], match_term) && enif_inspect_binary(env, kv[1], &bin);
  if (res) val = bin_to_str(bin);
  return res;
}

template <typename T>
requires std::is_integral<T>::value
bool parse_if(ErlNifEnv* env, ERL_NIF_TERM match_term, const ERL_NIF_TERM kv[], T& val)
{
  long v;
  auto res = enif_is_identical(kv[0], match_term) && enif_get_long(env, kv[1], &v);
  if (res) val = T(v);
  return res;
}

bool parse_atom_if(ErlNifEnv* env, ERL_NIF_TERM match_term, const ERL_NIF_TERM kv[], ERL_NIF_TERM& val)
{
  auto res = enif_is_identical(kv[0], match_term) && enif_is_atom(env, kv[1]);
  if (res) val = kv[1];
  return res;
}

inline ERL_NIF_TERM make_list(ErlNifEnv* env, std::vector<ERL_NIF_TERM>& v) {
  return v.empty() ? enif_make_list(env, 0)
                   : enif_make_list_from_array(env, &v.front(), v.size());
}

// Holds a repository open for the duration of a NIF call. False when the
// term is not a repository (error() raises badarg) or when the repository was
// closed (error() is {error, closed}).
class RepoRef {
public:
  RepoRef() = default;
  RepoRef(ErlNifEnv* env, ERL_NIF_TERM term) { acquire(env, term); }
  RepoRef(RepoRef const&) = delete;
  RepoRef& operator=(RepoRef const&) = delete;
  ~RepoRef() { if (m_repo) m_repo->leave(); }

  bool acquire(ErlNifEnv* env, ERL_NIF_TERM term) {
    GitRepoPtr* rp;
    if (!enif_get_resource(env, term, GIT_REPO_RESOURCE, (void**)&rp)) [[unlikely]]
      m_error = enif_make_badarg(env);
    else if (!rp->enter()) [[unlikely]]
      m_error = make_error(env, ATOM_CLOSED);
    else
      m_repo = rp;
    return m_repo;
  }

  explicit operator bool() const { return m_repo; }
  GitRepoPtr* operator->()       { return m_repo; }
  ERL_NIF_TERM error()     const { return m_error; }

private:
  GitRepoPtr*  m_repo  = nullptr;
  ERL_NIF_TERM m_error = 0;
};
