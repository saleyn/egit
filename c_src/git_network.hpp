#pragma once
//------------------------------------------------------------------------------
// What clone, fetch and push share beyond credentials (git_credentials.hpp):
// extra HTTP headers, transfer progress sent to a process, and what a push
// reports per ref.
//------------------------------------------------------------------------------

#include <chrono>
#include <cstdint>
#include <string>
#include <string_view>
#include <utility>
#include <vector>

// The `headers` option, `[<<"Name: value">>, ...]`, as libgit2's
// `custom_headers`. libgit2 only keeps the pointers for the duration of
// the call: this owns the strings until then.
//
// libgit2 checks the headers themselves when it uses them: a malformed one,
// or one it sets itself (Host, User-Agent, Content-Type...), fails the
// operation with its message.
//
// libgit2 sends the custom headers on every request, to whichever host a
// redirect leads, and by default follows a redirect to another host on the
// initial request (GIT_REMOTE_REDIRECT_INITIAL). A header such as a bearer
// token would then reach that host: with headers, `apply` follows no redirect
// off the host (GIT_REMOTE_REDIRECT_NONE). libgit2 compares host names only,
// so a redirect to another port of the same host is still followed.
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

  // Sets the headers on fetch or push options, and with any, no off-site
  // redirect.
  template <typename Options>
  void apply(Options& opts)
  {
    opts.custom_headers = array();
    if (!values.empty())
      opts.follow_redirects = GIT_REMOTE_REDIRECT_NONE;
  }
};

// Reads the `headers` option of `opts` into `out`. Options that are not a
// map, or have no `headers`, have none. False when `headers` is not a list
// of non-empty binaries, or when one holds a CR, LF or NUL: libgit2 writes
// each header as it is, so a value taken from elsewhere could otherwise add
// headers, or end the request's header block.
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
    for (size_t i = 0; i < bin.size; ++i)
      if (bin.data[i] == '\r' || bin.data[i] == '\n' || bin.data[i] == '\0')
        return false;
    out.values.push_back(bin_to_str(bin));
  }

  return enif_is_empty_list(env, list);
}

// The `progress` option, `{Pid, Ref}`: how far a transfer is, sent to `Pid`
// while the operation runs as
// `{egit_progress, Ref, fetch | push, #{done => N, total => N, bytes => N}}`.
// Without the option nothing is installed and nothing is sent.
//
// libgit2 calls the callbacks on the thread running the NIF, many times a
// second on a fast transfer: an update is sent at most every `INTERVAL`,
// except the first and the one completing the transfer (`done == total`),
// and `flush()` sends the last one if it was held back. An update equal to
// the last one sent (the indexer resolving deltas after the last object
// arrived) is not sent again.
//
// The message is built in its own environment (`enif_alloc_env`), cleared
// after each send; `Ref` is copied into it from the NIF's environment, which
// outlives the operation. The callbacks never block and always return 0: a
// non-zero return would abort the transfer.
class TransferProgress {
public:
  using clock = std::chrono::steady_clock;
  static constexpr auto INTERVAL = std::chrono::milliseconds(100);

  explicit TransferProgress(ERL_NIF_TERM kind) : m_kind(kind) {}
  ~TransferProgress() { if (m_msg_env) enif_free_env(m_msg_env); }

  TransferProgress(const TransferProgress&)            = delete;
  TransferProgress& operator=(const TransferProgress&) = delete;

  // Reads the `progress` option of `opts`. Options that are not a map, or
  // have no `progress`, leave it inactive. False when `progress` is not a
  // `{Pid, Ref}` tuple with a local pid.
  bool parse(ErlNifEnv* env, ERL_NIF_TERM opts)
  {
    ERL_NIF_TERM        value;
    int                 arity;
    const ERL_NIF_TERM* tuple;

    if (!opts || !enif_is_map(env, opts) || !enif_get_map_value(env, opts, ATOM_PROGRESS, &value))
      return true;

    if (!enif_get_tuple(env, value, &arity, &tuple) || arity != 2 ||
        !enif_get_local_pid(env, tuple[0], &m_pid))
      return false;

    m_caller_env = env;
    m_ref        = tuple[1];
    m_msg_env    = enif_alloc_env();
    return m_msg_env != nullptr;
  }

  bool active() const { return m_msg_env != nullptr; }

  // Clone and fetch: `transfer_progress`, with this as the payload.
  void install_fetch(git_remote_callbacks& callbacks)
  {
    if (!active())
      return;
    callbacks.transfer_progress = fetch_progress;
    callbacks.payload           = this;
  }

  static int fetch_progress(const git_indexer_progress* stats, void* payload)
  {
    static_cast<TransferProgress*>(payload)->update(
      stats->received_objects, stats->total_objects, stats->received_bytes);
    return 0;
  }

  void update(uint64_t done, uint64_t total, uint64_t bytes)
  {
    m_latest = {done, total, bytes};

    if (m_sent && m_latest == m_last)
      return;

    auto now      = clock::now();
    bool complete = total > 0 && done == total;

    if (!m_sent || complete || now - m_last_time >= INTERVAL)
      send(now);
  }

  // Sends the last update if it was held back.
  void flush()
  {
    // The first update is always sent: a difference is one held back.
    if (active() && !(m_latest == m_last))
      send(clock::now());
  }

private:
  struct Counts {
    uint64_t done = 0, total = 0, bytes = 0;
    bool operator==(const Counts&) const = default;
  };

  void send(clock::time_point now)
  {
    ERL_NIF_TERM keys[] = {ATOM_DONE, ATOM_TOTAL, ATOM_BYTES};
    ERL_NIF_TERM vals[] = {
      enif_make_uint64(m_msg_env, m_latest.done),
      enif_make_uint64(m_msg_env, m_latest.total),
      enif_make_uint64(m_msg_env, m_latest.bytes)
    };
    ERL_NIF_TERM counts;
    enif_make_map_from_arrays(m_msg_env, keys, vals, 3, &counts);

    ERL_NIF_TERM msg = enif_make_tuple4(m_msg_env, ATOM_EGIT_PROGRESS,
                                        enif_make_copy(m_msg_env, m_ref), m_kind, counts);

    // A dead receiver is not the transfer's concern.
    enif_send(m_caller_env, &m_pid, m_msg_env, msg);
    enif_clear_env(m_msg_env);

    m_last      = m_latest;
    m_last_time = now;
    m_sent      = true;
  }

  ERL_NIF_TERM      m_kind;
  ErlNifEnv*        m_caller_env = nullptr;
  ErlNifEnv*        m_msg_env    = nullptr;
  ErlNifPid         m_pid{};
  ERL_NIF_TERM      m_ref        = 0;
  Counts            m_latest, m_last;
  clock::time_point m_last_time;
  bool              m_sent       = false;
};

// What a push reports, through its callbacks' payload: the refs the server
// refused, with its reason (`ng <ref> <reason>` in its report-status), and
// the text it sent on the side band, its `remote:` lines (a pre-receive
// hook's message, for instance): the last MAX_PROGRESS bytes of it, since a
// hook may print any amount, and what it prints last is why it refused.
//
// libgit2's git_remote_push succeeds when the server refuses refs: only the
// push_update_reference callback tells.
struct PushReport {
  static constexpr size_t MAX_PROGRESS = 64 * 1024;

  std::vector<std::pair<std::string, std::string>> rejected;
  std::string                                      progress;
  // The `progress` option, if given: the payload is this report, so the
  // push's transfer progress goes through it.
  TransferProgress*                                transfer = nullptr;

  static int update_reference(const char* refname, const char* status, void* payload)
  {
    if (status)
      static_cast<PushReport*>(payload)->rejected.emplace_back(refname, status);
    return 0;
  }

  static int sideband_progress(const char* str, int len, void* payload)
  {
    auto report = static_cast<PushReport*>(payload);
    report->progress.append(str, len);
    // At twice the limit, not at each call: a trim moves what it keeps.
    if (report->progress.size() > 2 * MAX_PROGRESS)
      report->trim();
    return 0;
  }

  // Drops the oldest text over the limit, up to the end of a line. A last
  // line longer than the limit is cut.
  void trim()
  {
    if (progress.size() <= MAX_PROGRESS)
      return;
    auto drop = progress.size() - MAX_PROGRESS;
    auto end  = progress.find('\n', drop - 1);
    progress.erase(0, end == std::string::npos || end + 1 == progress.size() ? drop : end + 1);
  }

  static int push_transfer_progress(unsigned int current, unsigned int total, size_t bytes,
                                    void* payload)
  {
    static_cast<PushReport*>(payload)->transfer->update(current, total, bytes);
    return 0;
  }

  void install(git_remote_callbacks& callbacks, TransferProgress& progress)
  {
    callbacks.push_update_reference = update_reference;
    callbacks.sideband_progress     = sideband_progress;
    callbacks.payload               = this;

    if (progress.active()) {
      transfer                         = &progress;
      callbacks.push_transfer_progress = push_transfer_progress;
    }
  }

  // The side band's lines, as a terminal would show them: a `\r` (progress
  // redrawn in place) keeps only what follows it; trailing blanks (git pads
  // its lines) and empty lines are dropped.
  std::vector<std::string> lines() const
  {
    std::vector<std::string> out;
    std::string_view text(progress);

    while (!text.empty()) {
      auto end  = text.find('\n');
      auto line = text.substr(0, end);
      text      = end == std::string_view::npos ? std::string_view() : text.substr(end + 1);

      if (auto cr = line.find_last_of('\r'); cr != std::string_view::npos) {
        // "...\r" ending a line: what was drawn before it.
        if (cr + 1 == line.size()) {
          line = line.substr(0, cr);
          cr   = line.find_last_of('\r');
        }
        if (cr != std::string_view::npos)
          line = line.substr(cr + 1);
      }

      auto last = line.find_last_not_of(" \t");
      if (last != std::string_view::npos)
        out.emplace_back(line.substr(0, last + 1));
    }

    return out;
  }

  // `{error, {rejected, [{Ref, Reason}], [Line]}}`
  ERL_NIF_TERM rejection(ErlNifEnv* env)
  {
    trim();
    std::vector<ERL_NIF_TERM> refs, messages;

    for (auto& [ref, reason] : rejected)
      refs.push_back(enif_make_tuple2(env, make_binary(env, ref), make_binary(env, reason)));

    for (auto& line : lines())
      messages.push_back(make_binary(env, line));

    return make_error(env, enif_make_tuple3(env, ATOM_REJECTED,
                                            make_list(env, refs), make_list(env, messages)));
  }
};
