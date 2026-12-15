-module(git_network).
-moduledoc """
Whether the network can be used now, and how to wait until it can.

Some platforms cut an application off the network at times, as phones do with
an application in the background. An operation that fails then is better run
again later than reported as failed. An application on such a platform
implements this behaviour, and names its module in egit's environment:

```erlang
{egit, [{network, my_network}]}
```

When a network operation of `m:git_repo` cannot resolve or reach its host, the
process running it calls `c:available/0`:

- `true`: the failure is reported, `{error, {network, Message}}`.
- `false`: the operation is put on hold, and its caller told `deferred`. The
  same process then calls `c:await/0`, and runs the operation again when it
  returns `ok`.

Both are called in a process of the operation's own, which nothing else waits
for and which may receive any message: `c:await/0` can block for as long as it
takes. That process is killed if the repository is closed.

Without a module, the network is always available: every failure is reported.
""".

-export([available/0, await/0]).

-doc "Whether a network operation can be expected to work now.".
-callback available() -> boolean().

-doc """
Returns `ok` once the network is available, however long that takes, or
`{error, Reason}` if it can't tell when that will be: the operation's failure is
then reported.

If the platform says that the network is back a little before it works, wait
for that too: the operation is run again as soon as this returns.
""".
-callback await() -> ok | {error, term()}.

-doc false.
-spec available() -> boolean().
available() ->
  case application:get_env(egit, network) of
    {ok, Module} when Module =/= nil -> Module:available();
    _                                -> true
  end.

-doc false.
-spec await() -> ok | {error, term()}.
await() ->
  case application:get_env(egit, network) of
    {ok, Module} when Module =/= nil -> Module:await();
    _                                -> ok
  end.
