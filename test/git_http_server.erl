%%% A git smart HTTP server for the tests: `git http-backend' run as a CGI
%%% for each request, behind a minimal HTTP/1.1 listener on 127.0.0.1.
%%%
%%% Serves the repositories under `Root' as `/<name>'. Each request's headers
%%% are sent to the process that started the server, as
%%% `{git_http, Method, Path, Headers}' (`Headers' a map, names lowercase),
%%% before the request is served. One request per connection
%%% (`Connection: close').
%%%
%%% Started with `#{redirect => BaseUrl}', it serves nothing and answers each
%%% request with a 302 to `BaseUrl' followed by the request's path, reporting
%%% the request as `{git_http_redirect, Method, Path, Headers}'.
%%%
%%% The request body, read whole (by `Content-Length' or chunked), is written
%%% to a file that is the CGI's stdin: a port cannot close its stdin while
%%% reading its stdout.
-module(git_http_server).

-export([start/1, start/2, stop/1]).

%% Starts serving `Root'; returns `{Port, Server}'.
-spec start(file:filename()) -> {inet:port_number(), pid()}.
start(Root) ->
  start(Root, #{}).

-spec start(file:filename(), #{redirect => string()}) -> {inet:port_number(), pid()}.
start(Root, Opts) ->
  Owner = self(),
  Server = spawn(fun() ->
    {ok, L} = gen_tcp:listen(0, [binary, {active, false}, {reuseaddr, true},
                                 {ip, {127,0,0,1}}]),
    {ok, Port} = inet:port(L),
    Owner ! {self(), Port},
    accept(L, {Root, Opts}, Owner)
  end),
  receive {Server, Port} -> {Port, Server} end.

-spec stop(pid()) -> ok.
stop(Server) ->
  exit(Server, kill),
  ok.

accept(L, Root, Owner) ->
  {ok, S} = gen_tcp:accept(L),
  Pid = spawn(fun() -> receive go -> serve(S, Root, Owner) end end),
  ok  = gen_tcp:controlling_process(S, Pid),
  Pid ! go,
  accept(L, Root, Owner).

serve(S, {Root, Opts}, Owner) ->
  ok = inet:setopts(S, [{packet, http_bin}]),
  {ok, {http_request, Method, {abs_path, Target}, _}} = gen_tcp:recv(S, 0),
  Headers = read_headers(S, #{}),
  ok = inet:setopts(S, [{packet, raw}]),
  Body = read_body(S, Headers),
  {Status, RespHeaders, Resp} =
    case Opts of
      #{redirect := Base} ->
        Owner ! {git_http_redirect, Method, Target, Headers},
        {<<"302 Found">>, [{<<"Location">>, [Base, Target]}], <<>>};
      #{} ->
        Owner ! {git_http, Method, Target, Headers},
        cgi(Root, Method, Target, Headers, Body)
    end,
  gen_tcp:send(S, [<<"HTTP/1.1 ">>, Status, <<"\r\n">>,
                   [[K, <<": ">>, V, <<"\r\n">>] || {K, V} <- RespHeaders],
                   <<"Content-Length: ">>, integer_to_binary(byte_size(Resp)),
                   <<"\r\nConnection: close\r\n\r\n">>, Resp]),
  gen_tcp:close(S).

read_headers(S, Acc) ->
  case gen_tcp:recv(S, 0) of
    {ok, {http_header, _, Name, _, Value}} ->
      read_headers(S, Acc#{string:lowercase(to_bin(Name)) => Value});
    {ok, http_eoh} ->
      Acc
  end.

read_body(S, #{<<"content-length">> := Len}) ->
  case binary_to_integer(Len) of
    0 -> <<>>;
    N -> {ok, Body} = gen_tcp:recv(S, N), Body
  end;
read_body(S, #{<<"transfer-encoding">> := <<"chunked">>}) ->
  chunks(S, <<>>, []);
read_body(_S, _Headers) ->
  <<>>.

%% `<hex size>\r\n<data>\r\n'..., ending with a zero size.
chunks(S, Buf, Acc) ->
  case binary:split(Buf, <<"\r\n">>) of
    [SizeLine, Rest] ->
      [Hex | _] = binary:split(SizeLine, <<";">>),
      case binary_to_integer(string:trim(Hex), 16) of
        0 ->
          iolist_to_binary(lists:reverse(Acc));
        Size ->
          <<Data:Size/binary, "\r\n", Rest1/binary>> = fill(S, Rest, Size + 2),
          chunks(S, Rest1, [Data | Acc])
      end;
    [_Incomplete] ->
      {ok, More} = gen_tcp:recv(S, 0),
      chunks(S, <<Buf/binary, More/binary>>, Acc)
  end.

fill(_S, Buf, Size) when byte_size(Buf) >= Size -> Buf;
fill(S, Buf, Size) ->
  {ok, More} = gen_tcp:recv(S, 0),
  fill(S, <<Buf/binary, More/binary>>, Size).

cgi(Root, Method, Target, Headers, Body) ->
  {Path, Query} = case binary:split(Target, <<"?">>) of
                    [P, Q] -> {P, Q};
                    [P]    -> {P, <<>>}
                  end,
  Stdin = filename:join(Root, "request-" ++ integer_to_list(erlang:unique_integer([positive]))),
  ok    = file:write_file(Stdin, Body),
  Env   = [{"GIT_PROJECT_ROOT",    Root},
           {"GIT_HTTP_EXPORT_ALL", "1"},
           {"REQUEST_METHOD",      str(Method)},
           {"PATH_INFO",           str(Path)},
           {"QUERY_STRING",        str(Query)},
           {"CONTENT_TYPE",        str(maps:get(<<"content-type">>, Headers, <<>>))},
           {"CONTENT_LENGTH",      integer_to_list(byte_size(Body))},
           {"GIT_PROTOCOL",        str(maps:get(<<"git-protocol">>, Headers, <<>>))},
           {"REMOTE_ADDR",         "127.0.0.1"}],
  Port  = open_port({spawn_executable, os:find_executable("sh")},
                    [{args, ["-c", "exec git http-backend < \"$0\"", Stdin]},
                     {env, Env}, binary, exit_status, use_stdio]),
  {Output, 0} = collect(Port, []),
  ok = file:delete(Stdin),
  [Head, Resp] = binary:split(Output, [<<"\r\n\r\n">>, <<"\n\n">>]),
  RespHeaders = [list_to_tuple(binary:split(Line, <<": ">>))
                 || Line <- binary:split(Head, [<<"\r\n">>, <<"\n">>], [global, trim_all])],
  case lists:keytake(<<"Status">>, 1, RespHeaders) of
    {value, {_, Status}, Rest} -> {Status, Rest, Resp};
    false                      -> {<<"200 OK">>, RespHeaders, Resp}
  end.

collect(Port, Acc) ->
  receive
    {Port, {data, Data}}        -> collect(Port, [Data | Acc]);
    {Port, {exit_status, Code}} -> {iolist_to_binary(lists:reverse(Acc)), Code}
  end.

to_bin(A) when is_atom(A) -> atom_to_binary(A);
to_bin(B) -> B.

str(A) when is_atom(A) -> atom_to_list(A);
str(B) -> binary_to_list(B).
