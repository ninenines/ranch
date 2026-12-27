%% Copyright (c) Loïc Hoguin <essen@ninenines.eu>
%%
%% Permission to use, copy, modify, and/or distribute this software for any
%% purpose with or without fee is hereby granted, provided that the above
%% copyright notice and this permission notice appear in all copies.
%%
%% THE SOFTWARE IS PROVIDED "AS IS" AND THE AUTHOR DISCLAIMS ALL WARRANTIES
%% WITH REGARD TO THIS SOFTWARE INCLUDING ALL IMPLIED WARRANTIES OF
%% MERCHANTABILITY AND FITNESS. IN NO EVENT SHALL THE AUTHOR BE LIABLE FOR
%% ANY SPECIAL, DIRECT, INDIRECT, OR CONSEQUENTIAL DAMAGES OR ANY DAMAGES
%% WHATSOEVER RESULTING FROM LOSS OF USE, DATA OR PROFITS, WHETHER IN AN
%% ACTION OF CONTRACT, NEGLIGENCE OR OTHER TORTIOUS ACTION, ARISING OUT OF
%% OR IN CONNECTION WITH THE USE OR PERFORMANCE OF THIS SOFTWARE.

-module(perf_protocol).
-behaviour(ranch_protocol).

-export([start_link/3]).
-export([init/3]).

start_link(Ref, Transport, Opts) ->
	Pid = spawn_link(?MODULE, init, [Ref, Transport, Opts]),
	{ok, Pid}.

init(Ref, Transport, Opts) ->
	case Opts of
		#{proxy := true} ->
			{ok, _} = ranch:recv_proxy_header(Ref, 5000);
		_ ->
			ok
	end,
	Socket = handshake(Ref, Opts),
	run(Ref, Socket, Transport, Opts).

%% {handshake, hello} is a listen option. Passing it here hits
%% ssl:handshake/3, which does not return the paused socket.
handshake(Ref, #{continue := true}) ->
	{continue, _} = ranch:handshake(Ref),
	{ok, Socket} = ranch:handshake_continue(Ref),
	Socket;
handshake(Ref, _) ->
	{ok, Socket} = ranch:handshake(Ref),
	Socket.

run(_Ref, Socket, Transport, #{mode := hold, owner := Owner}) ->
	hold(Socket, Transport, Owner);
run(_Ref, Socket, Transport, #{mode := sendfile, owner := Owner,
		kind := Kind, filename := Filename}) ->
	sendfile(Socket, Transport, Owner, Kind, Filename);
run(Ref, Socket, Transport, #{mode := remove}) ->
	ok = ranch:remove_connection(Ref),
	ok = Transport:close(Socket);
run(_Ref, Socket, Transport, _) ->
	ok = Transport:close(Socket).

%% The test process owns the run. Exit with it so a failed case
%% does not leave the listener at max_connections.
hold(Socket, Transport, Owner) ->
	_ = monitor(process, Owner),
	Owner ! {ready, self()},
	receive
		{hold, Owner} ->
			receive
				stop ->
					ok;
				{'DOWN', _, process, Owner, _} ->
					ok
			end;
		stop ->
			ok;
		{'DOWN', _, process, Owner, _} ->
			ok
	%% A connection the test did not accept closes itself.
	after 5000 ->
		ok
	end,
	ok = Transport:close(Socket).

sendfile(Socket, Transport, Owner, Kind, Filename) ->
	_ = monitor(process, Owner),
	Owner ! {ready, self()},
	receive
		{go, N, Owner} ->
			sendfile_n(Kind, Socket, Filename, N),
			Owner ! {done, self()},
			receive
				stop ->
					ok;
				{'DOWN', _, process, Owner, _} ->
					ok
			end;
		stop ->
			ok;
		{'DOWN', _, process, Owner, _} ->
			ok
	after 5000 ->
		ok
	end,
	ok = Transport:close(Socket).

sendfile_n(_, _, _, 0) ->
	ok;
sendfile_n(native, Socket, Filename, N) ->
	{ok, _} = ranch_tcp:sendfile(Socket, Filename),
	sendfile_n(native, Socket, Filename, N - 1);
sendfile_n(loop, Socket, Filename, N) ->
	{ok, _} = ranch_transport:sendfile(ranch_tcp, Socket, Filename, 0, 0, []),
	sendfile_n(loop, Socket, Filename, N - 1).
