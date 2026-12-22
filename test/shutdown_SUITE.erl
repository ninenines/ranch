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

-module(shutdown_SUITE).
-compile(export_all).
-compile(nowarn_export_all).

-import(ct_helper, [doc/1]).

%% ct.

all() ->
	ct_helper:all(?MODULE).

%% Tests.

brutal_kill(_) ->
	doc("Shutdown Ranch listener with shutdown option set to brutal_kill."),
	Name = ?FUNCTION_NAME,
	{ok, ListenerSup} = ranch:start_listener(Name,
		ranch_tcp, #{shutdown => brutal_kill},
		echo_protocol, []),
	Port = ranch:get_port(Name),
	ok = do_connect_and_ping(Port),
	ListenerSupChildren = supervisor:which_children(ListenerSup),
	{_, ConnsSupSup, _, _} = lists:keyfind(ranch_conns_sup_sup, 1, ListenerSupChildren),
	[Pid] = do_get_conn_pids(ConnsSupSup),
	true = is_process_alive(Pid),
	ok = ranch:stop_listener(Name),
	receive after 100 -> ok end,
	false = is_process_alive(Pid),
	false = is_process_alive(ListenerSup),
	{error, _} = gen_tcp:connect("localhost", Port, []),
	ok.

infinity(_) ->
	doc("Shutdown Ranch listener with shutdown option set to infinity."),
	Name = ?FUNCTION_NAME,
	{ok, ListenerSup} = ranch:start_listener(Name,
		ranch_tcp, #{shutdown => infinity},
		echo_protocol, []),
	Port = ranch:get_port(Name),
	ok = do_connect_and_ping(Port),
	ListenerSupChildren = supervisor:which_children(ListenerSup),
	{_, ConnsSupSup, _, _} = lists:keyfind(ranch_conns_sup_sup, 1, ListenerSupChildren),
	[Pid] = do_get_conn_pids(ConnsSupSup),
	true = is_process_alive(Pid),
	ok = ranch:stop_listener(Name),
	receive after 100 -> ok end,
	false = is_process_alive(Pid),
	false = is_process_alive(ListenerSup),
	{error, _} = gen_tcp:connect("localhost", Port, []),
	ok.

infinity_trap_exit(_) ->
	doc("Shutdown Ranch listener with shutdown option set to infinity "
		"and protocol process trapping exits. The listener must not stop "
		"until the protocol process terminates."),
	Name = ?FUNCTION_NAME,
	{ok, ListenerSup} = ranch:start_listener(Name,
		ranch_tcp, #{shutdown => infinity},
		trap_exit_protocol, []),
	Port = ranch:get_port(Name),
	ok = do_connect_and_ping(Port),
	ListenerSupChildren = supervisor:which_children(ListenerSup),
	{_, ConnsSupSup, _, _} = lists:keyfind(ranch_conns_sup_sup, 1, ListenerSupChildren),
	[Pid] = do_get_conn_pids(ConnsSupSup),
	true = is_process_alive(Pid),
	%% This call will block infinitely.
	SpawnPid = spawn(fun() -> ok = ranch:stop_listener(Name) end),
	receive after 100 -> ok end,
	%% The protocol traps exit signals, and ignore them, so it won't die.
	true = is_process_alive(Pid),
	%% The listener will stay up forever too.
	true = is_process_alive(ListenerSup),
	%% We can't connect, though.
	{error, _} = gen_tcp:connect("localhost", Port, []),
	%% Killing the process unblocks everything.
	exit(Pid, kill),
	receive after 100 -> ok end,
	false = is_process_alive(ListenerSup),
	false = is_process_alive(SpawnPid),
	ok.

infinity_closed_connections(_) ->
	doc("Shutdown Ranch listener while connections are closing. The 'EXIT' "
		"messages of connections that closed after the connection supervisor "
		"was told to shut down must not stay in its mailbox."),
	Name = ?FUNCTION_NAME,
	{ok, ListenerSup} = ranch:start_listener(Name,
		ranch_tcp, #{num_acceptors => 1, shutdown => infinity},
		trap_exit_protocol, []),
	Port = ranch:get_port(Name),
	[Conn|Conns] = [do_connect(Port) || _ <- lists:seq(1, 10)],
	{_, ConnsSupSup, _, _} = lists:keyfind(ranch_conns_sup_sup, 1,
		supervisor:which_children(ListenerSup)),
	[{_, ConnsSup, _, _}] = supervisor:which_children(ConnsSupSup),
	10 = length(do_get_conn_pids(ConnsSupSup)),
	%% Suspend the connection supervisor so that the shutdown signal
	%% is in its mailbox before the 'EXIT' messages of 9 connections.
	true = erlang:suspend_process(ConnsSup),
	{StopPid, StopRef} = spawn_monitor(fun() -> ok = ranch:stop_listener(Name) end),
	ok = do_wait_message_queue_len(ConnsSup, 1),
	_ = [ok = gen_tcp:close(C) || C <- Conns],
	ok = do_wait_message_queue_len(ConnsSup, 10),
	true = erlang:resume_process(ConnsSup),
	%% The remaining connection ignores the exit signal.
	ok = do_wait_message_queue_len(ConnsSup, 0),
	true = is_process_alive(ConnsSup),
	ok = gen_tcp:close(Conn),
	receive
		{'DOWN', StopRef, process, StopPid, Reason} ->
			normal = Reason
	after 5000 ->
		error(timeout)
	end,
	false = is_process_alive(ListenerSup),
	ok.

timeout(_) ->
	doc("Shutdown Ranch listener with shutdown option set to 500ms."),
	Name = ?FUNCTION_NAME,
	{ok, ListenerSup} = ranch:start_listener(Name,
		ranch_tcp, #{shutdown => 500},
		echo_protocol, []),
	Port = ranch:get_port(Name),
	ok = do_connect_and_ping(Port),
	ListenerSupChildren = supervisor:which_children(ListenerSup),
	{_, ConnsSupSup, _, _} = lists:keyfind(ranch_conns_sup_sup, 1, ListenerSupChildren),
	[Pid] = do_get_conn_pids(ConnsSupSup),
	true = is_process_alive(Pid),
	ok = ranch:stop_listener(Name),
	receive after 100 -> ok end,
	false = is_process_alive(Pid),
	false = is_process_alive(ListenerSup),
	{error, _} = gen_tcp:connect("localhost", Port, []),
	ok.

timeout_trap_exit(_) ->
	doc("Shutdown Ranch listener with shutdown option set to 500ms "
		"and protocol process trapping exits. The listener will only stop "
		"after the 500ms timeout."),
	Name = ?FUNCTION_NAME,
	{ok, ListenerSup} = ranch:start_listener(Name,
		ranch_tcp, #{shutdown => 500},
		trap_exit_protocol, []),
	Port = ranch:get_port(Name),
	ok = do_connect_and_ping(Port),
	ListenerSupChildren = supervisor:which_children(ListenerSup),
	{_, ConnsSupSup, _, _} = lists:keyfind(ranch_conns_sup_sup, 1, ListenerSupChildren),
	[Pid] = do_get_conn_pids(ConnsSupSup),
	true = is_process_alive(Pid),
	%% This call will block for the duration of the shutdown.
	SpawnPid = spawn(fun() -> ok = ranch:stop_listener(Name) end),
	receive after 100 -> ok end,
	%% The protocol traps exit signals, and ignore them, so it won't die.
	true = is_process_alive(Pid),
	%% The listener will stay up for now too.
	true = is_process_alive(ListenerSup),
	%% We can't connect, though.
	{error, _} = gen_tcp:connect("localhost", Port, []),
	%% Wait for the timeout to finish and see that everything is killed.
	receive after 500 -> ok end,
	false = is_process_alive(Pid),
	false = is_process_alive(ListenerSup),
	false = is_process_alive(SpawnPid),
	ok.

do_get_conn_pids(ConnsSupSup) ->
	ConnsSups = [ConnsSup ||
		 {_, ConnsSup, _, _} <- supervisor:which_children(ConnsSupSup)],
	ConnChildren = lists:flatten(
		[supervisor:which_children(ConnsSup) || ConnsSup <- ConnsSups]),
	[ConnPid || {_, ConnPid, _, _} <- ConnChildren].

do_connect_and_ping(Port) ->
	_ = do_connect(Port),
	ok.

do_connect(Port) ->
	{ok, Conn} = gen_tcp:connect("localhost", Port, [binary, {active, false}, {packet, raw}]),
	ok = gen_tcp:send(Conn, <<"PING">>),
	{ok, <<"PING">>} = gen_tcp:recv(Conn, 4, 1000),
	Conn.

do_wait_message_queue_len(Pid, Len) ->
	do_wait_message_queue_len(Pid, Len, 100).

do_wait_message_queue_len(Pid, Len, Retries) ->
	case process_info(Pid, message_queue_len) of
		{message_queue_len, Len} ->
			ok;
		_ when Retries > 0 ->
			receive after 50 -> ok end,
			do_wait_message_queue_len(Pid, Len, Retries - 1);
		Info ->
			error({message_queue_len, Len, Info})
	end.
