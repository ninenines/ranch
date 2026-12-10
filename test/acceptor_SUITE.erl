%% Copyright (c) Loïc Hoguin <essen@ninenines.eu>
%% Copyright (c) Jan Uhlig <juhlig@hnc-agency.org>
%% Copyright (c) Maria Scott <maria-12648430@hnc-agency.org>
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

-module(acceptor_SUITE).
-compile(export_all).
-compile(nowarn_export_all).

-dialyzer({nowarn_function, misc_wait_for_connections/1}).
-dialyzer({nowarn_function, do_ssl_local_echo/0}).

-import(ct_helper, [config/2]).
-import(ct_helper, [doc/1]).

-include_lib("stdlib/include/assert.hrl").

%% ct.

all() ->
	[{group, tcp}, {group, tcp_socket}, {group, ssl}, {group, misc}, {group, supervisor}].

groups() ->
	[{tcp, [
		tcp_active_echo,
		tcp_active_n_echo,
		tcp_echo,
		tcp_local_echo,
		tcp_graceful,
		tcp_inherit_options,
		tcp_max_connections,
		tcp_max_connections_and_beyond,
		tcp_max_connections_infinity,
		tcp_remove_connections,
		tcp_remove_connections_acceptor_wakeup,
		tcp_set_max_connections,
		tcp_set_max_connections_clean,
		tcp_getopts_capability,
		tcp_getstat_capability,
		tcp_upgrade,
		tcp_10_acceptors_10_listen_sockets,
		tcp_many_listen_sockets_no_reuseport,
		tcp_error_eaddrinuse,
		tcp_error_eacces
	]}, {tcp_socket, [
		tcp_active_echo,
		tcp_active_n_echo,
		tcp_echo,
		tcp_graceful,
		tcp_inherit_options,
		tcp_max_connections,
		tcp_max_connections_and_beyond,
		tcp_max_connections_infinity,
		tcp_remove_connections,
		tcp_remove_connections_acceptor_wakeup,
		tcp_set_max_connections,
		tcp_set_max_connections_clean,
		tcp_getopts_capability,
		tcp_getstat_capability,
		tcp_upgrade,
		tcp_10_acceptors_10_listen_sockets,
		tcp_many_listen_sockets_no_reuseport,
		tcp_error_eaddrinuse,
		tcp_error_eacces,
		tcp_closed_listen_socket
	]}, {ssl, [
		ssl_accept_error,
		ssl_active_echo,
		ssl_active_n_echo,
		ssl_echo,
		ssl_inet_backend_socket,
		ssl_local_echo,
		ssl_dtls_echo,
		ssl_graceful,
		ssl_handshake,
		ssl_handshake_error,
		ssl_sni_echo,
		ssl_sni_fail,
		ssl_tls_psk,
		ssl_tls_psk_fail,
		ssl_upgrade_from_tcp,
		ssl_getopts_capability,
		ssl_getstat_capability,
		ssl_peercert,
		ssl_10_acceptors_10_listen_sockets,
		ssl_many_listen_sockets_no_reuseport,
		ssl_error_eaddrinuse,
		ssl_error_no_cert,
		ssl_error_eacces,
		ssl_client_renegotiation,
		ssl_client_renegotiation_tls13,
		ssl_unsupported_tlsv13_options
	]}, {misc, [
		misc_bad_transport,
		misc_bad_transport_options,
		misc_bad_child_spec,
		misc_repeated_remove,
		misc_info,
		misc_procs_undefined_conns_sup,
		misc_info_embedded,
		misc_process_labels,
		misc_metrics,
		misc_stats_counters_upgrade,
		misc_opts_logger,
		misc_post_listen_callback,
		misc_post_listen_callback_error,
		misc_set_transport_options,
		misc_set_transport_options_max_connections,
		misc_set_max_connections_badarg,
		misc_set_max_connections,
		misc_set_max_connections_upgrade,
		misc_stopped_listener_options,
		misc_wait_for_connections,
		misc_suspend_wait_stop,
		misc_multiple_ip_local_socket_opts,
		misc_cleanup_local_socket,
		misc_connection_alarms,
		misc_stop_unknown_listener,
		misc_pattern_ref,
		misc_repeated_start_stop,
		misc_listen_error,
		misc_listen_error_secrets,
		misc_trace_acceptors,
		misc_trace_acceptors_timeout,
		misc_trace_acceptors_mailbox,
		misc_trace_acceptors_suspended,
		misc_trace_acceptors_caller_down
	]}, {supervisor, [
		connection_type_supervisor,
		connection_type_supervisor_separate_from_connection,
		connection_type_supervisor_remove_connection,
		supervisor_10_acceptors_1_conns_sup,
		supervisor_9_acceptors_4_conns_sups,
		supervisor_10_acceptors_10_conns_sups,
		supervisor_1_acceptor_10_conns_sups,
		supervisor_changed_options_restart,
		supervisor_shutdown_keeps_opts,
		supervisor_restarting_already_present,
		supervisor_embedded_shutdown_drops_opts,
		supervisor_failed_start_clears_opts,
		supervisor_upgrade_marks_embedded,
		supervisor_clean_child_restart,
		supervisor_clean_restart,
		supervisor_restart_acceptors,
		supervisor_suspended_acceptors,
		supervisor_conns_alive,
		supervisor_conns_sup_crash,
		supervisor_conns_sup_crash_shared,
		supervisor_conns_sup_crash_sleeping_acceptors,
		supervisor_conns_sup_crash_keep_connection,
		supervisor_acceptor_restart_keeps_slot,
		supervisor_num_acceptors_keeps_conns_sups,
		supervisor_num_conns_sups_waits_for_restart,
		supervisor_started_conns_sups_count,
		supervisor_embedded_ranch_server_crash,
		supervisor_protocol_start_link_crash,
		supervisor_server_recover_state,
		supervisor_unexpected_message,
		supervisor_conns_sup_old_spec
	]}].

init_per_group(tcp_socket, Config) ->
	%% Due to https://bugs.erlang.org/browse/ERL-1401, the socket backend
	%% is not working on Windows.
	case os:type() of
		{win32, nt} ->
			{skip, "No socket backend support"};
		_ ->
			[{socket_opts, [{inet_backend, socket}]}|Config]
	end;
init_per_group(_, Config) ->
	[{socket_opts, [{inet_backend, inet}]}|Config].

end_per_group(_, _) ->
	ok.

init_per_testcase(_, Config) ->
	Config.

end_per_testcase(_, _) ->
	%% Stop all listeners that a test case may have left running.
	_ = [try ranch:stop_listener(Name) catch _:_ -> ok end
		|| Name <- maps:keys(ranch:info())],
	ok.

%% misc.

misc_bad_transport(_) ->
	doc("Reject invalid transport modules."),
	{error, {bad_transport, invalid_transport}} = ranch:start_listener(misc_bad_transport,
		invalid_transport, #{},
		echo_protocol, []),
	ok.

misc_bad_transport_options(_) ->
	doc("Ignore invalid transport options."),
	{ok, _} = ranch:start_listener(misc_bad_transport_options,
		ranch_tcp, [binary, {packet, 4}, <<"garbage">>, raw, backlog],
		echo_protocol, []),
	ok.

misc_bad_child_spec(_) ->
	doc("Reject invalid transport options when building a child spec."),
	Name = ?FUNCTION_NAME,
	try
		ranch:child_spec(Name, ranch_tcp,
			#{trusted_proxies => [{{10, 0, 0, 1}, 33}]},
			echo_protocol, [])
	of
		_ ->
			error(expected_badarg)
	catch
		error:{badarg, {bad_option, trusted_proxies}} ->
			ok
	end,
	try
		ranch:child_spec(Name, ranch_tcp, #{num_acceptors => 0},
			echo_protocol, [])
	of
		_ ->
			error(expected_badarg)
	catch
		error:{badarg, {bad_option, num_acceptors}} ->
			ok
	end,
	#{start := {ranch_embedded_sup, start_link, [Name, ranch_tcp, #{},
		echo_protocol, []]}} = ranch:child_spec(Name, ranch_tcp, #{},
		echo_protocol, []),
	#{start := {ranch_embedded_sup, start_link, _}} = ranch:child_spec(Name,
		ranch_tcp, [{port, 0}], echo_protocol, []),
	ok.

misc_info(_) ->
	doc("Information about listeners."),
	%% Open a listener with a few connections.
	{ok, Pid1} = ranch:start_listener({misc_info, tcp},
		ranch_tcp, #{num_acceptors => 1},
		remove_conn_and_wait_protocol, [{remove, true, 2500}]),
	Port1 = ranch:get_port({misc_info, tcp}),
	%% Open a few more listeners with different arguments.
	{ok, Pid2} = ranch:start_listener({misc_info, act},
		ranch_tcp, #{num_acceptors => 2},
		active_echo_protocol, {}),
	Port2 = ranch:get_port({misc_info, act}),
	ranch:set_max_connections({misc_info, act}, infinity),
	Opts = ct_helper:get_certs_from_ets(),
	{ok, Pid3} = ranch:start_listener({misc_info, ssl},
		ranch_ssl, #{num_acceptors => 3, socket_opts => Opts},
		echo_protocol, [{}]),
	Port3 = ranch:get_port({misc_info, ssl}),
	%% Open 5 connections, 3 removed from the count.
	{ok, _} = gen_tcp:connect("localhost", Port1, [binary, {active, false}, {packet, raw}]),
	{ok, _} = gen_tcp:connect("localhost", Port1, [binary, {active, false}, {packet, raw}]),
	{ok, _} = gen_tcp:connect("localhost", Port1, [binary, {active, false}, {packet, raw}]),
	receive after 250 -> ok end,
	ranch:set_protocol_options({misc_info, tcp}, [{remove, false, 2500}]),
	receive after 250 -> ok end,
	{ok, _} = gen_tcp:connect("localhost", Port1, [binary, {active, false}, {packet, raw}]),
	{ok, _} = gen_tcp:connect("localhost", Port1, [binary, {active, false}, {packet, raw}]),
	receive after 250 -> ok end,
	%% Confirm the info returned by Ranch is correct.
	#{
		{misc_info, act} := #{
			pid := Pid2,
			port := Port2,
			max_connections := infinity, %% Option was modified.
			active_connections := 0,
			all_connections := 0,
			transport := ranch_tcp,
			transport_options := #{num_acceptors := 2},
			protocol := active_echo_protocol,
			protocol_options := {}
		},
		{misc_info, ssl} := #{
			pid := Pid3,
			port := Port3,
			max_connections := 1024,
			active_connections := 0,
			all_connections := 0,
			transport := ranch_ssl,
			transport_options := #{num_acceptors := 3, socket_opts := Opts},
			protocol := echo_protocol,
			protocol_options := [{}]
		},
		{misc_info, tcp} := #{
			pid := Pid1,
			port := Port1,
			max_connections := 1024,
			active_connections := 2,
			all_connections := 5,
			transport := ranch_tcp,
			transport_options := #{num_acceptors := 1},
			protocol := remove_conn_and_wait_protocol,
			protocol_options := [{remove, false, 2500}] %% Option was modified.
		}
	} = ranch:info(),
	%% Get acceptors.
	[_] = ranch:procs({misc_info, tcp}, acceptors),
	[_, _] = ranch:procs({misc_info, act}, acceptors),
	[_, _, _] = ranch:procs({misc_info, ssl}, acceptors),
	%% Get connections.
	[_, _, _, _, _] = ranch:procs({misc_info, tcp}, connections),
	[] = ranch:procs({misc_info, act}, connections),
	[] = ranch:procs({misc_info, ssl}, connections),
	ok.

misc_procs_undefined_conns_sup(_) ->
	doc("procs and remove_connection skip a connection supervisor that is not running."),
	Name = ?FUNCTION_NAME,
	{ok, _} = ranch:start_listener(Name,
		ranch_tcp, #{num_acceptors => 1, num_conns_sups => 2},
		echo_protocol, []),
	Port = ranch:get_port(Name),
	{ok, Socket} = gen_tcp:connect("localhost", Port, [binary, {active, false}]),
	ok = gen_tcp:send(Socket, <<"Hello!">>),
	{ok, <<"Hello!">>} = gen_tcp:recv(Socket, 0, 1000),
	ListenerSup = ranch_server:get_listener_sup(Name),
	{_, ConnsSupSup, _, _} = lists:keyfind(ranch_conns_sup_sup, 1,
		supervisor:which_children(ListenerSup)),
	Children = supervisor:which_children(ConnsSupSup),
	%% The acceptor uses one supervisor. Leave that one running.
	[LiveSup] = [Pid || {_, Pid, _, _} <- Children, is_pid(Pid),
		supervisor:which_children(Pid) =/= []],
	[DeadId] = [Id || {Id, Pid, _, _} <- Children, Pid =/= LiveSup],
	ok = supervisor:terminate_child(ConnsSupSup, DeadId),
	{_, undefined, _, _} = lists:keyfind(DeadId, 1,
		supervisor:which_children(ConnsSupSup)),
	[{_, ConnPid, _, _}] = supervisor:which_children(LiveSup),
	[ConnPid] = ranch:procs(Name, connections),
	ok = ranch:remove_connection(Name, ConnPid),
	ok = ranch:stop_listener(Name).

misc_info_embedded(_) ->
	doc("Information about listeners in embedded mode."),
	{ok, SupPid} = embedded_sup:start_link(),
	%% Open a listener with a few connections.
	{ok, EmbeddedSupPid1} = embedded_sup:start_listener(SupPid, {misc_info_embedded, tcp},
		ranch_tcp, #{num_acceptors => 1},
		remove_conn_and_wait_protocol, [{remove, true, 2500}]),
	{_, Pid1, _, _} = lists:keyfind({ranch_listener_sup, {misc_info_embedded, tcp}}, 1,
		supervisor:which_children(EmbeddedSupPid1)),
	Port1 = ranch:get_port({misc_info_embedded, tcp}),
	%% Open a few more listeners with different arguments.
	{ok, EmbeddedSupPid2} = embedded_sup:start_listener(SupPid, {misc_info_embedded, act},
		ranch_tcp, #{num_acceptors => 2},
		active_echo_protocol, {}),
	{_, Pid2, _, _} = lists:keyfind({ranch_listener_sup, {misc_info_embedded, act}}, 1,
		supervisor:which_children(EmbeddedSupPid2)),
	Port2 = ranch:get_port({misc_info_embedded, act}),
	ranch:set_max_connections({misc_info_embedded, act}, infinity),
	Opts = ct_helper:get_certs_from_ets(),
	{ok, EmbeddedSupPid3} = embedded_sup:start_listener(SupPid, {misc_info_embedded, ssl},
		ranch_ssl, #{num_acceptors => 3, socket_opts => Opts},
		echo_protocol, [{}]),
	{_, Pid3, _, _} = lists:keyfind({ranch_listener_sup, {misc_info_embedded, ssl}}, 1,
		supervisor:which_children(EmbeddedSupPid3)),
	Port3 = ranch:get_port({misc_info_embedded, ssl}),
	%% Open 5 connections, 3 removed from the count.
	{ok, _} = gen_tcp:connect("localhost", Port1, [binary, {active, false}, {packet, raw}]),
	{ok, _} = gen_tcp:connect("localhost", Port1, [binary, {active, false}, {packet, raw}]),
	{ok, _} = gen_tcp:connect("localhost", Port1, [binary, {active, false}, {packet, raw}]),
	receive after 250 -> ok end,
	ranch:set_protocol_options({misc_info_embedded, tcp}, [{remove, false, 2500}]),
	receive after 250 -> ok end,
	{ok, _} = gen_tcp:connect("localhost", Port1, [binary, {active, false}, {packet, raw}]),
	{ok, _} = gen_tcp:connect("localhost", Port1, [binary, {active, false}, {packet, raw}]),
	receive after 250 -> ok end,
	%% Confirm the info returned by Ranch is correct.
	#{
		{misc_info_embedded, act} := #{
			pid := Pid2,
			port := Port2,
			max_connections := infinity, %% Option was modified.
			active_connections := 0,
			all_connections := 0,
			transport := ranch_tcp,
			transport_options := #{num_acceptors := 2},
			protocol := active_echo_protocol,
			protocol_options := {}
		},
		{misc_info_embedded, ssl} := #{
			pid := Pid3,
			port := Port3,
			max_connections := 1024,
			active_connections := 0,
			all_connections := 0,
			transport := ranch_ssl,
			transport_options := #{num_acceptors := 3, socket_opts := Opts},
			protocol := echo_protocol,
			protocol_options := [{}]
		},
		{misc_info_embedded, tcp} := #{
			pid := Pid1,
			port := Port1,
			max_connections := 1024,
			active_connections := 2,
			all_connections := 5,
			transport := ranch_tcp,
			transport_options := #{num_acceptors := 1},
			protocol := remove_conn_and_wait_protocol,
			protocol_options := [{remove, false, 2500}] %% Option was modified.
		}
	} = ranch:info(),
	%% Get acceptors.
	[_] = ranch:procs({misc_info_embedded, tcp}, acceptors),
	[_, _] = ranch:procs({misc_info_embedded, act}, acceptors),
	[_, _, _] = ranch:procs({misc_info_embedded, ssl}, acceptors),
	%% Get connections.
	[_, _, _, _, _] = ranch:procs({misc_info_embedded, tcp}, connections),
	[] = ranch:procs({misc_info_embedded, act}, connections),
	[] = ranch:procs({misc_info_embedded, ssl}, connections),
	%% Stop embedded tcp listener and ensure it is gone.
	ok = embedded_sup:stop_listener(SupPid, {misc_info_embedded, tcp}),
	timer:sleep(500),
	false = maps:is_key({misc_info_embedded, tcp}, ranch:info()),
	%% Stop embedded act listener and ensure it is gone.
	ok = embedded_sup:stop_listener(SupPid, {misc_info_embedded, act}),
	timer:sleep(500),
	false = maps:is_key({misc_info_embedded, act}, ranch:info()),
	%% Stop embedded ssl listener and ensure it is gone.
	ok = embedded_sup:stop_listener(SupPid, {misc_info_embedded, ssl}),
	timer:sleep(500),
	false = maps:is_key({misc_info_embedded, ssl}, ranch:info()),
	%% Stop embedded supervisor.
	embedded_sup:stop(SupPid),
	ok.

misc_process_labels(_) ->
	doc("Ranch processes have proc_lib labels identifying the listener."),
	Name = ?FUNCTION_NAME,
	{ok, _} = ranch:start_listener(Name,
		ranch_tcp, #{num_acceptors => 2, num_conns_sups => 2},
		echo_protocol, []),
	ListenerSup = ranch_server:get_listener_sup(Name),
	{ranch_listener_sup, Name} = proc_lib:get_label(ListenerSup),
	ListenerChildren = supervisor:which_children(ListenerSup),
	{_, AcceptorsSup, _, _} = lists:keyfind(ranch_acceptors_sup, 1, ListenerChildren),
	{ranch_acceptors_sup, Name} = proc_lib:get_label(AcceptorsSup),
	{_, ConnsSupSup, _, _} = lists:keyfind(ranch_conns_sup_sup, 1, ListenerChildren),
	{ranch_conns_sup_sup, Name} = proc_lib:get_label(ConnsSupSup),
	[{{acceptor, AcceptorsSup, 1}, Acceptor1, _, _},
		{{acceptor, AcceptorsSup, 2}, Acceptor2, _, _}]
		= lists:sort(supervisor:which_children(AcceptorsSup)),
	{ranch_acceptor, Name, 1} = proc_lib:get_label(Acceptor1),
	{ranch_acceptor, Name, 2} = proc_lib:get_label(Acceptor2),
	[{1, ConnsSup1}, {2, ConnsSup2}]
		= lists:sort(ranch_server:get_connections_sups(Name)),
	{ranch_conns_sup, Name, 1} = proc_lib:get_label(ConnsSup1),
	{ranch_conns_sup, Name, 2} = proc_lib:get_label(ConnsSup2),
	ok = ranch:stop_listener(Name).

misc_metrics(_) ->
	doc("Confirm accept/terminate metrics are correct."),
	Name = ?FUNCTION_NAME,
	{ok, _} = ranch:start_listener(Name, ranch_tcp, #{},
		notify_and_wait_protocol, #{pid => self()}),
	Port = ranch:get_port(Name),
	%% Start 10 connections.
	ok = connect_loop(Port, 10, 0),
	{10, ConnPids1} = receive_loop(connected, 400),
	#{metrics := Metrics1} = ranch:info(Name),
	{10, 0} = do_accumulate_metrics(Metrics1),
	%% Start 10 more connections.
	ok = connect_loop(Port, 10, 0),
	{10, ConnPids2} = receive_loop(connected, 400),
	#{metrics := Metrics2} = ranch:info(Name),
	{20, 0} = do_accumulate_metrics(Metrics2),
	%% Terminate 10 connections.
	ok = terminate_loop(stop, ConnPids2),
	timer:sleep(100),
	#{metrics := Metrics3} = ranch:info(Name),
	{20, 10} = do_accumulate_metrics(Metrics3),
	%% Terminate 10 more connections.
	ok = terminate_loop(stop, ConnPids1),
	timer:sleep(100),
	#{metrics := Metrics4} = ranch:info(Name),
	{20, 20} = do_accumulate_metrics(Metrics4),
	ok = ranch:stop_listener(Name),
	?assertError(badarg, ranch:get_port(Name)),
	ok.

misc_stats_counters_upgrade(_) ->
	doc("A supervisor upgrade does not reset connection counters."),
	Name = ?FUNCTION_NAME,
	{ok, ListenerSup} = ranch:start_listener(Name, ranch_tcp,
		#{num_conns_sups => 1}, echo_protocol, []),
	Port = ranch:get_port(Name),
	{ok, Socket1} = gen_tcp:connect("localhost", Port, [binary, {active, false}]),
	ok = gen_tcp:send(Socket1, <<"a">>),
	{ok, <<"a">>} = gen_tcp:recv(Socket1, 1, 1000),
	#{metrics := Metrics1} = ranch:info(Name),
	{1, 0} = do_accumulate_metrics(Metrics1),
	Counters = ranch_server:get_stats_counters(Name),
	{_, ConnsSupSup, _, _} = lists:keyfind(ranch_conns_sup_sup, 1,
		supervisor:which_children(ListenerSup)),
	try
		ok = sys:suspend(ConnsSupSup),
		ok = sys:change_code(ConnsSupSup, ranch_conns_sup_sup, undefined, []),
		ok = sys:resume(ConnsSupSup),
		Counters = ranch_server:get_stats_counters(Name),
		{ok, Socket2} = gen_tcp:connect("localhost", Port,
			[binary, {active, false}]),
		ok = gen_tcp:send(Socket2, <<"b">>),
		{ok, <<"b">>} = gen_tcp:recv(Socket2, 1, 1000),
		#{metrics := Metrics2} = ranch:info(Name),
		{2, 0} = do_accumulate_metrics(Metrics2),
		ok = gen_tcp:close(Socket2)
	after
		ok = gen_tcp:close(Socket1),
		ok = ranch:stop_listener(Name)
	end,
	ok.

do_accumulate_metrics(Metrics) ->
	maps:fold(
		fun
			({conns_sup, _, accept}, N, {Accepts, Terminates}) ->
				{Accepts+N, Terminates};
			({conns_sup, _, terminate}, N, {Accepts, Terminates}) ->
				{Accepts, Terminates+N}
		end,
		{0, 0},
		Metrics
	).

misc_opts_logger(_) ->
	doc("Confirm that messages are sent via the configured logger module."),
	register(misc_opts_logger, self()),
	{ok, _} = ranch:start_listener(?FUNCTION_NAME,
		ranch_tcp, #{logger => ?MODULE, socket_opts => [<<"garbage">>]},
		echo_protocol, []),
	receive
		{warning, "Transport option " ++ _, [<<"garbage">>]} ->
			ok
	after 1000 ->
		error(timeout)
	end.

warning(Format, Args) ->
	misc_opts_logger ! {warning, Format, Args}.

misc_post_listen_callback(_) ->
	doc("Ensure that the post-listen callback works."),
	Name = ?FUNCTION_NAME,
	Self = self(),
	Ref = make_ref(),
	PostListenCb = fun (LSock) ->
		ok = ranch_tcp:setopts(LSock, [{send_timeout, 1000}]),
		Self ! {post_listen, Ref, LSock},
		ok
	end,
	{ok, _} = ranch:start_listener(Name,
		ranch_tcp, #{post_listen_callback => PostListenCb,
			socket_opts => [{send_timeout, infinity}]},
		echo_protocol, []),
	receive
		{post_listen, Ref, LSock} ->
			{ok, [{send_timeout, 1000}]} = ranch_tcp:getopts(LSock, [send_timeout]),
			ok
	after 1000 ->
		error(timeout)
	end,
	Port = ranch:get_port(Name),
	{ok, S} = gen_tcp:connect("localhost", Port, [binary, {active, false}, {packet, raw}]),
	ok = gen_tcp:send(S, <<"Test">>),
	{ok, <<"Test">>} = gen_tcp:recv(S, 4, 1000),
	ok = ranch:stop_listener(Name),
	{error, closed} = gen_tcp:recv(S, 0, 1000),
	%% Make sure the listener stopped.
	?assertError(badarg, ranch:get_port(Name)),
	ok.

misc_post_listen_callback_error(_) ->
	doc("Ensure that starting a listener fails when the post-listen callback returns an error."),
	Name = ?FUNCTION_NAME,
	PostListenCb = fun (_) -> {error, test} end,
	{error, _} = ranch:start_listener(Name,
		ranch_tcp, #{post_listen_callback => PostListenCb},
		echo_protocol, []),
	?assertError(badarg, ranch:get_port(Name)),
	ok.

misc_repeated_remove(_) ->
	doc("Ensure repeated removal of connection does not crash the connection supervisor."),
	Name = ?FUNCTION_NAME,
	{ok, _} = ranch:start_listener(Name,
		ranch_tcp, #{},
		remove_conn_and_wait_protocol, [{remove, 5, 0}]),
	Port = ranch:get_port(Name),
	ConnsSups = lists:sort(ranch_server:get_connections_sups(Name)),
	{ok, _} = gen_tcp:connect("localhost", Port, [binary, {active, false}, {packet, raw}]),
	timer:sleep(1000),
	ConnsSups = lists:sort(ranch_server:get_connections_sups(Name)),
	true = lists:all(fun ({_, ConnsSup}) -> erlang:is_process_alive(ConnsSup) end, ConnsSups),
	ok = ranch:stop_listener(Name).

misc_set_transport_options(_) ->
	doc(""),
	Name = ?FUNCTION_NAME,
	{ok, ListenerSupPid} = ranch:start_listener(Name, ranch_tcp, #{max_connections => 10,
		handshake_timeout => 5000, shutdown => 1000, num_acceptors => 1,
		socket_opts => [{send_timeout, 5000}]}, echo_protocol, []),
	ok = ranch:set_transport_options(Name, #{max_connections => 20, handshake_timeout => 5001,
		num_acceptors => 2, shutdown => 1001, socket_opts => [{send_timeout, 5002}]}),
	ConnsSups = [ConnsSup || {_, ConnsSup} <- ranch_server:get_connections_sups(Name)],
	_ = [begin
		{State, _, _, _} = sys:get_state(ConnsSup),
		20 = element(11, State),
		5001 = element(10, State),
		1001 = element(6, State)
	end || ConnsSup <- ConnsSups],
	ok = ranch:suspend_listener(Name),
	ok = ranch:resume_listener(Name),
	2 = length(ranch:procs(Name, acceptors)),
	LSocket = do_get_listener_socket(ListenerSupPid),
	{ok, [{send_timeout, 5002}]} = ranch_tcp:getopts(LSocket, [send_timeout]),
	ok = ranch:stop_listener(Name).

misc_set_transport_options_max_connections(_) ->
	doc("set_transport_options stores the new max_connections."),
	Name = ?FUNCTION_NAME,
	{ok, _} = ranch:start_listener(Name, ranch_tcp, #{
		max_connections => 10,
		num_acceptors => 1,
		num_conns_sups => 1
	}, echo_protocol, []),
	ok = ranch:set_transport_options(Name, #{
		max_connections => 20,
		num_acceptors => 1,
		num_conns_sups => 1
	}),
	20 = ranch:get_max_connections(Name),
	#{max_connections := 20} = ranch:info(Name),
	ListenerSup = ranch_server:get_listener_sup(Name),
	{_, ConnsSupSup, _, _} = lists:keyfind(ranch_conns_sup_sup, 1,
		supervisor:which_children(ListenerSup)),
	[{Id, _, _, _}] = supervisor:which_children(ConnsSupSup),
	ok = supervisor:terminate_child(ConnsSupSup, Id),
	{ok, ConnsSup} = supervisor:restart_child(ConnsSupSup, Id),
	{State, _, _, _} = sys:get_state(ConnsSup),
	20 = element(11, State),
	ok = ranch:set_transport_options(Name, #{
		num_acceptors => 1,
		num_conns_sups => 1
	}),
	1024 = ranch:get_max_connections(Name),
	{State1, _, _, _} = sys:get_state(ConnsSup),
	1024 = element(11, State1),
	ok = ranch:stop_listener(Name).

misc_set_max_connections_badarg(_) ->
	doc("set_max_connections accepts only a non-negative integer or infinity."),
	Name = ?FUNCTION_NAME,
	%% A bad value is badarg even when the listener does not exist.
	?assertError(badarg, ranch:set_max_connections(Name, -1)),
	?assertError(badarg, ranch:set_max_connections(Name, foo)),
	?assertError(badarg, ranch:set_max_connections(Name, "10")),
	?assertError(badarg, ranch:set_max_connections(Name, <<"10">>)),
	?assertError(badarg, ranch:set_max_connections(Name, 1.5)),
	{ok, _} = ranch:start_listener(Name,
		ranch_tcp, #{num_acceptors => 1},
		echo_protocol, []),
	?assertError(badarg, ranch:set_max_connections(Name, foo)),
	ok = ranch:set_max_connections(Name, 0),
	0 = ranch:get_max_connections(Name),
	ok = ranch:set_max_connections(Name, infinity),
	infinity = ranch:get_max_connections(Name),
	ok = ranch:stop_listener(Name).

misc_set_max_connections(_) ->
	doc("set_max_connections writes max_connections into the transport options."),
	Name = ?FUNCTION_NAME,
	{ok, _} = ranch:start_listener(Name,
		ranch_tcp, #{max_connections => 10, num_acceptors => 1},
		echo_protocol, []),
	ok = ranch:set_max_connections(Name, 4),
	4 = ranch:get_max_connections(Name),
	#{max_connections := 4} = ranch:get_transport_options(Name),
	ok = ranch:set_max_connections(Name, infinity),
	#{max_connections := infinity} = ranch:get_transport_options(Name),
	TransOpts = ranch:get_transport_options(Name),
	ok = ranch:set_transport_options(Name, TransOpts#{num_acceptors => 2}),
	infinity = ranch:get_max_connections(Name),
	ok = ranch:stop_listener(Name).

misc_set_max_connections_upgrade(_) ->
	doc("An upgrade copies the max_connections row into the transport options."),
	Name = ?FUNCTION_NAME,
	{ok, _} = ranch:start_listener(Name,
		ranch_tcp, #{max_connections => 10, num_acceptors => 1},
		echo_protocol, []),
	%% The 2.4 setter wrote this row and left the map at 10.
	true = ets:insert(ranch_server, {{max_conns, Name}, 4}),
	4 = ranch:get_max_connections(Name),
	#{max_connections := 10} = ranch:get_transport_options(Name),
	Server = whereis(ranch_server),
	ok = sys:suspend(Server),
	try
		ok = sys:change_code(Server, ranch_server, undefined, mark_embedded),
		4 = ranch:get_max_connections(Name),
		#{max_connections := 4} = ranch:get_transport_options(Name)
	after
		ok = sys:resume(Server)
	end,
	Opts = ranch:get_transport_options(Name),
	ok = ranch:set_transport_options(Name, Opts#{num_acceptors => 2}),
	4 = ranch:get_max_connections(Name),
	#{max_connections := 4} = ranch:get_transport_options(Name),
	ok = ranch:stop_listener(Name).

misc_stopped_listener_options(_) ->
	doc("Setters on a stopped listener must not leave rows for the next start."),
	Name = ?FUNCTION_NAME,
	{ok, _} = ranch:start_listener(Name,
		ranch_tcp, #{max_connections => 10, num_acceptors => 1},
		echo_protocol, []),
	ok = ranch:stop_listener(Name),
	{error, not_found} = ranch:set_max_connections(Name, 99),
	{error, not_found} = ranch:set_protocol_options(Name, planted),
	{error, not_found} = ranch:set_transport_options(Name, #{
		max_connections => 98,
		num_acceptors => 1
	}),
	{ok, _} = ranch:start_listener(Name,
		ranch_tcp, #{max_connections => 11, num_acceptors => 1},
		echo_protocol, []),
	11 = ranch:get_max_connections(Name),
	[] = ranch:get_protocol_options(Name),
	#{max_connections := 11} = ranch:get_transport_options(Name),
	ok = ranch:stop_listener(Name).

misc_wait_for_connections(_) ->
	doc("Ensure wait for connections works."),
	Name = ?FUNCTION_NAME,
	Self = self(),
	%% Ensure invalid arguments are rejected.
	?assertError(badarg, ranch:wait_for_connections(Name, 'foo', 0)),
	?assertError(badarg, ranch:wait_for_connections(Name, '==', -1)),
	?assertError(badarg, ranch:wait_for_connections(Name, '==', 0, -1)),
	?assertError(badarg, ranch:wait_for_connections(Name, '<', 0)),
	%% Create waiters for increasing number of connections.
	Pid1GT = do_create_waiter(Self, Name, '>', 0),
	Pid1GE = do_create_waiter(Self, Name, '>=', 1),
	Pid1EQ = do_create_waiter(Self, Name, '==', 1),
	Pid2GT = do_create_waiter(Self, Name, '>', 1),
	Pid2GE = do_create_waiter(Self, Name, '>=', 2),
	Pid2EQ = do_create_waiter(Self, Name, '==', 2),
	{ok, _} = ranch:start_listener(Name,
		ranch_tcp, #{num_acceptors => 1},
		echo_protocol, []),
	Port = ranch:get_port(Name),
	%% Create some connections, ensure that waiters respond.
	{ok, Sock1} = gen_tcp:connect("localhost", Port, []),
	ok = do_expect_waiter(Pid1GT),
	ok = do_expect_waiter(Pid1GE),
	ok = do_expect_waiter(Pid1EQ),
	ok = do_expect_waiter(undefined),
	{ok, Sock2} = gen_tcp:connect("localhost", Port, []),
	ok = do_expect_waiter(Pid2GT),
	ok = do_expect_waiter(Pid2GE),
	ok = do_expect_waiter(Pid2EQ),
	ok = do_expect_waiter(undefined),
	%% Create waiters for decreasing number of connections.
	Pid3LT = do_create_waiter(Self, Name, '<', 2),
	Pid3LE = do_create_waiter(Self, Name, '=<', 1),
	Pid3EQ = do_create_waiter(Self, Name, '==', 1),
	Pid4LT = do_create_waiter(Self, Name, '<', 1),
	Pid4LE = do_create_waiter(Self, Name, '=<', 0),
	Pid4EQ = do_create_waiter(Self, Name, '==', 0),
	%% Close connections, ensure that waiters respond.
	ok = gen_tcp:close(Sock1),
	ok = do_expect_waiter(Pid3LT),
	ok = do_expect_waiter(Pid3LE),
	ok = do_expect_waiter(Pid3EQ),
	ok = do_expect_waiter(undefined),
	ok = gen_tcp:close(Sock2),
	ok = do_expect_waiter(Pid4LT),
	ok = do_expect_waiter(Pid4LE),
	ok = do_expect_waiter(Pid4EQ),
	ok = do_expect_waiter(undefined),
	ok = ranch:stop_listener(Name),
	%% Make sure the listener stopped.
	?assertError(badarg, ranch:get_port(Name)),
	ok.

misc_suspend_wait_stop(_) ->
	doc("Ensure a listener can be suspended, drained and then stopped."),
	Name = ?FUNCTION_NAME,
	Self = self(),
	{ok, _} = ranch:start_listener(Name,
		ranch_tcp, #{num_acceptors => 1},
		echo_protocol, []),
	Port = ranch:get_port(Name),
	{ok, Socket} = gen_tcp:connect("localhost", Port,
		[binary, {active, false}, {packet, raw}]),
	Pid1 = do_create_waiter(Self, Name, '==', 1),
	ok = do_expect_waiter(Pid1),
	ok = ranch:suspend_listener(Name),
	suspended = ranch:get_status(Name),
	ok = gen_tcp:send(Socket, <<"Hello!">>),
	{ok, <<"Hello!">>} = gen_tcp:recv(Socket, 0, 1000),
	ok = do_tcp_connect_refused(Port, 10),
	Pid0 = do_create_waiter(Self, Name, '==', 0),
	ok = do_expect_waiter(undefined),
	ok = gen_tcp:close(Socket),
	ok = do_expect_waiter(Pid0),
	ok = ranch:stop_listener(Name),
	?assertError(badarg, ranch:get_port(Name)),
	ok.

do_create_waiter(ReplyTo, Ref, Op, NumConns) ->
	spawn(fun () -> ok = ranch:wait_for_connections(Ref, Op, NumConns, 100),
		ReplyTo ! {wait_connections, self()} end).

do_expect_waiter(WaiterPid) ->
	receive
		{wait_connections, _} when WaiterPid=:=undefined ->
			error;
		{wait_connections, Pid} when Pid=:=WaiterPid ->
			ok
	after 1000 ->
			case WaiterPid of
				undefined ->
					ok;
				_ ->
					timeout
			end
	end.

misc_multiple_ip_local_socket_opts(_) ->
	case do_os_supports_local_sockets() of
		true ->
			do_misc_multiple_ip_local_socket_opts();
		false ->
			{skip, "No local socket support."}
	end.

do_misc_multiple_ip_local_socket_opts() ->
	doc("Ensure that a listener uses the expected ip option if multiple are given."),
	Name = ?FUNCTION_NAME,
	SockFile1 = do_tempname(),
	SockFile2 = do_tempname(),
	Opts = [{ip, {local, SockFile1}}, {ip, {local, SockFile2}}],
	{ok, _} = ranch:start_listener(Name, ranch_tcp, #{socket_opts => Opts}, echo_protocol, []),
	{local, SockFile2} = ranch:get_addr(Name),
	%% Make sure the socket file from the ignored ip option
	%% has not been created.
	{error, enoent} = file:read_file_info(SockFile1),
	ok = ranch:stop_listener(Name),
	%% Make sure the socket file from the accepted ip option
	%% is removed.
	{error, enoent} = file:read_file_info(SockFile2),
	ok.

misc_cleanup_local_socket(_) ->
	case do_os_supports_local_sockets() of
		true ->
			do_misc_cleanup_local_socket();
		false ->
			{skip, "No local socket support."}
	end.

do_misc_cleanup_local_socket() ->
	doc("Ensure cleanup deletes a UNIX socket file and leaves other files."),
	File = do_tempname(),
	Link = do_tempname(),
	Sock = do_tempname(),
	ok = file:write_file(File, <<"keep">>),
	ok = file:make_symlink(File, Link),
	try
		ok = do_cleanup_local(ranch_tcp, File),
		ok = do_cleanup_local(ranch_ssl, File),
		ok = do_cleanup_local(ranch_tcp, Link),
		ok = do_cleanup_local(ranch_ssl, Link),
		{ok, <<"keep">>} = file:read_file(File),
		{ok, _} = file:read_link(Link),
		ok = do_listen_local(Sock),
		ok = do_cleanup_local(ranch_tcp, Sock),
		{error, enoent} = file:read_link_info(Sock),
		ok = do_listen_local(Sock),
		ok = do_cleanup_local(ranch_ssl, Sock),
		{error, enoent} = file:read_link_info(Sock),
		ok
	after
		_ = file:delete(Link),
		_ = file:delete(File),
		_ = file:delete(Sock)
	end.

do_cleanup_local(Transport, Path) ->
	Transport:cleanup(#{socket_opts => [{ip, {local, Path}}]}).

do_listen_local(Path) ->
	{ok, LSock} = gen_tcp:listen(0, [{ip, {local, Path}}]),
	gen_tcp:close(LSock).

misc_connection_alarms(_) ->
	doc("Ensure that connection alarms work."),
	Name = ?FUNCTION_NAME,

	Self = self(),
	TransOpts0 = #{num_conns_sups => 1},
	AlarmCallback = fun (Ref, AlarmName, _, ActiveConns) ->
		Self ! {connection_alarm, {Ref, AlarmName, length(ActiveConns)}}
	end,
	Alarm1 = #{type => num_connections, threshold => 2, cooldown => 0, callback => AlarmCallback},
	%% The test2 alarm uses the misspelled treshold key to test for backwards compatibility.
	Alarm2 = #{type => num_connections, treshold => 3, cooldown => 0, callback => AlarmCallback},
	Alarms0 = #{
		test1 => Alarm1,
		test2 => Alarm2
	},
	ConnectOpts = [binary, {active, false}, {packet, raw}],

	{ok, _} = ranch:start_listener(Name, ranch_tcp,
		TransOpts0#{alarms => Alarms0}, notify_and_wait_protocol, #{pid => self()}),
	Port = ranch:get_port(Name),

	{ok, _} = gen_tcp:connect("localhost", Port, ConnectOpts),
	{1, [Conn1]} = receive_loop(connected, 100),
	#{test1 := undefined, test2 := undefined} = do_recv_connection_alarms(Name, 100),

	{ok, _} = gen_tcp:connect("localhost", Port, ConnectOpts),
	{1, [Conn2]} = receive_loop(connected, 100),
	#{test1 := 2, test2 := undefined} = do_recv_connection_alarms(Name, 100),

	{ok, _} = gen_tcp:connect("localhost", Port, ConnectOpts),
	{1, [Conn3]} = receive_loop(connected, 100),
	#{test1 := 3, test2 := 3} = do_recv_connection_alarms(Name, 100),

	Alarms1 = #{
		test1 => Alarm1#{cooldown => 100},
		test2 => Alarm2#{cooldown => 100}
	},
	ok = ranch:set_transport_options(Name, TransOpts0#{alarms => Alarms1}),
	ok = do_flush_connection_alarms(Name),
	#{test1 := 3, test2 := 3} = do_recv_connection_alarms(Name, 100),
	ok = do_flush_connection_alarms(Name),
	#{test1 := 3, test2 := 3} = do_recv_connection_alarms(Name, 100),

	Conn3 ! stop,
	timer:sleep(100),
	ok = do_flush_connection_alarms(Name),
	#{test1 := 2, test2 := undefined} = do_recv_connection_alarms(Name, 100),

	Conn2 ! stop,
	timer:sleep(100),
	ok = do_flush_connection_alarms(Name),
	#{test1 := undefined, test2 := undefined} = do_recv_connection_alarms(Name, 100),

	Conn1 ! stop,

	ok = ranch:stop_listener(Name),
	ok.

do_recv_connection_alarms(Name, Timeout) ->
	do_recv_connection_alarms(Name, Timeout, #{test1 => undefined, test2 => undefined}).

do_recv_connection_alarms(Name, Timeout, Acc) ->
	receive {connection_alarm, {Name, AlarmName, N}} ->
		do_recv_connection_alarms(Name, Timeout, Acc#{AlarmName => N})
	after Timeout ->
		Acc
	end.

do_flush_connection_alarms(Name) ->
	receive {connection_alarm, {Name, _, _}} ->
		do_flush_connection_alarms(Name)
	after 0 ->
		ok
	end.

misc_stop_unknown_listener(_) ->
	doc("Ensure that stopping an unknown listener returns an error."),
	{error, not_found} = ranch:stop_listener(make_ref()),
	ok.

misc_pattern_ref(_) ->
	doc("Match a listener name as a term, including ETS pattern tokens."),
	%% A normal listener, a larger map, and a tuple that keeps an element.
	{ok, _} = ranch:start_listener(alpha, ranch_tcp,
		#{num_acceptors => 1}, echo_protocol, []),
	{ok, _} = ranch:start_listener(#{a => 1, b => 2}, ranch_tcp,
		#{num_acceptors => 1}, echo_protocol, []),
	{ok, _} = ranch:start_listener({tuple, kept}, ranch_tcp,
		#{num_acceptors => 1}, echo_protocol, []),
	Alpha = ranch_server:get_connections_sups(alpha),
	Map = ranch_server:get_connections_sups(#{a => 1, b => 2}),
	Tuple = ranch_server:get_connections_sups({tuple, kept}),
	[{1, _}] = Alpha,
	[{1, _}] = Map,
	[{1, _}] = Tuple,
	Server = whereis(ranch_server),
	%% Stopping a name that is only an ETS pattern must not touch them.
	{error, not_found} = ranch:stop_listener('_'),
	{error, not_found} = ranch:stop_listener('$1'),
	{error, not_found} = ranch:stop_listener({tuple, '_'}),
	{error, not_found} = ranch:stop_listener(#{a => 1}),
	{error, not_found} = ranch:stop_listener(#{'_' => 1}),
	Alpha = ranch_server:get_connections_sups(alpha),
	Map = ranch_server:get_connections_sups(#{a => 1, b => 2}),
	Tuple = ranch_server:get_connections_sups({tuple, kept}),
	Server = whereis(ranch_server),
	%% Those names can be listeners.
	Names = ['_', '$1', {tuple, '_'}, #{'_' => 1}],
	_ = [begin
		{ok, _} = ranch:start_listener(Name, ranch_tcp,
			#{num_acceptors => 1}, echo_protocol, []),
		[{1, _}] = ranch_server:get_connections_sups(Name)
	end || Name <- Names],
	Alpha = ranch_server:get_connections_sups(alpha),
	Map = ranch_server:get_connections_sups(#{a => 1, b => 2}),
	Tuple = ranch_server:get_connections_sups({tuple, kept}),
	Server = whereis(ranch_server),
	ok.

misc_repeated_start_stop(_) ->
	doc("Ensure that repeated starts and stops of a listener works."),
	Name = ?FUNCTION_NAME,
	lists:foreach(
		fun(_) ->
			{ok, _} = ranch:start_listener(Name, ranch_tcp, #{}, echo_protocol, []),
			true = is_integer(ranch:get_port(Name)),
			ok = ranch:stop_listener(Name),
			?assertError(badarg, ranch:get_port(Name))
		end,
		lists:seq(1, 10)
	),
	ok.

misc_listen_error(_) ->
	doc("Ensure Transport:format_error/1 gets called on Transport:listen/1 error."),
	Name = ?FUNCTION_NAME,
	Self = self(),
	logger:add_primary_filter(Name, {fun(Event, _Args) -> Self ! {Name, Event}, ignore end, undefined}),
	{error, _} = ranch:start_listener(Name,
		ranch_listen_error_transport, #{},
		echo_protocol, []),
	receive
		{Name, #{msg := {Format, Args}}} ->
			FormattedMsg = lists:flatten(io_lib:format(Format, Args)),
			NormalizedMsg = re:replace(FormattedMsg, "\\s", "", [global, {return, list}]),
			%% The order in which map keys are printed is not fixed,
			%% so format the expected transport options the same way.
			FormattedOpts = lists:flatten(io_lib:format("~p",
				[#{num_conns_sups => 10, socket_opts => []}])),
			NormalizedOpts = re:replace(FormattedOpts, "\\s", "", [global, {return, list}]),
			NormalizedMsg = "FailedtostartRanchlistenermisc_listen_error"
				"inranch_listen_error_transport:listen(" ++ NormalizedOpts ++ ")"
				"forreason{ranch_listen_error_transport,listen_error}"
				"(Therewasanerrorinranch_listen_error_transport:listen_error)"
	after 1000 ->
		error(timeout)
	end,
	logger:remove_primary_filter(Name),
	ok.

misc_listen_error_secrets(_) ->
	doc("Listen failures do not log SNI keys or the ticket seed."),
	Name = ?FUNCTION_NAME,
	Self = self(),
	Key = <<"sni-host-key">>,
	Password = <<"sni-host-password">>,
	Seed = <<"ticket-seed">>,
	logger:add_primary_filter(Name, {fun(Event, _Args) -> Self ! {Name, Event}, ignore end, undefined}),
	%% A bare hostname is not a host entry. The password on the
	%% next host must still be absent from the log.
	Opts = [
		{sni_hosts, [
			"example.org",
			{"example.com", [
				{key, Key},
				{password, Password}
			]}
		]},
		{stateless_tickets_seed, Seed}
	],
	try
		{error, _} = ranch:start_listener(Name,
			ranch_listen_error_transport, #{socket_opts => Opts},
			echo_protocol, []),
		receive
			{Name, #{msg := {Format, Args}}} when is_list(Format) ->
				Msg = iolist_to_binary(io_lib:format(Format, Args)),
				nomatch = binary:match(Msg, Key),
				nomatch = binary:match(Msg, Password),
				nomatch = binary:match(Msg, Seed)
		after 1000 ->
			error(timeout)
		end
	after
		logger:remove_primary_filter(Name)
	end,
	ok.

misc_trace_acceptors(_) ->
	doc("trace_acceptors returns the raw Transport:accept/2 error."),
	Name = ?FUNCTION_NAME,
	{ok, _} = ranch:start_listener(Name,
		ranch_accept_error_transport, #{num_acceptors => 1},
		echo_protocol, []),
	[Pid] = ranch:procs(Name, acceptors),
	#{elapsed := Elapsed, errors := Errors} = ranch:trace_acceptors(Name),
	?assert(is_integer(Elapsed)),
	?assert(Elapsed >= 0),
	?assert(Elapsed < 1000000),
	[{Pid, econnaborted}, {Pid, econnaborted}, {Pid, econnaborted},
		{Pid, econnaborted}, {Pid, econnaborted}] = Errors,
	[] = trace_acceptor_sessions(Pid),
	[] = trace_acceptor_sessions({ranch_accept_error_transport, accept, 2}),
	ok.

misc_trace_acceptors_timeout(_) ->
	doc("trace_acceptors returns at the deadline when accept blocks."),
	Name = ?FUNCTION_NAME,
	{ok, _} = ranch:start_listener(Name,
		ranch_erlang_transport, #{num_acceptors => 1},
		echo_protocol, []),
	#{elapsed := Elapsed, errors := []}
		= ranch:trace_acceptors(Name, #{timeout => 200}),
	?assert(Elapsed >= 150000),
	?assert(Elapsed < 2000000),
	ok.

misc_trace_acceptors_mailbox(_) ->
	doc("No accept trace messages are left in the caller mailbox."),
	Name = ?FUNCTION_NAME,
	{ok, _} = ranch:start_listener(Name,
		ranch_accept_error_transport, #{num_acceptors => 10},
		echo_protocol, []),
	#{errors := Errors}
		= ranch:trace_acceptors(Name, #{timeout => 0, limit => 100}),
	100 = length(Errors),
	[] = trace_messages(),
	ok.

trace_messages() ->
	{messages, Messages} = process_info(self(), messages),
	[M || M <- Messages, is_tuple(M), element(1, M) =:= trace].

misc_trace_acceptors_suspended(_) ->
	doc("trace_acceptors on a suspended listener returns no errors."),
	Name = ?FUNCTION_NAME,
	{ok, _} = ranch:start_listener(Name, ranch_tcp, #{}, echo_protocol, []),
	ok = ranch:suspend_listener(Name),
	#{elapsed := 0, errors := []} = ranch:trace_acceptors(Name),
	ok.

misc_trace_acceptors_caller_down(_) ->
	doc("The tracer stops when its caller is killed."),
	Name = ?FUNCTION_NAME,
	{ok, _} = ranch:start_listener(Name,
		ranch_erlang_transport, #{num_acceptors => 1},
		echo_protocol, []),
	[Acceptor] = ranch:procs(Name, acceptors),
	Pid = spawn(fun() ->
		ranch:trace_acceptors(Name, #{timeout => 60000})
	end),
	_ = wait_trace_session(Acceptor),
	true = is_process_alive(Pid),
	exit(Pid, kill),
	ok = wait_no_trace_session(Acceptor),
	ok.

wait_no_trace_session(Acceptor) ->
	wait_no_trace_session(Acceptor, 50).

wait_no_trace_session(_Acceptor, 0) ->
	error(traced);
wait_no_trace_session(Acceptor, Left) ->
	case trace_acceptor_sessions(Acceptor) of
		[] ->
			ok;
		_ ->
			timer:sleep(10),
			wait_no_trace_session(Acceptor, Left - 1)
	end.

wait_trace_session(Acceptor) ->
	wait_trace_session(Acceptor, 50).

wait_trace_session(_Acceptor, 0) ->
	error(no_trace_session);
wait_trace_session(Acceptor, Left) ->
	case trace_acceptor_sessions(Acceptor) of
		[Session] ->
			Session;
		[] ->
			timer:sleep(10),
			wait_trace_session(Acceptor, Left - 1)
	end.

trace_acceptor_sessions(Subject) ->
	case trace:session_info(Subject) of
		undefined ->
			[];
		Sessions ->
			[S || {ranch_trace_acceptors, _} = S <- Sessions]
	end.

%% ssl.

ssl_accept_error(_) ->
	doc("Acceptor must not crash if client disconnects in the middle of SSL handshake."),
	Name = ?FUNCTION_NAME,
	Opts = ct_helper:get_certs_from_ets(),
	{ok, ListenerSup} = ranch:start_listener(Name,
		ranch_ssl, #{num_acceptors => 1, socket_opts => Opts},
		echo_protocol, []),
	Port = ranch:get_port(Name),
	ListenerSupChildren = supervisor:which_children(ListenerSup),
	{_, AcceptorsSup, _, _} = lists:keyfind(ranch_acceptors_sup, 1, ListenerSupChildren),
	[{{acceptor, _, _}, AcceptorPid, _, _}] = supervisor:which_children(AcceptorsSup),
	true = is_process_alive(AcceptorPid),
	{ok, Socket} = gen_tcp:connect("localhost", Port, [binary, {active, false}, {packet, raw}]),
	ok = gen_tcp:close(Socket),
	receive after 500 -> ok end,
	true = is_process_alive(AcceptorPid),
	ok = ranch:stop_listener(Name).

ssl_10_acceptors_10_listen_sockets(_) ->
	case do_windows_reuseport() of
		{skip, _} = Skip ->
			Skip;
		ok ->
			ok = do_ssl_10_acceptors_10_listen_sockets()
	end.

do_ssl_10_acceptors_10_listen_sockets() ->
	doc("Ensure that we can use 10 listen sockets across 10 acceptors with SSL."),
	Name = ?FUNCTION_NAME,
	Opts = ct_helper:get_certs_from_ets(),
	{ok, ListenerSupPid} = ranch:start_listener(Name,
		ranch_ssl, #{
			num_acceptors => 10,
			num_listen_sockets => 10,
			socket_opts => [{reuseport, true}|Opts]},
		echo_protocol, []),
	10 = length(do_get_listener_sockets(ListenerSupPid)),
	ok = ranch:stop_listener(Name),
	?assertError(badarg, ranch:get_port(Name)),
	ok.

ssl_many_listen_sockets_no_reuseport(_) ->
	doc("Confirm that ranch:start_listener/5 fails when reuseport is disabled with SSL."),
	Name = ?FUNCTION_NAME,
	Opts = ct_helper:get_certs_from_ets(),
	{error, eaddrinuse} = ranch:start_listener(Name,
		ranch_ssl, #{
			num_acceptors => 10,
			num_listen_sockets => 10,
			socket_opts => [{reuseport, false}|Opts]},
		echo_protocol, []),
	?assertError(badarg, ranch:get_port(Name)),
	ok.

ssl_active_echo(_) ->
	doc("Ensure that active mode works with SSL transport."),
	Name = ?FUNCTION_NAME,
	Opts = ct_helper:get_certs_from_ets(),
	{ok, _} = ranch:start_listener(Name,
		ranch_ssl, Opts ++ [{verify, verify_none}],
		active_echo_protocol, []),
	Port = ranch:get_port(Name),
	{ok, Socket} = ssl:connect("localhost", Port, [
		binary, {active, false}, {packet, raw},
		{verify, verify_none}, {versions, ['tlsv1.2']}]),
	ok = ssl:send(Socket, <<"SSL Ranch is working!">>),
	{ok, <<"SSL Ranch is working!">>} = ssl:recv(Socket, 21, 1000),
	ok = ranch:stop_listener(Name),
	{error, closed} = ssl:recv(Socket, 0, 1000),
	%% Make sure the listener stopped.
	?assertError(badarg, ranch:get_port(Name)),
	ok.

ssl_active_n_echo(_) ->
	case do_get_ssl_version() >= {9, 2, 0} of
		true ->
			do_ssl_active_n_echo();
		false ->
			{skip, "No Active N support."}
	end.

do_ssl_active_n_echo() ->
	doc("Ensure that active N mode works with SSL transport."),
	Name = ?FUNCTION_NAME,
	Opts = ct_helper:get_certs_from_ets(),
	{ok, _} = ranch:start_listener(Name,
		ranch_ssl, Opts ++ [{verify, verify_none}],
		batch_echo_protocol, [{batch_size, 3}]),
	Port = ranch:get_port(Name),
	{ok, Socket} = ssl:connect("localhost", Port, [
		binary, {active, false}, {packet, raw},
		{verify, verify_none}, {versions, ['tlsv1.2']}]),
	ok = ssl:send(Socket, <<"One">>),
	{ok, <<"OK">>} = ssl:recv(Socket, 2, 1000),
	ok = ssl:send(Socket, <<"Two">>),
	{ok, <<"OK">>} = ssl:recv(Socket, 2, 1000),
	ok = ssl:send(Socket, <<"Three">>),
	{ok, <<"OK">>} = ssl:recv(Socket, 2, 1000),
	{ok, <<"OneTwoThree">>} = ssl:recv(Socket, 11, 1000),
	ok = ranch:stop_listener(Name),
	{error, closed} = ssl:recv(Socket, 0, 1000),
	%% Make sure the listener stopped.
	?assertError(badarg, ranch:get_port(Name)),
	ok.

ssl_echo(_) ->
	doc("Ensure that passive mode works with SSL transport."),
	Name = ?FUNCTION_NAME,
	Opts = ct_helper:get_certs_from_ets(),
	{ok, _} = ranch:start_listener(Name,
		ranch_ssl, Opts ++ [{verify, verify_none}],
		echo_protocol, []),
	Port = ranch:get_port(Name),
	{ok, Socket} = ssl:connect("localhost", Port, [
		binary, {active, false}, {packet, raw},
		{verify, verify_none}, {versions, ['tlsv1.2']}]),
	ok = ssl:send(Socket, <<"SSL Ranch is working!">>),
	{ok, <<"SSL Ranch is working!">>} = ssl:recv(Socket, 21, 1000),
	ok = ranch:stop_listener(Name),
	{error, closed} = ssl:recv(Socket, 0, 1000),
	%% Make sure the listener stopped.
	?assertError(badarg, ranch:get_port(Name)),
	ok.

ssl_inet_backend_socket(_) ->
	doc("TLS listen keeps a leading socket inet_backend."),
	case os:type() of
		{win32, nt} ->
			{skip, "No socket backend support"};
		_ ->
			Name = ?FUNCTION_NAME,
			Opts = ct_helper:get_certs_from_ets(),
			{ok, ListenerSup} = ranch:start_listener(Name,
				ranch_ssl, #{socket_opts => [{inet_backend, socket}|Opts]},
				echo_protocol, []),
			{_, AcceptorsSup, _, _} = lists:keyfind(ranch_acceptors_sup, 1,
				supervisor:which_children(ListenerSup)),
			{dictionary, Dict} = process_info(AcceptorsSup, dictionary),
			{lsockets, [{1, LSock}]} = lists:keyfind(lsockets, 1, Dict),
			Sock = case LSock of
				{sslsocket, nil, {S, _}} ->
					S;
				_ ->
					element(2, LSock)
			end,
			{'$inet', gen_tcp_socket, _} = Sock,
			true = is_integer(ranch:get_port(Name)),
			ok = ranch:stop_listener(Name)
	end.

ssl_dtls_echo(_) ->
	doc("Ensure that passive mode works with SSL transport."),
	Name = ?FUNCTION_NAME,
	%% We are using DTLS so the version should be 'dtlsv1.2'.
	%% But since we don't really need it we simply don't set 'versions'.
	Opts = ct_helper:get_certs_from_ets() -- [{versions, ['tlsv1.2']}],
	{ok, _} = ranch:start_listener(Name,
		ranch_ssl, Opts ++ [{protocol, dtls}, {verify, verify_none}],
		echo_protocol, []),
	Port = ranch:get_port(Name),
	{ok, Socket} = ssl:connect("localhost", Port, [
		binary, {active, false}, {protocol, dtls},
		{verify, verify_none}]),
	ok = ssl:send(Socket, <<"SSL Ranch is working!">>),
	{ok, <<"SSL Ranch is working!">>} = ssl:recv(Socket, 21, 1000),
	ok = ranch:stop_listener(Name),
	{error, closed} = ssl:recv(Socket, 0, 1000),
	%% Make sure the listener stopped.
	?assertError(badarg, ranch:get_port(Name)),
	ok.

ssl_handshake(_) ->
	doc("Ensure that multiple steps handshake works with SSL transport."),
	Name = ?FUNCTION_NAME,
	{CaCert1, Cert1, Key1} = ct_helper:make_certs(),
	{CaCert2, Cert2, Key2} = ct_helper:make_certs(),
	Opts1 = [{cert, Cert1}, {key, Key1}, {cacerts, [CaCert1]},
		{verify, verify_none}, {fail_if_no_peer_cert, false}],
	Opts2 = [{cert, Cert2}, {key, Key2}, {cacerts, [CaCert2]},
		{verify, verify_none}, {fail_if_no_peer_cert, false}],
	DefaultOpts = ct_helper:get_certs_from_ets(),
	{ok, _} = ranch:start_listener(Name,
		ranch_ssl, [{handshake, hello}|DefaultOpts],
		handshake_protocol, #{"ranch1" => Opts1, "ranch2" => Opts2}),
	Port = ranch:get_port(Name),
	{ok, Socket1} = ssl:connect("localhost", Port, [
		binary, {active, false}, {packet, raw},
		{verify, verify_none}, {versions, ['tlsv1.2']},
		{server_name_indication, "ranch1"}], 5000),
	{ok, Cert1} = ssl:peercert(Socket1),
	ok = ssl:send(Socket1, <<"SSL Ranch is working!">>),
	{ok, <<"SSL Ranch is working!">>} = ssl:recv(Socket1, 21, 1000),
	{ok, Socket2} = ssl:connect("localhost", Port, [
		binary, {active, false}, {packet, raw},
		{verify, verify_none}, {versions, ['tlsv1.2']},
		{server_name_indication, "ranch2"}], 5000),
	{ok, Cert2} = ssl:peercert(Socket2),
	ok = ssl:send(Socket2, <<"SSL Ranch is working!">>),
	{ok, <<"SSL Ranch is working!">>} = ssl:recv(Socket2, 21, 1000),
	ok = ranch:stop_listener(Name),
	{error, closed} = ssl:recv(Socket1, 0, 1000),
	{error, closed} = ssl:recv(Socket2, 0, 1000),
	%% Make sure the listener stopped.
	?assertError(badarg, ranch:get_port(Name)),
	ok.

ssl_handshake_error(_) ->
	doc("Acceptor must not crash if client disconnects in the middle of SSL handshake."),
	Name = ?FUNCTION_NAME,
	Opts = ct_helper:get_certs_from_ets(),
	{ok, _} = ranch:start_listener(Name,
		ranch_ssl, #{num_acceptors => 1, socket_opts => Opts},
		echo_protocol, []),
	Port = ranch:get_port(Name),
	{ok, Socket} = gen_tcp:connect("localhost", Port, [binary, {active, false}, {packet, raw}]),
	receive after 500 -> ok end,
	[ConnPid] = ranch:procs(Name, connections),
	ConnMon = monitor(process, ConnPid),
	ok = gen_tcp:send(Socket, <<"GARBAGE">>),
	ok = gen_tcp:close(Socket),
	receive
		{'DOWN', ConnMon, process, ConnPid, R} ->
			{shutdown, {_, _}} = R
	after 1000 ->
		error(timeout)
	end,
	receive after 500 -> ok end,
	ok = ranch:stop_listener(Name),
	%% Make sure the listener stopped.
	?assertError(badarg, ranch:get_port(Name)),
	ok.

ssl_local_echo(_) ->
	case do_os_supports_local_sockets() of
		true ->
			do_ssl_local_echo();
		false ->
			{skip, "No local socket support."}
	end.

do_ssl_local_echo() ->
	doc("Ensure that listening on a local socket works with SSL transport."),
	SockFile = do_tempname(),
	try
		Name = ?FUNCTION_NAME,
		Opts = ct_helper:get_certs_from_ets(),
		{ok, _} = ranch:start_listener(Name,
			ranch_ssl, #{socket_opts => [{ip, {local, SockFile}}|Opts] ++ [{verify, verify_none}]},
			echo_protocol, []),
		undefined = ranch:get_port(Name),
		{ok, Socket} = ssl:connect({local, SockFile}, 0, [
			binary, {active, false}, {packet, raw},
			{verify, verify_none}, {versions, ['tlsv1.2']}]),
		ok = ssl:send(Socket, <<"SSL Ranch is working!">>),
		{ok, <<"SSL Ranch is working!">>} = ssl:recv(Socket, 21, 1000),
		ok = ranch:stop_listener(Name),
		{error, closed} = ssl:recv(Socket, 0, 1000),
		%% Make sure the listener stopped.
		?assertError(badarg, ranch:get_port(Name)),
		%% Make sure the socket file is removed.
		{error, enoent} = file:read_file_info(SockFile),
		ok
	after
		file:delete(SockFile)
	end.

ssl_sni_echo(_) ->
	doc("Ensure that SNI works with SSL transport."),
	Name = ?FUNCTION_NAME,
	Opts = ct_helper:get_certs_from_ets(),
	{ok, _} = ranch:start_listener(Name,
		ranch_ssl, [{sni_hosts, [{"localhost", Opts ++ [{verify, verify_none}]}]}],
		echo_protocol, []),
	Port = ranch:get_port(Name),
	{ok, Socket} = ssl:connect("localhost", Port, [
		binary, {active, false}, {packet, raw},
		{verify, verify_none}, {versions, ['tlsv1.2']}]),
	ok = ssl:send(Socket, <<"SSL Ranch is working!">>),
	{ok, <<"SSL Ranch is working!">>} = ssl:recv(Socket, 21, 1000),
	ok = ranch:stop_listener(Name),
	{error, closed} = ssl:recv(Socket, 0, 1000),
	%% Make sure the listener stopped.
	?assertError(badarg, ranch:get_port(Name)),
	ok.

ssl_sni_fail(_) ->
	doc("Ensure that connection fails when host is not in SNI list."),
	Name = ?FUNCTION_NAME,
	Opts = ct_helper:get_certs_from_ets(),
	{ok, _} = ranch:start_listener(Name,
		ranch_ssl, [{sni_hosts, [{"pouet", Opts}]}],
		echo_protocol, []),
	Port = ranch:get_port(Name),
	{error, _} = ssl:connect("localhost", Port, [
		binary, {active, false}, {packet, raw},
		{verify, verify_none}]),
	ok = ranch:stop_listener(Name),
	%% Make sure the listener stopped.
	?assertError(badarg, ranch:get_port(Name)),
	ok.

ssl_tls_psk(_) ->
	doc("Ensure that TLS-PSK works without certificate."),
	Name = ?FUNCTION_NAME,
	Ciphers = [#{cipher => aes_256_gcm, key_exchange => psk, mac => aead, prf => sha384}],
	LookupFun = {fun psk_lookup_helper/3, <<"shared_secret">>},
	{ok, _} = ranch:start_listener(Name,
		ranch_ssl, [{ciphers, Ciphers}, {user_lookup_fun, LookupFun}, {versions, ['tlsv1.2']}],
		echo_protocol, []),
	Port = ranch:get_port(Name),
	{ok, Socket} = ssl:connect("localhost", Port, [
		binary, {active, false}, {ciphers, Ciphers},
		{user_lookup_fun, LookupFun}, {verify, verify_none}, {versions, ['tlsv1.2']}
	]),
	ok = ssl:send(Socket, <<"SSL Ranch is working!">>),
	{ok, <<"SSL Ranch is working!">>} = ssl:recv(Socket, 21, 1000),
	ok = ranch:stop_listener(Name),
	{error, closed} = ssl:recv(Socket, 0, 1000),
	%% Make sure the listener stopped.
	?assertError(badarg, ranch:get_port(Name)),
	ok.

ssl_tls_psk_fail(_) ->
	doc("Ensure that TLS-PSK filed for different shared keys."),
	Name = ?FUNCTION_NAME,
	Ciphers = [#{cipher => aes_256_gcm, key_exchange => psk, mac => aead, prf => sha384}],
	ServerLookupFun = {fun psk_lookup_helper/3, <<"server_secret">>},
	ClientLookupFun = {fun psk_lookup_helper/3, <<"client_secret">>},
	{ok, _} = ranch:start_listener(Name,
		ranch_ssl, [{ciphers, Ciphers}, {user_lookup_fun, ServerLookupFun}, {versions, ['tlsv1.2']}],
		echo_protocol, []),
	Port = ranch:get_port(Name),
	{error, _} = ssl:connect("localhost", Port, [
		binary, {active, false}, {ciphers, Ciphers},
		{user_lookup_fun, ClientLookupFun}, {verify, verify_none}, {versions, ['tlsv1.2']}
	]),
	ok = ranch:stop_listener(Name),
	%% Make sure the listener stopped.
	?assertError(badarg, ranch:get_port(Name)),
	ok.

psk_lookup_helper(psk, _PskIdentity, UserState) ->
	{ok, UserState}.

ssl_upgrade_from_tcp(_) ->
	doc("Ensure a TCP socket can be upgraded to SSL"),
	Name = ?FUNCTION_NAME,
	{ok, _} = ranch:start_listener(Name,
		ranch_tcp, #{},
		ssl_upgrade_protocol, []),
	Port = ranch:get_port(Name),
	{ok, Socket} = gen_tcp:connect("localhost", Port,
		[binary, {active, false}, {packet, raw}]),
	ok = gen_tcp:send(Socket, <<"ECHO Before upgrading to SSL">>),
	{ok, <<"Before upgrading to SSL">>} = gen_tcp:recv(Socket, 23, 1000),
	ok = gen_tcp:send(Socket, <<"UPGRADE">>),
	{ok, <<"READY">>} = gen_tcp:recv(Socket, 5, 1000),
	{ok, SslSocket} = ssl:connect(Socket,
		[{verify, verify_none}, {versions, ['tlsv1.2']}],
		5000),
	ok = ssl:send(SslSocket, <<"ECHO After upgrading to SSL">>),
	{ok, <<"After upgrading to SSL">>} = ssl:recv(SslSocket, 22, 1000),
	ok = ranch:stop_listener(Name),
	{error, closed} = ssl:recv(SslSocket, 0, 1000),
	?assertError(badarg, ranch:get_port(Name)),
	ok.

ssl_graceful(_) ->
	doc("Ensure suspending and resuming of listeners does not kill active connections."),
	Name = ?FUNCTION_NAME,
	Opts = ct_helper:get_certs_from_ets(),
	{ok, _} = ranch:start_listener(Name,
		ranch_ssl, Opts ++ [{verify, verify_none}],
		echo_protocol, []),
	Port = ranch:get_port(Name),
	%% Make sure connections with a fresh listener work.
	running = ranch:get_status(Name),
	{ok, Socket1} = ssl:connect("localhost", Port, [
		binary, {active, false}, {packet, raw},
		{verify, verify_none}, {versions, ['tlsv1.2']}]),
	ok = ssl:send(Socket1, <<"SSL with fresh listener">>),
	{ok, <<"SSL with fresh listener">>} = ssl:recv(Socket1, 23, 1000),
	%% Suspend listener, make sure established connections keep running.
	ok = ranch:suspend_listener(Name),
	suspended = ranch:get_status(Name),
	ok = ssl:send(Socket1, <<"SSL with suspended listener">>),
	{ok, <<"SSL with suspended listener">>} = ssl:recv(Socket1, 27, 1000),
	%% Make sure new connections are refused on the suspended listener.
	{error, econnrefused} = ssl:connect("localhost", Port, [
		binary, {active, false}, {packet, raw},
		{verify, verify_none}, {versions, ['tlsv1.2']}]),
	%% Make sure transport options can be changed when listener is suspended.
	ok = ranch:set_transport_options(Name, #{socket_opts => [{port, Port}|Opts] ++ [{verify, verify_none}]}),
	%% Resume listener, make sure connections can be established again.
	ok = ranch:resume_listener(Name),
	running = ranch:get_status(Name),
	{ok, Socket2} = ssl:connect("localhost", Port, [
		binary, {active, false}, {packet, raw},
		{verify, verify_none}, {versions, ['tlsv1.2']}]),
	ok = ssl:send(Socket2, <<"SSL with resumed listener">>),
	{ok, <<"SSL with resumed listener">>} = ssl:recv(Socket2, 25, 1000),
	ok = ranch:stop_listener(Name),
	{error, closed} = ssl:recv(Socket1, 0, 1000),
	{error, closed} = ssl:recv(Socket2, 0, 1000),
	?assertError(badarg, ranch:get_port(Name)),
	ok.

ssl_getopts_capability(_) ->
	doc("Ensure getopts/2 capability."),
	Name=?FUNCTION_NAME,
	Opts=ct_helper:get_certs_from_ets(),
	{ok, _} = ranch:start_listener(Name,
		ranch_ssl, Opts ++ [{verify, verify_none}],
		transport_capabilities_protocol, []),
	Port=ranch:get_port(Name),
	{ok, Socket} = ssl:connect("localhost", Port, [
		binary, {active, false}, {packet, raw},
		{verify, verify_none}, {versions, ['tlsv1.2']}]),
	ok=ssl:send(Socket, <<"getopts/2">>),
	{ok, <<"OK">>}=ssl:recv(Socket, 0, 1000),
	ok=ranch:stop_listener(Name),
	{error, closed}=ssl:recv(Socket, 0, 1000),
	?assertError(badarg, ranch:get_port(Name)),
	ok.

ssl_peercert(_) ->
	doc("Ensure ranch_ssl returns the peer certificate and the negotiated protocol."),
	Name = ?FUNCTION_NAME,
	{_, ClientCert, ClientKey} = ct_helper:make_certs(),
	Opts = ct_helper:get_certs_from_ets() ++ [
		{fail_if_no_peer_cert, true},
		{alpn_preferred_protocols, [<<"ranch">>]}
	],
	{ok, _} = ranch:start_listener(Name,
		ranch_ssl, Opts,
		ssl_info_protocol, self()),
	Port = ranch:get_port(Name),
	{ok, Socket} = ssl:connect("localhost", Port, [
		binary, {active, false}, {packet, raw},
		{cert, ClientCert}, {key, ClientKey},
		{alpn_advertised_protocols, [<<"ranch">>]},
		{verify, verify_none}, {versions, ['tlsv1.2']}], 5000),
	receive
		{_, {ok, ClientCert}, {ok, <<"ranch">>}} ->
			ok
	after 5000 ->
		error(timeout)
	end,
	ok = ssl:close(Socket),
	ok = ranch:stop_listener(Name),
	?assertError(badarg, ranch:get_port(Name)),
	ok.

ssl_getstat_capability(_) ->
	doc("Ensure getstat/1,2 capability."),
	Name=?FUNCTION_NAME,
	Opts=ct_helper:get_certs_from_ets(),
	{ok, _} = ranch:start_listener(Name,
		ranch_ssl, Opts ++ [{verify, verify_none}],
		transport_capabilities_protocol, []),
	Port=ranch:get_port(Name),
	{ok, Socket} = ssl:connect("localhost", Port, [
		binary, {active, false}, {packet, raw},
		{verify, verify_none}, {versions, ['tlsv1.2']}]),
	ok=ssl:send(Socket, <<"getstat/1">>),
	{ok, <<"OK">>}=ssl:recv(Socket, 0, 1000),
	ok=ssl:send(Socket, <<"getstat/2">>),
	{ok, <<"OK">>}=ssl:recv(Socket, 0, 1000),
	ok=ranch:stop_listener(Name),
	{error, closed}=ssl:recv(Socket, 0, 1000),
	?assertError(badarg, ranch:get_port(Name)),
	ok.

ssl_error_eaddrinuse(_) ->
	doc("Ensure that failure due to an eaddrinuse returns a compact readable error."),
	Name = ?FUNCTION_NAME,
	Opts = ct_helper:get_certs_from_ets(),
	{ok, _} = ranch:start_listener(Name,
		ranch_ssl, Opts,
		active_echo_protocol, []),
	Port = ranch:get_port(Name),
	{error, eaddrinuse} = ranch:start_listener({Name, fails},
		ranch_ssl, [{port, Port}|Opts],
		active_echo_protocol, []),
	ok = ranch:stop_listener(Name),
	%% Make sure the listener stopped.
	?assertError(badarg, ranch:get_port(Name)),
	ok.

ssl_error_no_cert(_) ->
	doc("Ensure that failure due to missing certificate returns a compact readable error."),
	{error, no_cert} = ranch:start_listener(?FUNCTION_NAME,
		ranch_ssl, #{},
		active_echo_protocol, []),
	ok.

ssl_error_eacces(_) ->
	case os:type() of
		{win32, nt} ->
			{skip, "No privileged ports."};
		{unix, darwin} ->
			{skip, "No privileged ports."};
		_ ->
			doc("Ensure that failure due to an eacces returns a compact readable error."),
			Name = ?FUNCTION_NAME,
			Opts = ct_helper:get_certs_from_ets(),
			{error, eacces} = ranch:start_listener(Name,
				ranch_ssl, [{port, 283}|Opts],
				active_echo_protocol, []),
			ok
	end.

ssl_client_renegotiation(_) ->
	doc("A normal TLS listener disables client renegotiation."),
	Name = ?FUNCTION_NAME,
	Opts = ct_helper:get_certs_from_ets() ++ [{verify, verify_none}],
	{error, renegotiation_rejected} =
		do_ssl_listen_client_renegotiation(Name, Opts),
	ok = ranch:stop_listener(Name).

ssl_client_renegotiation_tls13(_) ->
	doc("TLS 1.3 does not get client_renegotiation forced in."),
	Name = ?FUNCTION_NAME,
	Self = self(),
	logger:add_primary_filter(Name, {fun (Event, _Args) ->
		Self ! {Name, Event},
		ignore
	end, undefined}),
	Opts = ct_helper:get_certs_from_ets() ++ [{versions, ['tlsv1.3']}],
	try
		{ok, _} = ranch:start_listener(Name,
			ranch_ssl, #{socket_opts => Opts},
			echo_protocol, []),
		receive
			{Name, #{msg := {_, [{client_renegotiation, _}]}}} ->
				error(forced_client_renegotiation)
		after 0 ->
			ok
		end
	after
		logger:remove_primary_filter(Name),
		_ = ranch:stop_listener(Name)
	end.

do_ssl_listen_client_renegotiation(Name, Opts) ->
	{ok, _} = ranch:start_listener(Name,
		ranch_ssl, #{socket_opts => Opts},
		echo_protocol, []),
	Port = ranch:get_port(Name),
	{ok, Socket} = ssl:connect("localhost", Port, [
		binary, {active, false}, {packet, raw},
		{verify, verify_none}, {versions, ['tlsv1.2']}]),
	Result = ssl:renegotiate(Socket),
	ok = ssl:close(Socket),
	Result.

ssl_unsupported_tlsv13_options(_) ->
	doc("Ensure that a listener can be started when TLSv1.3 is "
	    "the only protocol and unsupported options are present."),
	CheckOpts = [
		{beast_mitigation, one_n_minus_one},
		{client_renegotiation, true},
		{next_protocols_advertised, [<<"dummy">>]},
		{padding_check, true},
		{psk_identity, "dummy"},
		{secure_renegotiate, true},
		{reuse_session, fun (_, _, _, _) -> true end},
		{reuse_sessions, true},
		{user_lookup_fun, {fun (_, _, _) -> error end, <<"dummy">>}}
	],
	Name = ?FUNCTION_NAME,
	Opts = ct_helper:get_certs_from_ets() ++ [{versions, ['tlsv1.3']}],
	ok = lists:foreach(
		fun (CheckOpt) ->
			Opts1 = Opts ++ [CheckOpt],
			{error, {options, incompatible, _}} = ssl:listen(0, Opts1),
			{ok, _} = ranch:start_listener(Name,
				ranch_ssl, #{socket_opts => Opts1},
				echo_protocol, []),
			ok = ranch:stop_listener(Name)
		end,
		CheckOpts
	),
	ok.

%% tcp.

tcp_10_acceptors_10_listen_sockets(Config) ->
	case do_windows_reuseport() of
		{skip, _} = Skip ->
			Skip;
		ok ->
			case do_backend_honors_reuseport(config(socket_opts, Config)) of
				true ->
					ok = do_tcp_10_acceptors_10_listen_sockets(Config);
				false ->
					{skip, "Socket backend ignores reuseport before OTP 29."}
			end
	end.

do_tcp_10_acceptors_10_listen_sockets(Config) ->
	doc("Ensure that we can use 10 listen sockets across 10 acceptors with TCP."),
	Name = ?FUNCTION_NAME,
	SockOpts = config(socket_opts, Config),
	Self = self(),
	Tag = make_ref(),
	{ok, _} = ranch:start_listener(Name,
		ranch_tcp, #{
			num_acceptors => 10,
			num_listen_sockets => 10,
			socket_opts => SockOpts ++ [{reuseport, true}],
			post_listen_callback => fun (LSocket) -> Self ! {Tag, LSocket}, ok end},
		echo_protocol, []),
	LSockets = [receive {Tag, LSocket} -> LSocket after 1000 -> error(timeout) end
		|| _ <- lists:seq(1, 10)],
	10 = length(LSockets),
	10 = length(lists:usort(LSockets)),
	ok = ranch:stop_listener(Name),
	?assertError(badarg, ranch:get_port(Name)),
	ok.

tcp_many_listen_sockets_no_reuseport(Config) ->
	case do_backend_honors_reuseport(config(socket_opts, Config)) of
		true ->
			ok = do_tcp_many_listen_sockets_no_reuseport(Config);
		false ->
			{skip, "Socket backend ignores reuseport before OTP 29."}
	end.

do_tcp_many_listen_sockets_no_reuseport(Config) ->
	doc("Confirm that ranch:start_listener/5 fails when reuseport is disabled with TCP."),
	Name = ?FUNCTION_NAME,
	SockOpts = config(socket_opts, Config),
	{error, eaddrinuse} = ranch:start_listener(Name,
		ranch_tcp, #{
			num_acceptors => 10,
			num_listen_sockets => 10,
			socket_opts => SockOpts ++ [{reuseport, false}]},
		echo_protocol, []),
	?assertError(badarg, ranch:get_port(Name)),
	ok.

tcp_active_echo(Config) ->
	doc("Ensure that active mode works with TCP transport."),
	Name = ?FUNCTION_NAME,
	SockOpts = config(socket_opts, Config),
	{ok, _} = ranch:start_listener(Name,
		ranch_tcp, #{socket_opts => SockOpts},
		active_echo_protocol, []),
	Port = ranch:get_port(Name),
	{ok, Socket} = gen_tcp:connect("localhost", Port, [binary, {active, false}, {packet, raw}]),
	ok = gen_tcp:send(Socket, <<"TCP Ranch is working!">>),
	{ok, <<"TCP Ranch is working!">>} = gen_tcp:recv(Socket, 21, 1000),
	ok = ranch:stop_listener(Name),
	{error, closed} = gen_tcp:recv(Socket, 0, 1000),
	%% Make sure the listener stopped.
	?assertError(badarg, ranch:get_port(Name)),
	ok.

tcp_active_n_echo(Config) ->
	doc("Ensure that active N mode works with TCP transport."),
	Name = ?FUNCTION_NAME,
	SockOpts = config(socket_opts, Config),
	{ok, _} = ranch:start_listener(Name,
		ranch_tcp, #{socket_opts => SockOpts},
		batch_echo_protocol, [{batch_size, 3}]),
	Port = ranch:get_port(Name),
	{ok, Socket} = gen_tcp:connect("localhost", Port, [binary, {active, false}, {packet, raw}]),
	ok = gen_tcp:send(Socket, <<"One">>),
	{ok, <<"OK">>} = gen_tcp:recv(Socket, 2, 1000),
	ok = gen_tcp:send(Socket, <<"Two">>),
	{ok, <<"OK">>} = gen_tcp:recv(Socket, 2, 1000),
	ok = gen_tcp:send(Socket, <<"Three">>),
	{ok, <<"OK">>} = gen_tcp:recv(Socket, 2, 1000),
	{ok, <<"OneTwoThree">>} = gen_tcp:recv(Socket, 11, 1000),
	ok = ranch:stop_listener(Name),
	{error, closed} = gen_tcp:recv(Socket, 0, 1000),
	%% Make sure the listener stopped.
	?assertError(badarg, ranch:get_port(Name)),
	ok.

tcp_echo(Config) ->
	doc("Ensure that passive mode works with TCP transport."),
	Name = ?FUNCTION_NAME,
	SockOpts = config(socket_opts, Config),
	{ok, _} = ranch:start_listener(Name,
		ranch_tcp, #{socket_opts => SockOpts},
		echo_protocol, []),
	Port = ranch:get_port(Name),
	{ok, Socket} = gen_tcp:connect("localhost", Port, [binary, {active, false}, {packet, raw}]),
	ok = gen_tcp:send(Socket, <<"TCP Ranch is working!">>),
	{ok, <<"TCP Ranch is working!">>} = gen_tcp:recv(Socket, 21, 1000),
	ok = ranch:stop_listener(Name),
	{error, closed} = gen_tcp:recv(Socket, 0, 1000),
	%% Make sure the listener stopped.
	?assertError(badarg, ranch:get_port(Name)),
	ok.

tcp_local_echo(_) ->
	case do_os_supports_local_sockets() of
		true ->
			do_tcp_local_echo();
		false ->
			{skip, "No local socket support."}
	end.

do_tcp_local_echo() ->
	doc("Ensure that listening on a local socket works with TCP transport."),
	SockFile = do_tempname(),
	try
		Name = ?FUNCTION_NAME,
		{ok, _} = ranch:start_listener(Name,
			ranch_tcp, #{socket_opts => [{ip, {local, SockFile}}]},
			echo_protocol, []),
		undefined = ranch:get_port(Name),
		{ok, Socket} = gen_tcp:connect({local, SockFile}, 0, [binary, {active, false}, {packet, raw}]),
		ok = gen_tcp:send(Socket, <<"TCP Ranch is working!">>),
		{ok, <<"TCP Ranch is working!">>} = gen_tcp:recv(Socket, 21, 1000),
		ok = ranch:stop_listener(Name),
		{error, closed} = gen_tcp:recv(Socket, 0, 1000),
		%% Make sure the listener stopped.
		?assertError(badarg, ranch:get_port(Name)),
		%% Make sure the socket file is removed.
		{error, enoent} = file:read_file_info(SockFile),
		ok
	after
		file:delete(SockFile)
	end.

tcp_closed_listen_socket(_) ->
	doc("Closing a socket-backend listen socket restarts the acceptors."),
	case os:type() of
		{win32, nt} ->
			{skip, "No socket backend support"};
		_ ->
			Name = ?FUNCTION_NAME,
			{ok, ListenerSup} = ranch:start_listener(Name,
				ranch_tcp, #{
					num_acceptors => 1,
					socket_opts => [{inet_backend, socket}]
				},
				echo_protocol, []),
			Port = ranch:get_port(Name),
			{ok, Socket} = gen_tcp:connect("localhost", Port,
				[binary, {active, false}, {packet, raw}]),
			ok = gen_tcp:send(Socket, <<"Hello!">>),
			{ok, <<"Hello!">>} = gen_tcp:recv(Socket, 6, 1000),
			ok = gen_tcp:close(Socket),
			{ranch_acceptors_sup, AcceptorsSup, supervisor, _} =
				lists:keyfind(ranch_acceptors_sup, 1,
					supervisor:which_children(ListenerSup)),
			{dictionary, Dict} = process_info(AcceptorsSup, dictionary),
			{lsockets, [{1, LSock}]} = lists:keyfind(lsockets, 1, Dict),
			Monitor = monitor(process, AcceptorsSup),
			%% The acceptor is in accept. Closing the listen socket wakes
			%% it with {error, closed}. The restart then accepts on the
			%% dead socket, which returns {error, einval}.
			ok = gen_tcp:close(LSock),
			receive
				{'DOWN', Monitor, process, AcceptorsSup, _} ->
					ok
			after 1000 ->
				error(still_accepting)
			end,
			%% The new acceptors supervisor listens on a new port.
			ok = do_tcp_connect_echo(Name, 50),
			ok = ranch:stop_listener(Name)
	end.

tcp_graceful(Config) ->
	doc("Ensure suspending and resuming of listeners does not kill active connections."),
	Name = ?FUNCTION_NAME,
	SockOpts = config(socket_opts, Config),
	{ok, _} = ranch:start_listener(Name,
		ranch_tcp, #{socket_opts => SockOpts},
		echo_protocol, []),
	Port = ranch:get_port(Name),
	%% Make sure connections with a fresh listener work.
	running = ranch:get_status(Name),
	{ok, Socket1} = gen_tcp:connect("localhost", Port,
		[binary, {active, false}, {packet, raw}]),
	ok = gen_tcp:send(Socket1, <<"TCP with fresh listener">>),
	{ok, <<"TCP with fresh listener">>} = gen_tcp:recv(Socket1, 23, 1000),
	%% Suspend listener, make sure established connections keep running.
	ok = ranch:suspend_listener(Name),
	suspended = ranch:get_status(Name),
	ok = gen_tcp:send(Socket1, <<"TCP with suspended listener">>),
	{ok, <<"TCP with suspended listener">>} = gen_tcp:recv(Socket1, 27, 1000),
	%% Make sure new connections are refused on the suspended listener.
	%% With inet_backend socket the listen socket is closed asynchronously
	%% so we may need to retry a few times before getting econnrefused.
	ok = do_tcp_connect_refused(Port, 10),
	%% Make sure transport options can be changed when listener is suspended.
	ok = ranch:set_transport_options(Name, [{port, Port}]),
	%% Resume listener, make sure connections can be established again.
	ok = ranch:resume_listener(Name),
	running = ranch:get_status(Name),
	{ok, Socket2} = gen_tcp:connect("localhost", Port,
		[binary, {active, false}, {packet, raw}]),
	ok = gen_tcp:send(Socket2, <<"TCP with resumed listener">>),
	{ok, <<"TCP with resumed listener">>} = gen_tcp:recv(Socket2, 25, 1000),
	ok = ranch:stop_listener(Name),
	{error, closed} = gen_tcp:recv(Socket1, 0, 1000),
	{error, closed} = gen_tcp:recv(Socket2, 0, 1000),
	?assertError(badarg, ranch:get_port(Name)),
	ok.

tcp_inherit_options(Config) ->
	doc("Ensure TCP options are inherited in the protocol."),
	Name = ?FUNCTION_NAME,
	Opts0 = config(socket_opts, Config),
	Opts1 = [{nodelay, false}, {send_timeout_close, false}],
	{ok, _} = ranch:start_listener(Name,
		ranch_tcp, #{socket_opts => Opts0 ++ Opts1},
		check_tcp_options, [{pid, self()} | Opts1]),
	Port = ranch:get_port(Name),
	{ok, Socket} = gen_tcp:connect("localhost", Port, [binary, {active, true}, {packet, raw}]),
	receive checked -> ok after 1000 -> error(timeout) end,
	ok = gen_tcp:close(Socket),
	ok = ranch:stop_listener(Name).

tcp_max_connections(Config) ->
	doc("Ensure the max_connections option actually limits connections."),
	Name = ?FUNCTION_NAME,
	SockOpts = config(socket_opts, Config),
	{ok, _} = ranch:start_listener(Name,
		ranch_tcp, #{max_connections => 10, num_acceptors => 1, socket_opts => SockOpts},
		notify_and_wait_protocol, #{pid => self()}),
	Port = ranch:get_port(Name),
	ok = connect_loop(Port, 11, 150),
	10 = ranch_server:count_connections(Name),
	{10, Pids1} = receive_loop(connected, 400),
	ok = terminate_loop(stop, Pids1),
	{1, Pids2} = receive_loop(connected, 1000),
	ok = terminate_loop(stop, Pids2),
	ok = ranch:stop_listener(Name).

tcp_max_connections_and_beyond(Config) ->
	doc("Ensure the max_connections option works when connections are removed from the count."),
	Name = ?FUNCTION_NAME,
	SockOpts = config(socket_opts, Config),
	{ok, _} = ranch:start_listener(Name,
		ranch_tcp, #{max_connections => 10, num_acceptors => 1, socket_opts => SockOpts},
		remove_conn_and_wait_protocol, [{remove, true, 2500}]),
	Port = ranch:get_port(Name),
	ok = connect_loop(Port, 10, 0),
	receive after 250 -> ok end,
	0 = ranch_server:count_connections(Name),
	10 = length(do_conns_which_children(Name)),
	Counts = do_conns_count_children(Name),
	{_, 1} = lists:keyfind(specs, 1, Counts),
	{_, 0} = lists:keyfind(supervisors, 1, Counts),
	{_, 10} = lists:keyfind(active, 1, Counts),
	{_, 10} = lists:keyfind(workers, 1, Counts),
	ranch:set_protocol_options(Name, [{remove, false, 2500}]),
	receive after 250 -> ok end,
	ok = connect_loop(Port, 10, 0),
	receive after 250 -> ok end,
	10 = ranch_server:count_connections(Name),
	20 = length(do_conns_which_children(Name)),
	Counts2 = do_conns_count_children(Name),
	{_, 20} = lists:keyfind(active, 1, Counts2),
	{_, 20} = lists:keyfind(workers, 1, Counts2),
	ok = ranch:stop_listener(Name).

tcp_max_connections_infinity(Config) ->
	doc("Set the max_connections option from 10 to infinity and back to 10."),
	Name = ?FUNCTION_NAME,
	SockOpts = config(socket_opts, Config),
	{ok, _} = ranch:start_listener(Name,
		ranch_tcp, #{max_connections => 10, num_acceptors => 1, socket_opts => SockOpts},
		notify_and_wait_protocol, #{pid => self()}),
	Port = ranch:get_port(Name),
	ok = connect_loop(Port, 20, 0),
	10 = ranch_server:count_connections(Name),
	{10, Pids1} = receive_loop(connected, 1000),
	10 = ranch_server:count_connections(Name),
	10 = ranch:get_max_connections(Name),
	ranch:set_max_connections(Name, infinity),
	receive after 250 -> ok end,
	20 = ranch_server:count_connections(Name),
	infinity = ranch:get_max_connections(Name),
	ranch:set_max_connections(Name, 10),
	20 = ranch_server:count_connections(Name),
	{10, Pids2} = receive_loop(connected, 1000),
	ok = terminate_loop(stop, Pids1 ++ Pids2),
	ok = ranch:stop_listener(Name).

tcp_remove_connections(Config) ->
	doc("Ensure that removed connections are only removed once."),
	Name = ?FUNCTION_NAME,
	SockOpts = config(socket_opts, Config),
	{ok, _} = ranch:start_listener(Name,
		ranch_tcp, #{socket_opts => SockOpts},
		remove_conn_and_wait_protocol, [{remove, true, 0}]),
	Port = ranch:get_port(Name),
	ok = connect_loop(Port, 10, 0),
	receive after 250 -> ok end,
	0 = ranch_server:count_connections(Name),
	ok = ranch:stop_listener(Name).

tcp_remove_connections_acceptor_wakeup(Config) ->
	doc("Ensure that removed connections wake up acceptors."),
	Name = ?FUNCTION_NAME,
	SockOpts = config(socket_opts, Config),
	{ok, _} = ranch:start_listener(Name,
		ranch_tcp, #{max_connections => 1, num_acceptors => 1, socket_opts => SockOpts},
		remove_conn_and_wait_protocol, [{remove, true, infinity}]),
	Port = ranch:get_port(Name),
	ConnectOptions = [binary, {active, false}],
	Localhost = "localhost",
	{ok, Socket1} = gen_tcp:connect(Localhost, Port, ConnectOptions),
	{ok, Socket2} = gen_tcp:connect(Localhost, Port, ConnectOptions),
	{ok, Socket3} = gen_tcp:connect(Localhost, Port, ConnectOptions),
	ok = gen_tcp:send(Socket3, <<"bye">>),
	%% The acceptor accepts the queued connections asynchronously,
	%% so we wait until it has gone past max_connections.
	ok = ranch:wait_for_connections(Name, '>=', 2, 100),
	ok = gen_tcp:send(Socket1, <<"bye">>),
	ok = gen_tcp:send(Socket2, <<"bye">>),
	ok = ranch:stop_listener(Name).

tcp_set_max_connections(Config) ->
	doc("Ensure that changing the max_connections option to a larger value allows for more connections."),
	Name = ?FUNCTION_NAME,
	SockOpts = config(socket_opts, Config),
	{ok, _} = ranch:start_listener(Name,
		ranch_tcp, #{max_connections => 10, num_acceptors => 1, socket_opts => SockOpts},
		notify_and_wait_protocol, #{pid => self()}),
	Port = ranch:get_port(Name),
	ok = connect_loop(Port, 20, 0),
	%% The acceptor accepts the connections asynchronously,
	%% so we wait until it has reached max_connections.
	ok = ranch:wait_for_connections(Name, '==', 10, 100),
	10 = ranch_server:count_connections(Name),
	{10, Pids1} = receive_loop(connected, 1000),
	10 = ranch:get_max_connections(Name),
	ranch:set_max_connections(Name, 20),
	{10, Pids2} = receive_loop(connected, 1000),
	20 = ranch:get_max_connections(Name),
	ok = terminate_loop(stop, Pids1 ++ Pids2),
	ok = ranch:stop_listener(Name).

tcp_set_max_connections_clean(Config) ->
	doc("Ensure that setting max_connections does not crash any process."),
	Name = ?FUNCTION_NAME,
	SockOpts = config(socket_opts, Config),
	{ok, ListSupPid} = ranch:start_listener(Name,
		ranch_tcp, #{max_connections => 4, socket_opts => SockOpts},
		notify_and_wait_protocol, #{pid => self()}),
	Children = supervisor:which_children(ListSupPid),
	{_, AccSupPid, _, _} = lists:keyfind(ranch_acceptors_sup, 1, Children),
	1 = erlang:trace(ListSupPid, true, [procs]),
	1 = erlang:trace(AccSupPid, true, [procs]),
	Port = ranch:get_port(Name),
	N = 20,
	ok = connect_loop(Port, N*5, 0),
	%% Randomly set max_connections.
	[spawn(ranch, set_max_connections, [Name, Max]) ||
		Max <- lists:flatten(lists:duplicate(N, [6, 4, 8, infinity]))],
	receive
		{trace, _, spawn, _, _} ->
			error(dirty_set_max_connections)
	after
		2000 -> ok
	end,
	_ = erlang:trace(all, false, [all]),
	ok = clean_traces(),
	ok = ranch:stop_listener(Name).

tcp_getopts_capability(Config) ->
	doc("Ensure getopts/2 capability."),
	Name=?FUNCTION_NAME,
	SockOpts = config(socket_opts, Config),
	{ok, _}=ranch:start_listener(Name,
		ranch_tcp, #{socket_opts => SockOpts},
		transport_capabilities_protocol, []),
	Port=ranch:get_port(Name),
	{ok, Socket}=gen_tcp:connect("localhost", Port, [binary, {active, false}, {packet, raw}]),
	ok=gen_tcp:send(Socket, <<"getopts/2">>),
	{ok, <<"OK">>}=gen_tcp:recv(Socket, 0, 1000),
	ok=ranch:stop_listener(Name),
	{error, closed}=gen_tcp:recv(Socket, 0, 1000),
	?assertError(badarg, ranch:get_port(Name)),
	ok.

tcp_getstat_capability(Config) ->
	doc("Ensure getstat/1,2 capability."),
	Name=?FUNCTION_NAME,
	SockOpts = config(socket_opts, Config),
	{ok, _}=ranch:start_listener(Name,
		ranch_tcp, #{socket_opts => SockOpts},
		transport_capabilities_protocol, []),
	Port=ranch:get_port(Name),
	{ok, Socket}=gen_tcp:connect("localhost", Port, [binary, {active, false}, {packet, raw}]),
	ok=gen_tcp:send(Socket, <<"getstat/1">>),
	{ok, <<"OK">>}=gen_tcp:recv(Socket, 0, 1000),
	ok=gen_tcp:send(Socket, <<"getstat/2">>),
	{ok, <<"OK">>}=gen_tcp:recv(Socket, 0, 1000),
	ok=ranch:stop_listener(Name),
	{error, closed}=gen_tcp:recv(Socket, 0, 1000),
	?assertError(badarg, ranch:get_port(Name)),
	ok.

tcp_upgrade(Config) ->
	doc("Ensure that protocol options can be updated."),
	Name = ?FUNCTION_NAME,
	SockOpts = config(socket_opts, Config),
	{ok, _} = ranch:start_listener(Name,
		ranch_tcp, #{socket_opts => SockOpts},
		notify_and_wait_protocol, #{pid => self()}),
	Port = ranch:get_port(Name),
	ok = connect_loop(Port, 1, 0),
	{1, Pids1} = receive_loop(connected, 1000),
	ranch:set_protocol_options(Name, #{msg => upgraded, pid => self()}),
	ok = connect_loop(Port, 1, 0),
	{1, Pids2} = receive_loop(upgraded, 1000),
	ok = terminate_loop(stop, Pids1 ++ Pids2),
	ok = ranch:stop_listener(Name).

tcp_error_eaddrinuse(Config) ->
	doc("Ensure that failure due to an eaddrinuse returns a compact readable error."),
	Name = ?FUNCTION_NAME,
	SockOpts = config(socket_opts, Config),
	{ok, _} = ranch:start_listener(Name,
		ranch_tcp, #{socket_opts => SockOpts},
		active_echo_protocol, []),
	Port = ranch:get_port(Name),
	{error, eaddrinuse} = ranch:start_listener({Name, fails},
		ranch_tcp, [{port, Port}],
		active_echo_protocol, []),
	ok = ranch:stop_listener(Name),
	%% Make sure the listener stopped.
	?assertError(badarg, ranch:get_port(Name)),
	ok.

tcp_error_eacces(Config) ->
	case os:type() of
		{win32, nt} ->
			{skip, "No privileged ports."};
		{unix, darwin} ->
			{skip, "No privileged ports."};
		_ ->
			doc("Ensure that failure due to an eacces returns a compact readable error."),
			Name = ?FUNCTION_NAME,
			SockOpts = config(socket_opts, Config),
			{error, eacces} = ranch:start_listener(Name,
				ranch_tcp, #{socket_opts => SockOpts ++ [{port, 283}]},
				active_echo_protocol, []),
			ok
	end.

%% Supervisor tests

connection_type_supervisor(_) ->
	doc("The supervisor connection type must be reflected in the specifications."),
	Name = ?FUNCTION_NAME,
	{ok, _} = ranch:start_listener(Name,
		ranch_tcp, #{connection_type => supervisor},
		echo_protocol, []),
	Port = ranch:get_port(Name),
	{ok, Socket} = gen_tcp:connect("localhost", Port, [binary, {active, false}, {packet, raw}]),
	ok = gen_tcp:send(Socket, <<"TCP Ranch is working!">>),
	{ok, <<"TCP Ranch is working!">>} = gen_tcp:recv(Socket, 21, 1000),
	[{echo_protocol, _, supervisor, [echo_protocol]}] = do_conns_which_children(Name),
	ok = ranch:stop_listener(Name),
	{error, closed} = gen_tcp:recv(Socket, 0, 1000),
	%% Make sure the listener stopped.
	?assertError(badarg, ranch:get_port(Name)),
	ok.

connection_type_supervisor_separate_from_connection(_) ->
	doc("The supervisor connection type allows separate supervised and connection processes."),
	Name = ?FUNCTION_NAME,
	{ok, _} = ranch:start_listener(Name,
		ranch_tcp, #{connection_type => supervisor},
		supervisor_separate, []),
	Port = ranch:get_port(Name),
	{ok, Socket} = gen_tcp:connect("localhost", Port, [binary, {active, false}, {packet, raw}]),
	ok = gen_tcp:send(Socket, <<"TCP Ranch is working!">>),
	{ok, <<"TCP Ranch is working!">>} = gen_tcp:recv(Socket, 21, 1000),
	[{supervisor_separate, _, supervisor, [supervisor_separate]}] = do_conns_which_children(Name),
	ok = ranch:stop_listener(Name),
	{error, closed} = gen_tcp:recv(Socket, 0, 1000),
	%% Make sure the listener stopped.
	?assertError(badarg, ranch:get_port(Name)),
	ok.

connection_type_supervisor_remove_connection(_) ->
	doc("The socket owner removes a supervised connection via its parent pid."),
	Name = ?FUNCTION_NAME,
	{ok, _} = ranch:start_listener(Name,
		ranch_tcp, #{
			connection_type => supervisor,
			max_connections => 1,
			num_acceptors => 1,
			num_conns_sups => 1
		},
		supervisor_separate_remove, [{remove, 5, infinity}]),
	Port = ranch:get_port(Name),
	Opts = [binary, {active, false}, {packet, raw}],
	{ok, Socket1} = gen_tcp:connect("localhost", Port, Opts),
	{ok, Socket2} = gen_tcp:connect("localhost", Port, Opts),
	receive after 500 -> ok end,
	0 = ranch_server:count_connections(Name),
	2 = maps:get(all_connections, ranch:info(Name)),
	ok = gen_tcp:close(Socket1),
	ok = gen_tcp:close(Socket2),
	ok = ranch:stop_listener(Name).

supervisor_10_acceptors_1_conns_sup(_) ->
	doc("Ensure that using 10 acceptors and 1 connection supervisor works."),
	ok = do_supervisor_n_acceptors_m_conns_sups(10, 1).

supervisor_9_acceptors_4_conns_sups(_) ->
	doc("Ensure that using 9 acceptors and 4 connection supervisors works."),
	ok = do_supervisor_n_acceptors_m_conns_sups(9, 4).

supervisor_10_acceptors_10_conns_sups(_) ->
	doc("Ensure that using 10 acceptors and 10 connection supervisors works."),
	ok = do_supervisor_n_acceptors_m_conns_sups(10, 10).

supervisor_1_acceptor_10_conns_sups(_) ->
	doc("Ensure that using 1 acceptor and 10 connection supervisors works."),
	ok = do_supervisor_n_acceptors_m_conns_sups(1, 10).

do_supervisor_n_acceptors_m_conns_sups(NumAcceptors, NumConnsSups) ->
	Name = ?FUNCTION_NAME,
	{ok, Pid} = ranch:start_listener(Name,
		ranch_tcp, #{num_conns_sups => NumConnsSups, num_acceptors => NumAcceptors},
		notify_and_wait_protocol, #{pid => self()}),
	Port = ranch:get_port(Name),
	ConnsSups = [ConnsSup || {_, ConnsSup} <- ranch_server:get_connections_sups(Name)],
	NumConnsSups = length(ConnsSups),
	{ranch_acceptors_sup, AcceptorsSup, supervisor, _} =
		lists:keyfind(ranch_acceptors_sup, 1, supervisor:which_children(Pid)),
	AcceptorIds = [AcceptorId ||
		{{acceptor, _, AcceptorId}, _, worker, _} <- supervisor:which_children(AcceptorsSup)],
	NumAcceptors = length(AcceptorIds),
	AcceptorConnsSups0 = [do_get_connections_sup(Name, AcceptorId) ||
		AcceptorId <- AcceptorIds],
	AcceptorConnsSups1 = lists:usort(AcceptorConnsSups0),
	if
		NumAcceptors > NumConnsSups ->
			NumConnsSups = length(AcceptorConnsSups1),
			[] = ConnsSups -- AcceptorConnsSups1;
		NumAcceptors < NumConnsSups ->
			NumAcceptors = length(AcceptorConnsSups1),
			[] = AcceptorConnsSups1 -- ConnsSups;
		NumAcceptors =:= NumConnsSups ->
			NumConnsSups = length(AcceptorConnsSups1),
			NumAcceptors = length(AcceptorConnsSups1),
			[] = ConnsSups -- AcceptorConnsSups1,
			[] = AcceptorConnsSups1 -- ConnsSups
	end,
	ok = connect_loop(Port, 100, 0),
	{100, Pids} = receive_loop(connected, 1000),
	100 = ranch_server:count_connections(Name),
	ok = terminate_loop(stop, Pids),
	ok = ranch:stop_listener(Name),
	?assertError(badarg, ranch:get_port(Name)),
	ok.

supervisor_restart_acceptors(_) ->
	doc("Ensure that restarting acceptors fails when they are running "
		"and succeeds after they were stopped."),
	Name = ?FUNCTION_NAME,
	{ok, _} = ranch:start_listener(Name,
		ranch_tcp, #{num_acceptors => 2},
		echo_protocol, []),
	Port = ranch:get_port(Name),
	Acceptors = lists:sort(ranch:procs(Name, acceptors)),
	{ok, Socket1} = gen_tcp:connect("localhost", Port, [binary, {active, false}]),
	%% The protocol must own the socket before acceptors are killed.
	%% brutal_kill drops a socket still held by an acceptor.
	ok = gen_tcp:send(Socket1, <<"Hello!">>),
	{ok, <<"Hello!">>} = gen_tcp:recv(Socket1, 0, 1000),
	%% Acceptors are running. Restart must fail and leave them in place.
	?assertError({error, running}, ranch:restart_all_acceptors()),
	Acceptors = lists:sort(ranch:procs(Name, acceptors)),
	ok = ranch:stop_all_acceptors(),
	[undefined, undefined] = lists:sort(ranch:procs(Name, acceptors)),
	ok = ranch:restart_all_acceptors(),
	2 = length([Pid || Pid <- ranch:procs(Name, acceptors), is_pid(Pid)]),
	ok = gen_tcp:send(Socket1, <<"Hello!">>),
	{ok, <<"Hello!">>} = gen_tcp:recv(Socket1, 0, 1000),
	{ok, Socket2} = gen_tcp:connect("localhost", Port, [binary, {active, false}]),
	ok = gen_tcp:send(Socket2, <<"Hello!">>),
	{ok, <<"Hello!">>} = gen_tcp:recv(Socket2, 0, 1000),
	ok = ranch:stop_listener(Name),
	?assertError(badarg, ranch:get_port(Name)),
	ok.

supervisor_suspended_acceptors(_) ->
	doc("Ensure that stopping or restarting acceptors skips a suspended listener."),
	Name = ?FUNCTION_NAME,
	{ok, _} = ranch:start_listener(Name,
		ranch_tcp, #{num_acceptors => 1},
		echo_protocol, []),
	ok = ranch:suspend_listener(Name),
	suspended = ranch:get_status(Name),
	ok = ranch:stop_all_acceptors(),
	suspended = ranch:get_status(Name),
	ok = ranch:restart_all_acceptors(),
	suspended = ranch:get_status(Name),
	ok = ranch:resume_listener(Name),
	running = ranch:get_status(Name),
	Port = ranch:get_port(Name),
	{ok, Socket} = gen_tcp:connect("localhost", Port, [binary, {active, false}]),
	ok = gen_tcp:send(Socket, <<"Hello!">>),
	{ok, <<"Hello!">>} = gen_tcp:recv(Socket, 0, 1000),
	ok = ranch:stop_listener(Name),
	?assertError(badarg, ranch:get_port(Name)),
	ok.

supervisor_changed_options_restart(_) ->
	doc("Ensure that a listener is restarted with changed transport options."),
	Name = ?FUNCTION_NAME,
	%% Start a listener using send_timeout as option change marker.
	{ok, ListenerSupPid1} = ranch:start_listener(Name,
		ranch_tcp, [{send_timeout, 300000}],
		echo_protocol, []),
	%% Ensure send_timeout is really set to initial value.
	{ok, [{send_timeout, 300000}]}
		= inet:getopts(do_get_listener_socket(ListenerSupPid1), [send_timeout]),
	%% Change send_timeout option.
	ok = ranch:suspend_listener(Name),
	ok = ranch:set_transport_options(Name, [{send_timeout, 300001}]),
	ok = ranch:resume_listener(Name),
	%% Ensure send_timeout is really set to the changed value.
	{ok, [{send_timeout, 300001}]}
		= inet:getopts(do_get_listener_socket(ListenerSupPid1), [send_timeout]),
	%% Crash the listener_sup process, allow a short time for restart to succeed.
	%% We silence the expected log events coming from the relevant supervisors.
	ListenerChilds = [ChildPid || {_, ChildPid, _, _} <- supervisor:which_children(ListenerSupPid1)],
	FilterFun = fun (#{meta := #{pid := EventPid}}, _) ->
		case lists:member(EventPid, ListenerChilds) of
			true -> stop;
			false -> ignore
		end
	end,
	ok = logger:add_primary_filter(?MODULE, {FilterFun, undefined}),
	try
		exit(ListenerSupPid1, kill),
		timer:sleep(1000)
	after
		ok = logger:remove_primary_filter(?MODULE)
	end,
	%% Obtain pid of restarted listener_sup process.
	[ListenerSupPid2] = [Pid || {{ranch_listener_sup, Ref}, Pid, supervisor, _}
		<- supervisor:which_children(ranch_sup), Ref =:= Name],
	%% Ensure send_timeout is still set to the changed value.
	{ok, [{send_timeout, 300001}]}
		= inet:getopts(do_get_listener_socket(ListenerSupPid2), [send_timeout]),
	ok = ranch:stop_listener(Name),
	?assertError(badarg, ranch:get_port(Name)),
	ok.

supervisor_shutdown_keeps_opts(_) ->
	doc("A start_listener supervisor restart keeps updated options."),
	Name = ?FUNCTION_NAME,
	{ok, _} = ranch:start_listener(Name,
		ranch_tcp, #{max_connections => 10},
		echo_protocol, [{initial, true}]),
	{ok, #{start := {ranch_listener_sup, start_link, StartArgs}}} =
		supervisor:get_childspec(ranch_sup, {ranch_listener_sup, Name}),
	[Name, ranch_tcp, echo_protocol] = StartArgs,
	ok = ranch:set_max_connections(Name, 40),
	ok = ranch:set_protocol_options(Name, [{updated, true}]),
	Listener = ranch_server:get_listener_sup(Name),
	ok = proc_lib:stop(Listener, shutdown, 5000),
	Wait = fun Wait(0) ->
			error(timeout);
		Wait(N) ->
			case [Pid || {{ranch_listener_sup, Ref}, Pid, supervisor, _}
					<- supervisor:which_children(ranch_sup),
					Ref =:= Name, is_pid(Pid), Pid =/= Listener] of
				[Pid] ->
					Pid;
				[] ->
					receive after 50 -> Wait(N - 1) end
			end
	end,
	Pid = Wait(50),
	40 = ranch:get_max_connections(Name),
	[{updated, true}] = ranch:get_protocol_options(Name),
	{error, {already_started, Pid}} = ranch:start_listener(Name,
		ranch_tcp, #{max_connections => 1},
		echo_protocol, []),
	40 = ranch:get_max_connections(Name),
	ok = ranch:stop_listener(Name).

supervisor_restarting_already_present(_) ->
	doc("start_listener returns already_present while the listener supervisor is down."),
	Name = ?FUNCTION_NAME,
	{ok, _} = ranch:start_listener(Name,
		ranch_tcp, #{max_connections => 10},
		echo_protocol, []),
	ok = ranch:set_max_connections(Name, 40),
	Listener = ranch_server:get_listener_sup(Name),
	ok = sys:suspend(ranch_sup),
	try
		ok = proc_lib:stop(Listener, shutdown, 5000),
		WaitGone = fun WaitGone(0) ->
				error(timeout);
			WaitGone(N) ->
				try ranch_server:get_listener_sup(Name) of
					_ ->
						receive after 50 -> WaitGone(N - 1) end
				catch error:badarg ->
					ok
				end
		end,
		ok = WaitGone(50),
		{error, already_present} = ranch:start_listener(Name,
			ranch_tcp, #{max_connections => 1},
			echo_protocol, []),
		40 = ranch:get_max_connections(Name)
	after
		ok = sys:resume(ranch_sup)
	end,
	Wait = fun Wait(0) ->
			error(timeout);
		Wait(N) ->
			case [Pid || {{ranch_listener_sup, Ref}, Pid, supervisor, _}
					<- supervisor:which_children(ranch_sup),
					Ref =:= Name, is_pid(Pid), Pid =/= Listener] of
				[Pid] ->
					Pid;
				[] ->
					receive after 50 -> Wait(N - 1) end
			end
	end,
	_ = Wait(50),
	ok = ranch:stop_listener(Name).

supervisor_embedded_shutdown_drops_opts(_) ->
	doc("An embedded listener restarts with the options from its child spec."),
	Name = ?FUNCTION_NAME,
	{ok, SupPid} = embedded_sup:start_link(),
	{ok, EmbSup} = embedded_sup:start_listener(SupPid, Name,
		ranch_tcp, #{max_connections => 10},
		echo_protocol, [{initial, true}]),
	ok = ranch:set_max_connections(Name, 40),
	ok = ranch:set_protocol_options(Name, [{updated, true}]),
	Listener = ranch_server:get_listener_sup(Name),
	ok = proc_lib:stop(Listener, shutdown, 5000),
	Wait = fun Wait(0) ->
			error(timeout);
		Wait(N) ->
			case [Pid || {{ranch_listener_sup, Ref}, Pid, supervisor, _}
					<- supervisor:which_children(EmbSup),
					Ref =:= Name, is_pid(Pid), Pid =/= Listener] of
				[Pid] ->
					Pid;
				[] ->
					receive after 50 -> Wait(N - 1) end
			end
	end,
	_ = Wait(50),
	10 = ranch:get_max_connections(Name),
	[{initial, true}] = ranch:get_protocol_options(Name),
	ok = embedded_sup:stop_listener(SupPid, Name),
	unlink(SupPid),
	ok = proc_lib:stop(SupPid, shutdown, 5000).

supervisor_failed_start_clears_opts(_) ->
	doc("A failed start_listener does not leave options behind."),
	Name = ?FUNCTION_NAME,
	{ok, Probe} = gen_tcp:listen(0, []),
	{ok, Port} = inet:port(Probe),
	{error, eaddrinuse} = ranch:start_listener(Name,
		ranch_tcp, #{socket_opts => [{port, Port}]},
		echo_protocol, []),
	false = ranch_server:listener_start_args_exists(Name),
	ok = gen_tcp:close(Probe).

supervisor_upgrade_marks_embedded(_) ->
	doc("The 2.5.0 upgrade marks running listeners and the downgrade removes the marks."),
	Name = ?FUNCTION_NAME,
	Emb = {Name, embedded},
	Opts = #{max_connections => 10},
	{ok, _} = supervisor:start_child(ranch_sup, #{
		id => {ranch_listener_sup, Name},
		start => {ranch_listener_sup, start_link, [
			Name, ranch_tcp, Opts, echo_protocol, []
		]},
		type => supervisor
	}),
	{ok, SupPid} = embedded_sup:start_link(),
	{ok, _} = embedded_sup:start_listener(SupPid, Emb,
		ranch_tcp, Opts, echo_protocol, []),
	%% start_link/5 marked them. The upgrade runs against listeners
	%% that were not marked by this module.
	true = ets:delete(ranch_server, {listener_embedded, Name}),
	true = ets:delete(ranch_server, {listener_embedded, Emb}),
	Server = whereis(ranch_server),
	ok = sys:suspend(Server),
	try sys:change_code(Server, ranch_server, undefined, []) of
		ok -> ok
	after
		ok = sys:resume(Server)
	end,
	false = ets:member(ranch_server, {listener_embedded, Name}),
	false = ets:member(ranch_server, {listener_embedded, Emb}),
	ok = sys:suspend(Server),
	try sys:change_code(Server, ranch_server, undefined, mark_embedded) of
		ok -> ok
	after
		ok = sys:resume(Server)
	end,
	true = ets:member(ranch_server, {listener_embedded, Name}),
	true = ets:member(ranch_server, {listener_embedded, Emb}),
	ok = ranch:set_max_connections(Name, 40),
	Listener = ranch_server:get_listener_sup(Name),
	ok = proc_lib:stop(Listener, shutdown, 5000),
	Wait = fun Wait(0) ->
			error(timeout);
		Wait(N) ->
			case [Pid || {{ranch_listener_sup, Ref}, Pid, supervisor, _}
					<- supervisor:which_children(ranch_sup),
					Ref =:= Name, is_pid(Pid), Pid =/= Listener] of
				[Pid] ->
					Pid;
				[] ->
					receive after 50 -> Wait(N - 1) end
			end
	end,
	_ = Wait(50),
	10 = ranch:get_max_connections(Name),
	ok = sys:suspend(Server),
	try sys:change_code(Server, ranch_server, {down, undefined}, unmark_embedded) of
		ok -> ok
	after
		ok = sys:resume(Server)
	end,
	false = ets:member(ranch_server, {listener_embedded, Name}),
	false = ets:member(ranch_server, {listener_embedded, Emb}),
	ok = ranch:stop_listener(Name),
	ok = embedded_sup:stop_listener(SupPid, Emb),
	unlink(SupPid),
	ok = proc_lib:stop(SupPid, shutdown, 5000).

supervisor_clean_child_restart(_) ->
	doc("Verify that only the relevant parts of the supervision tree restarted "
		"when the listening socket is closed."),
	Name = ?FUNCTION_NAME,
	%% Trace socket allocations.
	{module, ranch_tcp} = code:ensure_loaded(ranch_tcp),
	_ = erlang:trace(new, true, [call]),
	1 = erlang:trace_pattern({ranch_tcp, listen, 1},
		[{'_', [], [{return_trace}]}], [global]),
	{ok, Pid} = ranch:start_listener(Name,
		ranch_tcp, #{num_acceptors => 1},
		echo_protocol, []),
	%% Trace supervisor spawns.
	1 = erlang:trace(Pid, true, [procs, set_on_spawn]),
	ConnsSups = ranch_server:get_connections_sups(Name),
	%% Manually shut the listening socket down.
	LSocket = receive
		{trace, _, return_from, {ranch_tcp, listen, 1}, {ok, Socket}} ->
			Socket
	after 0 ->
		error(lsocket_unknown)
	end,
	ok = gen_tcp:close(LSocket),
	receive after 1000 -> ok end,
	%% Verify that supervisor and its first two children are alive.
	true = is_process_alive(Pid),
	true = lists:all(fun erlang:is_process_alive/1, [ConnsSup || {_, ConnsSup} <- ConnsSups]),
	%% Check that acceptors_sup is restarted properly.
	AccSupPid = receive {trace, Pid, spawn, Pid1, _} -> Pid1 end,
	receive {trace, AccSupPid, spawn, _, _} -> ok end,
	%% No more traces then.
	receive
		{trace, _, spawn, _, _} -> error(invalid_restart)
	after 1000 -> ok end,
	%% Verify that children still registered right.
	ConnsSups = ranch_server:get_connections_sups(Name),
	_ = erlang:trace_pattern({ranch_tcp, listen, 1}, false, []),
	_ = erlang:trace(all, false, [all]),
	ok = clean_traces(),
	ok = ranch:stop_listener(Name).

supervisor_clean_restart(_) ->
	doc("Verify that killing ranch_conns_sup does not crash everything "
		"and that it restarts properly."),
	Name = ?FUNCTION_NAME,
	NumAcc = 4,
	{ok, Pid} = ranch:start_listener(Name,
		ranch_tcp, #{num_acceptors => NumAcc},
		echo_protocol, []),
	%% Trace supervisor spawns.
	1 = erlang:trace(Pid, true, [procs, set_on_spawn]),
	{_, ConnsSupSup0, _, _} = lists:keyfind(ranch_conns_sup_sup, 1, supervisor:which_children(Pid)),
	exit(ConnsSupSup0, kill),
	receive after 1000 -> ok end,
	%% Verify that supervisor is alive
	true = is_process_alive(Pid),
	%% ...but children are dead.
	false = is_process_alive(ConnsSupSup0),
	%% Receive traces from newly started children
	ConnsSupSup = receive {trace, Pid, spawn, Pid2, _} -> Pid2 end,
	[receive {trace, ConnsSupSup, spawn, _Pid, _} -> ok end ||
		_ <- lists:seq(1, NumAcc)],
	AccSupPid = receive {trace, Pid, spawn, Pid3, _} -> Pid3 end,
	%% ...and its acceptors.
	[receive {trace, AccSupPid, spawn, _Pid, _} -> ok end ||
		_ <- lists:seq(1, NumAcc)],
	%% No more traces then.
	receive
		{trace, EPid, spawn, _, _} when EPid == Pid; EPid == AccSupPid ->
			error(invalid_restart)
	after 1000 -> ok end,
	%% Verify that new children registered themselves properly.
	_ = erlang:trace(all, false, [all]),
	ok = clean_traces(),
	ok = ranch:stop_listener(Name).

supervisor_conns_alive(_) ->
	doc("Ensure that active connections stay open when the listening socket gets closed."),
	Name = ?FUNCTION_NAME,
	{module, ranch_tcp} = code:ensure_loaded(ranch_tcp),
	_ = erlang:trace(new, true, [call]),
	1 = erlang:trace_pattern({ranch_tcp, listen, 1},
		[{'_', [], [{return_trace}]}], [global]),
	{ok, _} = ranch:start_listener(Name,
		ranch_tcp, #{},
		remove_conn_and_wait_protocol, [{remove, false, 2500}]),
	%% Get the listener socket
	LSocket = receive
		{trace, _, return_from, {ranch_tcp, listen, 1}, {ok, S}} ->
			S
	after 500 ->
		error(lsocket_unknown)
	end,
	TcpPort = ranch:get_port(Name),
	{ok, Socket} = gen_tcp:connect("localhost", TcpPort,
		[binary, {active, true}, {packet, raw}]),
	receive after 500 -> ok end,
	%% Shut the socket down
	ok = gen_tcp:close(LSocket),
	%% Assert that client is still viable.
	receive {tcp_closed, _} -> error(closed) after 1500 -> ok end,
	ok = gen_tcp:send(Socket, <<"poke">>),
	receive {tcp_closed, _} -> ok end,
	_ = erlang:trace(all, false, [all]),
	ok = clean_traces(),
	ok = ranch:stop_listener(Name).

supervisor_acceptor_restart_keeps_slot(_) ->
	doc("An acceptor restarted while a connections supervisor is down "
		"keeps the slot from the configured count."),
	Name = ?FUNCTION_NAME,
	{ok, ListenerSup} = ranch:start_listener(Name,
		ranch_tcp, #{num_acceptors => 4, num_conns_sups => 4},
		echo_protocol, []),
	{ranch_conns_sup_sup, ConnsSupSup, supervisor, _} =
		lists:keyfind(ranch_conns_sup_sup, 1,
			supervisor:which_children(ListenerSup)),
	AcceptorsSup = do_get_acceptors_sup(ListenerSup),
	ConnsSups = ranch_server:get_connections_sups(Name),
	%% Acceptor 4 belongs to supervisor 1. With supervisor 4
	%% missing, length/1 is 3 and the same acceptor would
	%% take supervisor 2.
	{1, ConnsSup1} = lists:keyfind(1, 1, ConnsSups),
	{4, ConnsSup4} = lists:keyfind(4, 1, ConnsSups),
	{4, Acceptor4} = lists:keyfind(4, 1, do_acceptor_ids(AcceptorsSup)),
	%% Hold the restart so the row stays missing. The acceptor
	%% asks this supervisor, so it continues when the supervisor
	%% resumes.
	NewAcceptor4 = try
		ok = sys:suspend(ConnsSupSup),
		exit(ConnsSup4, kill),
		ok = do_wait_conns_sup_id_gone(Name, 4, 50),
		exit(Acceptor4, kill),
		do_wait_new_acceptor(AcceptorsSup, 4, Acceptor4, 50)
	after
		ok = sys:resume(ConnsSupSup)
	end,
	%% start_link returns before init monitors.
	ok = do_wait_acceptors_monitor([NewAcceptor4], ConnsSup1, 1, 50),
	ok = ranch:stop_listener(Name).

supervisor_num_acceptors_keeps_conns_sups(_) ->
	doc("Raising num_acceptors keeps the stored connection supervisor count."),
	Name = ?FUNCTION_NAME,
	{ok, _} = ranch:start_listener(Name,
		ranch_tcp, #{num_acceptors => 4},
		echo_protocol, []),
	#{num_conns_sups := 4} = ranch:get_transport_options(Name),
	4 = length(ranch_server:get_connections_sups(Name)),
	%% A replacement that omits the key must not follow the new
	%% acceptor count. The supervisors are not resized.
	ok = ranch:suspend_listener(Name),
	ok = ranch:set_transport_options(Name, #{num_acceptors => 8}),
	#{num_conns_sups := 4, num_acceptors := 8} =
		ranch:get_transport_options(Name),
	ok = ranch:resume_listener(Name),
	8 = length(ranch:procs(Name, acceptors)),
	ConnsSups = lists:sort(ranch_server:get_connections_sups(Name)),
	[{1, S1}, {2, S2}, {3, S3}, {4, S4}] = ConnsSups,
	Acceptors = ranch:procs(Name, acceptors),
	ok = do_wait_acceptors_monitor(Acceptors, S1, 2, 50),
	ok = do_wait_acceptors_monitor(Acceptors, S2, 2, 50),
	ok = do_wait_acceptors_monitor(Acceptors, S3, 2, 50),
	ok = do_wait_acceptors_monitor(Acceptors, S4, 2, 50),
	%% An explicit count is stored as given.
	ok = ranch:set_transport_options(Name, #{
		num_acceptors => 8,
		num_conns_sups => 2
	}),
	#{num_conns_sups := 2} = ranch:get_transport_options(Name),
	ok = ranch:stop_listener(Name).

supervisor_num_conns_sups_waits_for_restart(_) ->
	doc("A changed num_conns_sups is not used until the listener restarts."),
	Name = ?FUNCTION_NAME,
	{ok, ListenerSup} = ranch:start_listener(Name,
		ranch_tcp, #{num_acceptors => 4, num_conns_sups => 4},
		echo_protocol, []),
	%% The stored options move. The supervisors do not.
	ok = ranch:set_transport_options(Name, #{
		num_acceptors => 8,
		num_conns_sups => 8
	}),
	#{num_conns_sups := 8, num_acceptors := 8} =
		ranch:get_transport_options(Name),
	4 = length(ranch_server:get_connections_sups(Name)),
	AcceptorsSup = do_get_acceptors_sup(ListenerSup),
	{4, Acceptor4} = lists:keyfind(4, 1, do_acceptor_ids(AcceptorsSup)),
	exit(Acceptor4, kill),
	NewAcceptor4 = do_wait_new_acceptor(AcceptorsSup, 4, Acceptor4, 50),
	%% (4 rem 4) + 1 = 1. Count 8 would select 5, which was not started.
	[{1, ConnsSup1}|_] = lists:sort(ranch_server:get_connections_sups(Name)),
	ok = do_wait_acceptors_monitor([NewAcceptor4], ConnsSup1, 1, 50),
	%% Suspend and resume restarts every acceptor. The supervisors
	%% are still the original four, two acceptors each.
	ok = ranch:suspend_listener(Name),
	ok = ranch:resume_listener(Name),
	8 = length(ranch:procs(Name, acceptors)),
	[{1, S1}, {2, S2}, {3, S3}, {4, S4}] =
		lists:sort(ranch_server:get_connections_sups(Name)),
	Acceptors = ranch:procs(Name, acceptors),
	ok = do_wait_acceptors_monitor(Acceptors, S1, 2, 50),
	ok = do_wait_acceptors_monitor(Acceptors, S2, 2, 50),
	ok = do_wait_acceptors_monitor(Acceptors, S3, 2, 50),
	ok = do_wait_acceptors_monitor(Acceptors, S4, 2, 50),
	ok = ranch:stop_listener(Name).

supervisor_started_conns_sups_count(_) ->
	doc("Acceptor slots follow the supervisors that were started."),
	Name = ?FUNCTION_NAME,
	{ok, ListenerSup} = ranch:start_listener(Name,
		ranch_tcp, #{num_acceptors => 4, num_conns_sups => 4},
		echo_protocol, []),
	%% 2.4.0 rewrites the counters from the options and adds the
	%% extra supervisor ids without starting them.
	ok = ranch:set_transport_options(Name, #{
		num_acceptors => 8,
		num_conns_sups => 8
	}),
	ok = ranch_server:set_stats_counters(Name, counters:new(16, [])),
	{_, ConnsSupSup, _, _} = lists:keyfind(ranch_conns_sup_sup, 1,
		supervisor:which_children(ListenerSup)),
	ok = sys:suspend(ConnsSupSup),
	ok = sys:change_code(ConnsSupSup, ranch_conns_sup_sup, undefined, []),
	ok = sys:resume(ConnsSupSup),
	Children = supervisor:which_children(ConnsSupSup),
	4 = length([Id || {Id, Pid, _, _} <- Children, is_pid(Pid)]),
	4 = length([Id || {Id, undefined, _, _} <- Children]),
	AcceptorsSup = do_get_acceptors_sup(ListenerSup),
	{4, Acceptor4} = lists:keyfind(4, 1, do_acceptor_ids(AcceptorsSup)),
	exit(Acceptor4, kill),
	NewAcceptor4 = do_wait_new_acceptor(AcceptorsSup, 4, Acceptor4, 50),
	%% (4 rem 4) + 1 = 1. Count 8 would select 5, which was not started.
	[{1, ConnsSup1}|_] = lists:sort(ranch_server:get_connections_sups(Name)),
	ok = do_wait_acceptors_monitor([NewAcceptor4], ConnsSup1, 1, 50),
	ok = ranch:stop_listener(Name).

supervisor_conns_sup_crash(_) ->
	doc("Ensure that an acceptor recovers after its connections "
		"supervisor crashed while it was waiting in accept."),
	Name = ?FUNCTION_NAME,
	{ok, _} = ranch:start_listener(Name,
		ranch_tcp, #{num_acceptors => 1, num_conns_sups => 1},
		echo_protocol, []),
	Port = ranch:get_port(Name),
	ok = do_echo(Port),
	[{1, ConnsSup0}] = ranch_server:get_connections_sups(Name),
	exit(ConnsSup0, kill),
	ok = do_wait_new_conns_sup(Name, ConnsSup0, 50),
	%% The acceptor notices the crash on the next connection,
	%% which is lost. All later connections work.
	_ = do_echo(Port),
	ok = do_echo(Port),
	ok = do_echo(Port),
	ok = ranch:stop_listener(Name).

supervisor_conns_sup_crash_shared(_) ->
	doc("Ensure that acceptors sharing a connections supervisor recover "
		"after it crashed, without being restarted themselves."),
	Name = ?FUNCTION_NAME,
	NumAcc = 10,
	{ok, ListenerSup} = ranch:start_listener(Name,
		ranch_tcp, #{num_acceptors => NumAcc, num_conns_sups => 1},
		echo_protocol, []),
	Port = ranch:get_port(Name),
	AcceptorsSup = do_get_acceptors_sup(ListenerSup),
	Acceptors = lists:sort(ranch:procs(Name, acceptors)),
	ok = do_echo(Port),
	[{1, ConnsSup0}] = ranch_server:get_connections_sups(Name),
	exit(ConnsSup0, kill),
	ok = do_wait_new_conns_sup(Name, ConnsSup0, 50),
	[{1, ConnsSup}] = ranch_server:get_connections_sups(Name),
	%% Each acceptor notices the crash on its next connection,
	%% which is lost. All later connections work.
	ok = do_echo_until_failures(Port, NumAcc, 10 * NumAcc),
	ok = do_wait_acceptors_monitor(Acceptors, ConnsSup, NumAcc, 50),
	[ok = do_echo(Port) || _ <- lists:seq(1, 20)],
	%% Neither the acceptors nor the listen socket were restarted.
	Acceptors = lists:sort(ranch:procs(Name, acceptors)),
	AcceptorsSup = do_get_acceptors_sup(ListenerSup),
	Port = ranch:get_port(Name),
	ok = ranch:stop_listener(Name).

supervisor_conns_sup_crash_sleeping_acceptors(_) ->
	doc("Ensure that acceptors waiting for the connections supervisor "
		"because of max_connections recover after it crashed."),
	Name = ?FUNCTION_NAME,
	NumAcc = 10,
	NumSleeping = 6,
	{ok, ListenerSup} = ranch:start_listener(Name,
		ranch_tcp, #{num_acceptors => NumAcc, num_conns_sups => 1,
			max_connections => 1},
		echo_protocol, []),
	Port = ranch:get_port(Name),
	AcceptorsSup = do_get_acceptors_sup(ListenerSup),
	Acceptors = lists:sort(ranch:procs(Name, acceptors)),
	%% Every accepted connection is started, but its acceptor then
	%% waits in ranch_conns_sup:start_protocol/3.
	Sockets = [begin
			{ok, S} = gen_tcp:connect("localhost", Port, [binary, {active, false}]),
			S
	           end || _ <- lists:seq(1, NumSleeping)],
	ok = ranch:wait_for_connections(Name, '==', NumSleeping, 10),
	[{1, ConnsSup0}] = ranch_server:get_connections_sups(Name),
	exit(ConnsSup0, kill),
	ok = do_wait_new_conns_sup(Name, ConnsSup0, 50),
	[{1, ConnsSup}] = ranch_server:get_connections_sups(Name),
	%% The waiting acceptors recover right away.
	ok = do_wait_acceptors_monitor(Acceptors, ConnsSup, NumSleeping, 50),
	_ = [gen_tcp:close(S) || S <- Sockets],
	%% The others lose one connection each.
	ok = do_echo_until_failures(Port, NumAcc - NumSleeping, 10 * NumAcc),
	ok = do_wait_acceptors_monitor(Acceptors, ConnsSup, NumAcc, 50),
	[ok = do_echo(Port) || _ <- lists:seq(1, 20)],
	%% Neither the acceptors nor the listen socket were restarted.
	Acceptors = lists:sort(ranch:procs(Name, acceptors)),
	AcceptorsSup = do_get_acceptors_sup(ListenerSup),
	Port = ranch:get_port(Name),
	ok = ranch:stop_listener(Name).

supervisor_conns_sup_crash_keep_connection(_) ->
	doc("Ensure that a connection which survives the crash of its "
		"connections supervisor is not closed by the waiting acceptor."),
	Name = ?FUNCTION_NAME,
	{ok, _} = ranch:start_listener(Name,
		ranch_tcp, #{num_acceptors => 1, num_conns_sups => 1,
			max_connections => 1},
		trap_exit_protocol, []),
	Port = ranch:get_port(Name),
	[Acceptor] = ranch:procs(Name, acceptors),
	{ok, Socket} = gen_tcp:connect("localhost", Port, [binary, {active, false}]),
	%% Once the echo works, the acceptor waits because of max_connections.
	ok = gen_tcp:send(Socket, <<"TCP Ranch is working!">>),
	{ok, <<"TCP Ranch is working!">>} = gen_tcp:recv(Socket, 21, 1000),
	[{1, ConnsSup0}] = ranch_server:get_connections_sups(Name),
	exit(ConnsSup0, kill),
	ok = do_wait_new_conns_sup(Name, ConnsSup0, 50),
	[{1, ConnsSup}] = ranch_server:get_connections_sups(Name),
	ok = do_wait_acceptors_monitor([Acceptor], ConnsSup, 1, 50),
	%% The connection process traps exits and is still running.
	ok = gen_tcp:send(Socket, <<"TCP Ranch is working!">>),
	{ok, <<"TCP Ranch is working!">>} = gen_tcp:recv(Socket, 21, 1000),
	ok = gen_tcp:close(Socket),
	ok = ranch:stop_listener(Name).

do_get_connections_sup(Ref, Id) ->
	ConnsSups = ranch_server:get_connections_sups(Ref),
	NConnsSups = length(ConnsSups),
	{_, Pid} = lists:keyfind((Id rem NConnsSups) + 1, 1, ConnsSups),
	Pid.

do_acceptor_ids(AcceptorsSup) ->
	[{Id, Pid} || {{acceptor, _, Id}, Pid, _, _} <-
		supervisor:which_children(AcceptorsSup)].

do_wait_conns_sup_id_gone(_, _, 0) ->
	error(conns_sup_still_registered);
do_wait_conns_sup_id_gone(Name, Id, N) ->
	case lists:keyfind(Id, 1, ranch_server:get_connections_sups(Name)) of
		false ->
			ok;
		_ ->
			receive after 100 -> ok end,
			do_wait_conns_sup_id_gone(Name, Id, N - 1)
	end.

do_wait_new_acceptor(_, _, _, 0) ->
	error(acceptor_not_restarted);
do_wait_new_acceptor(AcceptorsSup, Id, OldPid, N) ->
	case lists:keyfind(Id, 1, do_acceptor_ids(AcceptorsSup)) of
		{Id, Pid} when is_pid(Pid), Pid =/= OldPid ->
			Pid;
		_ ->
			receive after 100 -> ok end,
			do_wait_new_acceptor(AcceptorsSup, Id, OldPid, N - 1)
	end.

do_get_acceptors_sup(ListenerSup) ->
	{ranch_acceptors_sup, AcceptorsSup, supervisor, _} =
		lists:keyfind(ranch_acceptors_sup, 1, supervisor:which_children(ListenerSup)),
	AcceptorsSup.

%% Connect until the given number of connections failed.
do_echo_until_failures(_, 0, _) ->
	ok;
do_echo_until_failures(_, _, 0) ->
	error(not_enough_failures);
do_echo_until_failures(Port, Failures, N) ->
	case do_echo(Port) of
		ok -> do_echo_until_failures(Port, Failures, N - 1);
		_ -> do_echo_until_failures(Port, Failures - 1, N - 1)
	end.

%% Wait until the given number of acceptors monitor the connections supervisor.
do_wait_acceptors_monitor(_, _, _, 0) ->
	error(acceptors_not_monitoring);
do_wait_acceptors_monitor(Acceptors, ConnsSup, Expected, N) ->
	Monitoring = [A || A <- Acceptors,
		{monitors, Monitors} <- [erlang:process_info(A, monitors)],
		lists:member({process, ConnsSup}, Monitors)],
	case length(Monitoring) of
		Expected ->
			ok;
		_ ->
			receive after 100 -> ok end,
			do_wait_acceptors_monitor(Acceptors, ConnsSup, Expected, N - 1)
	end.

do_wait_new_conns_sup(_, _, 0) ->
	error(no_new_conns_sup);
do_wait_new_conns_sup(Name, ConnsSup0, N) ->
	case ranch_server:get_connections_sups(Name) of
		[{1, ConnsSup}] when ConnsSup =/= ConnsSup0 ->
			ok;
		_ ->
			receive after 100 -> ok end,
			do_wait_new_conns_sup(Name, ConnsSup0, N - 1)
	end.

do_echo(Port) ->
	{ok, Socket} = gen_tcp:connect("localhost", Port, [binary, {active, false}, {packet, raw}]),
	ok = gen_tcp:send(Socket, <<"TCP Ranch is working!">>),
	Res = case gen_tcp:recv(Socket, 21, 1000) of
		{ok, <<"TCP Ranch is working!">>} -> ok;
		Error -> Error
	end,
	ok = gen_tcp:close(Socket),
	Res.

supervisor_embedded_ranch_server_crash(_) ->
	doc("Ensure that restarting ranch_server also restarts embedded listeners."),
	Name = ?FUNCTION_NAME,
	{ok, SupPid} = embedded_sup:start_link(),
	{ok, EmbeddedSupPid} = embedded_sup:start_listener(SupPid, Name,
		ranch_tcp, #{},
		echo_protocol, []),
	[{{ranch_listener_sup, Name}, ListenerPid, supervisor, _},
		{ranch_server_proxy, ProxyPid, worker, _}] = supervisor:which_children(EmbeddedSupPid),
	ProxyMonitor = monitor(process, ProxyPid),
	ListenerMonitor = monitor(process, ListenerPid),
	ok = supervisor:terminate_child(ranch_sup, ranch_server),
	receive {'DOWN', ProxyMonitor, process, ProxyPid, shutdown} -> ok after 1000 -> exit(timeout) end,
	receive {'DOWN', ListenerMonitor, process, ListenerPid, shutdown} -> ok after 1000 -> exit(timeout) end,
	{ok, _} = supervisor:restart_child(ranch_sup, ranch_server),
	receive after 1000 -> ok end,
	[{{ranch_listener_sup, Name}, _, supervisor, _},
		{ranch_server_proxy, _, worker, _}] = supervisor:which_children(EmbeddedSupPid),
	embedded_sup:stop_listener(SupPid, Name),
	embedded_sup:stop(SupPid),
	ok.

supervisor_protocol_start_link_crash(_) ->
	doc("Ensure a protocol start crash does not kill all connections."),
	Name = ?FUNCTION_NAME,
	{ok, _} = ranch:start_listener(Name,
		ranch_tcp, #{},
		crash_protocol, []),
	ConnsSups = ranch_server:get_connections_sups(Name),
	Port = ranch:get_port(Name),
	{ok, _} = gen_tcp:connect("localhost", Port, [binary, {active, true}, {packet, raw}]),
	receive after 500 -> ok end,
	ConnsSups = ranch_server:get_connections_sups(Name),
	ok = ranch:stop_listener(Name).

supervisor_server_recover_state(_) ->
	doc("Ensure that when ranch_server crashes and restarts, it recovers "
		"its state and continues monitoring the same processes."),
	Name = ?FUNCTION_NAME,
	_ = erlang:trace(new, true, [call]),
	1 = erlang:trace_pattern({ranch_server, init, 1},
		[{'_', [], [{return_trace}]}], [global]),
	{ok, _} = ranch:start_listener(Name,
		ranch_tcp, #{},
		echo_protocol, []),
	ConnsSups = ranch_server:get_connections_sups(Name),
	ServerPid = erlang:whereis(ranch_server),
	{monitors, Monitors} = erlang:process_info(ServerPid, monitors),
	erlang:exit(ServerPid, kill),
	receive
		{trace, ServerPid2, return_from, {ranch_server, init, 1}, _Result} ->
			{monitors, Monitors2} = erlang:process_info(ServerPid2, monitors),
			%% Check that ranch_server is monitoring the same processes.
			true = (lists:usort(Monitors) == lists:usort(Monitors2))
	after
		1000 ->
			error(timeout)
	end,
	ConnsSups = ranch_server:get_connections_sups(Name),
	ok = ranch:stop_listener(Name),
	%% Check ranch_server has removed the ranch_conns_sup.
	[] = ranch_server:get_connections_sups(Name),
	_ = erlang:trace(all, false, [all]),
	ok = clean_traces().

supervisor_unexpected_message(_) ->
	doc("Ensure the connections supervisor stays alive when it receives "
		"an unexpected message."),
	Name = ?FUNCTION_NAME,
	{ok, _} = ranch:start_listener(Name,
		ranch_tcp, #{},
		echo_protocol, []),
	Port = ranch:get_port(Name),
	{ok, Socket} = gen_tcp:connect("localhost", Port, [binary, {active, false}, {packet, raw}]),
	ok = gen_tcp:send(Socket, <<"TCP Ranch is working!">>),
	{ok, <<"TCP Ranch is working!">>} = gen_tcp:recv(Socket, 21, 1000),
	%% Send the unexpected message to all ranch_conns_sups.
	_ = [ConnSup ! hello || {_, ConnSup} <- ranch_server:get_connections_sups(Name)],
	%% Connection is still up.
	ok = gen_tcp:send(Socket, <<"TCP Ranch is working!">>),
	{ok, <<"TCP Ranch is working!">>} = gen_tcp:recv(Socket, 21, 1000),
	ok = ranch:stop_listener(Name),
	{error, closed} = gen_tcp:recv(Socket, 0, 1000),
	%% Make sure the listener stopped.
	?assertError(badarg, ranch:get_port(Name)),
	ok.

supervisor_conns_sup_old_spec(_) ->
	doc("A 2.3.0 connection supervisor spec restarts without keeping transport options."),
	Name = ?FUNCTION_NAME,
	{ok, _} = ranch:start_listener(Name, ranch_erlang_transport,
		#{num_acceptors => 1, num_conns_sups => 1},
		echo_protocol, []),
	Secret = <<"ranch-conns-secret">>,
	Old = #{
		socket_opts => [{key, Secret}],
		connection_type => supervisor
	},
	{ok, Pid} = ranch_conns_sup:start_link(Name, 99, ranch_erlang_transport,
		Old, echo_protocol, logger),
	unlink(Pid),
	{State, _, _, _} = sys:get_state(Pid),
	supervisor = element(5, State),
	false = contains_term(State, Secret),
	false = contains_term(supervisor:count_children(Pid), Secret),
	false = contains_term(supervisor:which_children(Pid), Secret),
	exit(Pid, kill),
	ok = ranch:stop_listener(Name).

%% Utility functions.

contains_term(Term, Term) ->
	true;
contains_term([Head|Tail], Secret) ->
	contains_term(Head, Secret) orelse contains_term(Tail, Secret);
contains_term(Term, Secret) when is_tuple(Term) ->
	contains_term(tuple_to_list(Term), Secret);
contains_term(Term, Secret) when is_map(Term) ->
	contains_term(maps:to_list(Term), Secret);
contains_term(_, _) ->
	false.

connect_loop(_, 0, _) ->
	ok;
connect_loop(Port, N, Sleep) ->
	{ok, _} = gen_tcp:connect("localhost", Port,
		[binary, {active, false}, {packet, raw}]),
	receive after Sleep -> ok end,
	connect_loop(Port, N - 1, Sleep).

receive_loop(Message, Timeout) ->
	receive_loop(Message, Timeout, 0, []).
receive_loop(Message, Timeout, N, Acc) ->
	receive {Pid, Message} ->
		receive_loop(Message, Timeout, N + 1, [Pid|Acc])
	after Timeout ->
		{N, Acc}
	end.

terminate_loop(_, []) ->
	ok;
terminate_loop(Message, [Pid|Pids]) ->
	Pid ! Message,
	terminate_loop(Message, Pids).

clean_traces() ->
	receive
		{trace, _, _, _} ->
			clean_traces();
		{trace, _, _, _, _} ->
			clean_traces()
	after 0 ->
		ok
	end.

do_get_listener_socket(ListenerSupPid) ->
	[LSocket] = do_get_listener_sockets(ListenerSupPid),
	LSocket.

do_get_listener_sockets(ListenerSupPid) ->
	[AcceptorsSupPid] = [Pid || {ranch_acceptors_sup, Pid, supervisor, _}
		<- supervisor:which_children(ListenerSupPid)],
	{links, Links} = erlang:process_info(AcceptorsSupPid, links),
	[P || P <- Links, is_port(P)].

do_conns_which_children(Name) ->
	Conns = [supervisor:which_children(ConnsSup) ||
		{_, ConnsSup} <- ranch_server:get_connections_sups(Name)],
	lists:flatten(Conns).

do_conns_count_children(Name) ->
	lists:foldl(
		fun
			(Stats, undefined) ->
				Stats;
			(Stats, Acc) ->
				lists:zipwith(
					fun ({K, V1}, {K, V2}) -> {K, V1+V2} end,
					Acc,
					Stats
				)
		end,
		undefined,
		[supervisor:count_children(ConnsSup) ||
			{_, ConnsSup} <- ranch_server:get_connections_sups(Name)]
	).

do_tcp_connect_echo(_Name, 0) ->
	error(connect_failed);
do_tcp_connect_echo(Name, N) ->
	Port = ranch:get_port(Name),
	case gen_tcp:connect("localhost", Port, [binary, {active, false}, {packet, raw}]) of
		{ok, Socket} ->
			ok = gen_tcp:send(Socket, <<"Hello!">>),
			{ok, <<"Hello!">>} = gen_tcp:recv(Socket, 6, 1000),
			gen_tcp:close(Socket);
		{error, econnrefused} ->
			timer:sleep(20),
			do_tcp_connect_echo(Name, N - 1)
	end.

do_tcp_connect_refused(_, 0) ->
	error(connect_not_refused);
do_tcp_connect_refused(Port, N) ->
	case gen_tcp:connect("localhost", Port, [binary, {active, false}, {packet, raw}]) of
		{error, econnrefused} ->
			ok;
		{ok, Socket} ->
			gen_tcp:close(Socket),
			timer:sleep(10),
			do_tcp_connect_refused(Port, N - 1);
		{error, _} ->
			timer:sleep(10),
			do_tcp_connect_refused(Port, N - 1)
	end.

%% Windows accepts SO_REUSEPORT, but a multi-socket listen is
%% not reliable: start_listener returns eacces or eaddrinuse.
%% Repeating the listen on a new port does not fix it.
do_windows_reuseport() ->
	case os:type() of
		{win32, nt} ->
			{skip, "Multi-socket reuseport listen is not reliable "
				"on Windows (eacces or eaddrinuse)."};
		_ ->
			ok
	end.

%% gen_tcp with {inet_backend, socket} rejected reuseport
%% until OTP 29.
do_backend_honors_reuseport(SockOpts) ->
	case lists:keyfind(inet_backend, 1, SockOpts) of
		{_, socket} ->
			list_to_integer(erlang:system_info(otp_release)) >= 29;
		_ ->
			true
	end.

do_os_supports_local_sockets() ->
	case os:type() of
		{unix, _} -> true;
		_ -> false
	end.

do_tempname() ->
	list_to_binary(lists:droplast(os:cmd("mktemp -u"))).

do_get_ssl_version() ->
	{ok, Vsn} = application:get_key(ssl, vsn),
	Vsns0 = re:split(Vsn, "\\D+", [{return, list}]),
	Vsns1 = lists:map(fun list_to_integer/1, Vsns0),
	case Vsns1 of
		[] -> {0, 0, 0};
		[Major] -> {Major, 0, 0};
		[Major, Minor] -> {Major, Minor, 0};
		[Major, Minor, Patch|_] -> {Major, Minor, Patch}
	end.
