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

-module(perf_SUITE).
-compile(export_all).
-compile(nowarn_export_all).

-import(ct_helper, [config/2]).
-import(ct_helper, [doc/1]).

%% One TCP client.
conns() -> 10000.

%% One TLS client.
tls_conns() -> 2000.

%% Ten clients on this case's listen port. The server closes
%% first, so each 4-tuple stays in TIME_WAIT. 10 * 2000 stays
%% inside the default Linux ephemeral range 32768-60999.
many_conns() -> 2000.

%% Connections kept open so the alarm walks a long active list.
alarm_hold() -> 1000.

%% Replacements while the listener is full.
replacements() -> 10000.

%% Connections already exited when the supervisor is told to stop.
shutdown_conns() -> 10000.

%% Repetitions of the 1 MiB file.
sends() -> 256.

file_size() -> 1024 * 1024.

%% ct.

all() ->
	[{group, tcp}, {group, tcp_acceptors}, {group, tcp_sups},
		{group, tcp_supervisor}, {group, tcp_socket}, {group, ssl}].

groups() ->
	[
		{tcp, [], [
			churn_1, churn_10, at_cap, alarm,
			proxy_v1, proxy_v2, proxy_v2_cert,
			proxy_tlvs, proxy_crc32c, proxy_v1_trusted,
			remove,
			shutdown_closed,
			sendfile, sendfile_loop
		]},
		{tcp_acceptors, [], [churn_10]},
		{tcp_sups, [], [churn_10]},
		{tcp_supervisor, [], [churn_10]},
		{tcp_socket, [], [churn_10]},
		{ssl, [], [churn_1, churn_10, proxy_then_tls]}
	].

init_per_suite(Config) ->
	do_log("", []),
	%% Optionally enable `perf` for the current node.
%	spawn(fun() -> ct:pal(os:cmd("perf record -g -F 9999 -o /tmp/ranch_perf.data -p " ++ os:getpid() ++ " -- sleep 60")) end),
	File = filename:join(config(priv_dir, Config), "sendfile.bin"),
	ok = file:write_file(File, binary:copy(<<0>>, file_size())),
	[{sendfile, File}|Config].

end_per_suite(_) ->
	ok.

init_per_group(Name, Config) ->
	[{group, Name}|Config].

end_per_group(_Name, _Config) ->
	do_log("", []),
	ok.

%% The group listener does not have the options these cases
%% measure, and they warm their own socket.
init_per_testcase(Test, Config)
		when Test =:= proxy_v2_cert; Test =:= proxy_v1_trusted;
			Test =:= proxy_then_tls; Test =:= shutdown_closed ->
	flush_ready(),
	[{transport, transport(config(group, Config))}|Config];
%% A new listen port per case. TIME_WAIT is per 4-tuple, so sockets
%% closed by another case do not consume this case's ephemeral ports.
init_per_testcase(_Test, Config) ->
	flush_ready(),
	Name = config(group, Config),
	Ref = {?MODULE, Name},
	Transport = transport(Name),
	{ok, _} = ranch:start_listener(Ref, Transport, listener_opts(Name),
		protocol(Name), #{}),
	try
		warmup(Transport, ranch:get_port(Ref), none)
	catch
		Class:Reason:Stack ->
			_ = ranch:stop_listener(Ref),
			erlang:raise(Class, Reason, Stack)
	end,
	[{ref, Ref}, {transport, Transport}|Config].

end_per_testcase(Test, _Config)
		when Test =:= proxy_v2_cert; Test =:= proxy_v1_trusted;
			Test =:= proxy_then_tls; Test =:= shutdown_closed ->
	ok;
end_per_testcase(_Test, Config) ->
	ok = ranch:stop_listener(config(ref, Config)).

transport(ssl) ->
	ranch_ssl;
transport(_) ->
	ranch_tcp.

protocol(tcp_supervisor) ->
	perf_sup_protocol;
protocol(_) ->
	perf_protocol.

listener_opts(Name) ->
	listener_opts(Name, listen_base()).

%% Loopback only. The cap is above the busiest case (alarm holds
%% 1000) and stops a stray client from spawning without limit.
listen_base() ->
	#{
		num_acceptors => 1,
		num_conns_sups => 1,
		max_connections => 2048,
		socket_opts => [{ip, {127, 0, 0, 1}}]
	}.

listener_opts(tcp, Opts) ->
	maps:merge(#{trusted_proxies => trusted_proxies()}, Opts);
listener_opts(tcp_acceptors, Opts) ->
	N = erlang:system_info(schedulers),
	Opts#{num_acceptors => N, num_conns_sups => 1};
listener_opts(tcp_sups, Opts) ->
	N = erlang:system_info(schedulers),
	Opts#{num_acceptors => N, num_conns_sups => N};
listener_opts(tcp_supervisor, Opts) ->
	Opts#{connection_type => supervisor};
listener_opts(tcp_socket, Opts) ->
	Opts#{socket_opts => [{inet_backend, socket}, {ip, {127, 0, 0, 1}}]};
listener_opts(ssl, Opts) ->
	Opts#{
		trusted_proxies => trusted_proxies(),
		socket_opts => [{ip, {127, 0, 0, 1}}
			|ct_helper:get_certs_from_ets() ++ [{verify, verify_none}]]
	}.

trusted_proxies() ->
	[{{127, 0, 0, 1}, 32}].

%% 127.0.0.1 is the peer. Earlier entries do not match, so the
%% check walks to the last entry.
long_trusted_proxies() ->
	Misses = [{{10, 0, 0, N}, 32} || N <- lists:seq(1, 31)],
	Misses ++ [{{127, 0, 0, 1}, 32}].

%% Tests: connection churn.

churn_1(Config) ->
	doc("Connect, handshake and close; 1 client."),
	do_churn(churn_1, Config, 1, count(Config), none).

churn_10(Config) ->
	doc("Connect, handshake and close; 10 clients."),
	do_churn(churn_10, Config, 10, many_conns(), none).

at_cap(Config) ->
	doc("Stop one of 100 held connections and accept a new one."),
	Ref = config(ref, Config),
	ok = ranch:set_max_connections(Ref, 100),
	ok = ranch:set_protocol_options(Ref, #{mode => hold, owner => self()}),
	try
		Port = ranch:get_port(Ref),
		Held = open_hold(Port, 100),
		flush_ready(),
		{Time, Held1} = timer:tc(fun() -> replace(Port, Held, replacements()) end),
		do_log_reqs(Config, at_cap, Time, replacements()),
		_ = [gen_tcp:close(Sock) || {_, Sock} <- Held1]
	after
		ok = ranch:set_protocol_options(Ref, #{}),
		stop_connections(Ref)
	end.

alarm(Config) ->
	doc("Short connections while 1000 stay open under a num_connections alarm."),
	Ref = config(ref, Config),
	N = alarm_hold(),
	Opts0 = ranch:get_transport_options(Ref),
	ok = ranch:set_protocol_options(Ref, #{mode => hold, owner => self()}),
	Held = open_hold(ranch:get_port(Ref), N),
	flush_ready(),
	%% Cooldown 0 leaves the alarm armed. With N connections held,
	%% every churn connection walks that list and spawns the callback.
	Alarm = #{
		type => num_connections,
		threshold => N,
		cooldown => 0,
		callback => fun(_, _, _, _) -> ok end
	},
	try
		ok = ranch:set_transport_options(Ref, Opts0#{alarms => #{perf => Alarm}}),
		do_churn(alarm, Config, 1, conns(), none)
	after
		ok = ranch:set_transport_options(Ref, Opts0),
		_ = [gen_tcp:close(Sock) || {_, Sock} <- Held],
		ok = ranch:set_protocol_options(Ref, #{}),
		stop_connections(Ref)
	end.

%% Tests: PROXY header on the accept path.

proxy_v1(Config) ->
	doc("Version 1 PROXY header, then handshake and close."),
	do_churn(proxy_v1, Config, 1, conns(), v1).

proxy_v2(Config) ->
	doc("Version 2 PROXY header, then handshake and close."),
	do_churn(proxy_v2, Config, 1, conns(), v2).

proxy_v2_cert(Config) ->
	doc("Version 2 PROXY header with a client certificate."),
	%% The listen buffer is smaller than the header, so the first
	%% recv is short and the remainder is one counted recv.
	Ref = {?MODULE, proxy_v2_cert},
	Opts = listener_opts(tcp, (listen_base())#{
		socket_opts => [{ip, {127, 0, 0, 1}}, {buffer, 256}]
	}),
	{ok, _} = ranch:start_listener(Ref, ranch_tcp, Opts, perf_protocol, #{}),
	try
		ok = ranch:set_protocol_options(Ref, proto_opts(cert)),
		warmup(ranch_tcp, ranch:get_port(Ref), cert),
		ok = ranch:set_protocol_options(Ref, #{}),
		do_churn(proxy_v2_cert, Config, Ref, 1, conns(), cert)
	after
		ok = ranch:stop_listener(Ref)
	end.

proxy_tlvs(Config) ->
	doc("Version 2 PROXY header with TLVs, then handshake and close."),
	do_churn(proxy_tlvs, Config, 1, conns(), tlvs).

proxy_crc32c(Config) ->
	doc("Version 2 PROXY header with a CRC32C checksum, then handshake and close."),
	do_churn(proxy_crc32c, Config, 1, conns(), crc32c).

proxy_v1_trusted(Config) ->
	doc("Version 1 PROXY header against a long trusted_proxies list."),
	Ref = {?MODULE, proxy_v1_trusted},
	Opts = listener_opts(tcp, (listen_base())#{
		trusted_proxies => long_trusted_proxies()
	}),
	{ok, _} = ranch:start_listener(Ref, ranch_tcp, Opts, perf_protocol, #{}),
	try
		ok = ranch:set_protocol_options(Ref, proto_opts(v1)),
		warmup(ranch_tcp, ranch:get_port(Ref), v1),
		ok = ranch:set_protocol_options(Ref, #{}),
		do_churn(proxy_v1_trusted, Config, Ref, 1, conns(), v1)
	after
		ok = ranch:stop_listener(Ref)
	end.

remove(Config) ->
	doc("Handshake, remove_connection, then close."),
	do_churn(remove, Config, 1, conns(), remove).

%% Tests: shutdown.

shutdown_closed(Config) ->
	doc("Stop the listener after every connection has exited."),
	Ref = {?MODULE, shutdown_closed},
	N = shutdown_conns(),
	Opts = listener_opts(tcp, (listen_base())#{
		max_connections => N,
		shutdown => infinity
	}),
	{ok, _} = ranch:start_listener(Ref, ranch_tcp, Opts, perf_protocol, #{}),
	try
		ok = ranch:set_protocol_options(Ref, #{mode => hold, owner => self()}),
		Held = open_hold(ranch:get_port(Ref), N),
		flush_ready(),
		[{_, ConnsSup}] = ranch_server:get_connections_sups(Ref),
		%% The shutdown signal has to be queued before the exits,
		%% or the normal loop consumes them one by one.
		true = erlang:suspend_process(ConnsSup),
		try
			{StopPid, StopRef} = spawn_monitor(fun() ->
				ok = ranch:stop_listener(Ref)
			end),
			ok = wait_shutdown_queued(ConnsSup),
			Mons = [monitor(process, Pid) || {Pid, _} <- Held],
			_ = [begin
				exit(Pid, kill),
				_ = gen_tcp:close(Sock)
			end || {Pid, Sock} <- Held],
			_ = [receive
				{'DOWN', Mon, process, _, _} ->
					ok
			after 5000 ->
				error(timeout)
			end || Mon <- Mons],
			{Time, ok} = timer:tc(fun() ->
				true = erlang:resume_process(ConnsSup),
				receive
					{'DOWN', StopRef, process, StopPid, normal} ->
						ok
				after 120000 ->
					error(timeout)
				end
			end),
			do_log("~32s: ~8bµs", [do_label(Config, shutdown_closed), Time])
		after
			%% A failure before resume leaves the supervisor suspended.
			%% stop_listener is already waiting on it, and its shutdown
			%% is infinity, so resume before the outer cleanup.
			case process_info(ConnsSup, status) of
				{status, suspended} ->
					true = erlang:resume_process(ConnsSup);
				_ ->
					ok
			end
		end
	after
		_ = ranch:stop_listener(Ref)
	end.

%% Tests: sendfile.

sendfile(Config) ->
	doc("ranch_tcp:sendfile of a 1 MiB file."),
	do_sendfile(sendfile, Config, native).

sendfile_loop(Config) ->
	doc("ranch_transport:sendfile of a 1 MiB file."),
	do_sendfile(sendfile_loop, Config, loop).

%% Tests: TLS.

proxy_then_tls(Config) ->
	doc("PROXY header, paused TLS handshake, then handshake_continue."),
	Ref = {?MODULE, proxy_then_tls},
	Base = listener_opts(ssl),
	SocketOpts = maps:get(socket_opts, Base),
	Opts = Base#{socket_opts => [{handshake, hello}|SocketOpts]},
	{ok, _} = ranch:start_listener(Ref, ranch_ssl, Opts, perf_protocol, #{}),
	try
		%% {handshake, hello} pauses ranch:handshake/1. The warmup
		%% has to continue that handshake or the protocol exits.
		ok = ranch:set_protocol_options(Ref, proto_opts(continue)),
		warmup(ranch_ssl, ranch:get_port(Ref), continue),
		ok = ranch:set_protocol_options(Ref, #{}),
		do_churn(proxy_then_tls, Config, Ref, 1, tls_conns(), continue)
	after
		ok = ranch:stop_listener(Ref)
	end.

%% Support.

do_churn(What, Config, NumClients, Count, Mode) ->
	do_churn(What, Config, config(ref, Config), NumClients, Count, Mode).

do_churn(What, Config, Ref, NumClients, Count, Mode) ->
	ok = ranch:set_protocol_options(Ref, proto_opts(Mode)),
	try
		Port = ranch:get_port(Ref),
		Transport = config(transport, Config),
		Clients = [spawn_link(?MODULE, churn_proc, [
			self(), What, Transport, Port, Mode, (C - 1) * Count, Count
		]) || C <- lists:seq(1, NumClients)],
		ok = wait_ready(What, Clients),
		{Time, _} = timer:tc(?MODULE, churn_go, [What, Clients]),
		do_log_reqs(Config, What, Time, NumClients * Count)
	after
		_ = ranch:set_protocol_options(Ref, #{})
	end.

count(Config) ->
	case config(transport, Config) of
		ranch_ssl ->
			tls_conns();
		ranch_tcp ->
			conns()
	end.

proto_opts(none) ->
	#{};
proto_opts(remove) ->
	#{mode => remove};
proto_opts(continue) ->
	#{proxy => true, continue => true};
proto_opts(_) ->
	#{proxy => true}.

header(Mode, Base, N) ->
	proxy_bin(proxy_info(Mode, Base + N), build_opts(Mode)).

build_opts(crc32c) ->
	#{checksum => crc32c};
build_opts(_) ->
	#{}.

headers(Mode, _, Count) when Mode =:= none; Mode =:= remove ->
	lists:duplicate(Count, none);
headers(Mode, Base, Count) ->
	[header(Mode, Base, N) || N <- lists:seq(1, Count)].

churn_proc(Parent, What, Transport, Port, Mode, Base, Count) ->
	Headers = headers(Mode, Base, Count),
	Parent ! {What, ready},
	receive {What, go} -> ok end,
	churn_headers(Transport, Port, Headers),
	Parent ! {What, done}.

wait_ready(What, Clients) ->
	_ = [receive {What, ready} -> ok after 10000 -> error(timeout) end
		|| _ <- Clients],
	ok.

churn_go(What, Clients) ->
	_ = [Pid ! {What, go} || Pid <- Clients],
	_ = [receive {What, done} -> ok after 300000 -> error(timeout) end
		|| _ <- Clients],
	ok.

warmup(Transport, Port, Mode) ->
	churn_headers(Transport, Port, headers(Mode, 0, 200)).

churn_headers(_, _, []) ->
	ok;
churn_headers(ranch_tcp, Port, [Header|Rest]) ->
	{ok, Sock} = connect_tcp(Port),
	ok = send_header(Sock, Header),
	ok = wait_tcp_closed(Sock),
	ok = gen_tcp:close(Sock),
	churn_headers(ranch_tcp, Port, Rest);
churn_headers(ranch_ssl, Port, [Header|Rest]) ->
	Sock = connect_tls(Port, Header),
	ok = wait_tls_closed(Sock),
	ok = ssl:close(Sock),
	churn_headers(ranch_ssl, Port, Rest).

connect_tcp(Port) ->
	gen_tcp:connect({127, 0, 0, 1}, Port,
		[binary, {active, false}, {nodelay, true}], 5000).

connect_tls(Port, none) ->
	{ok, Sock} = ssl:connect({127, 0, 0, 1}, Port, tls_opts(), 5000),
	Sock;
connect_tls(Port, Header) ->
	{ok, TCP} = connect_tcp(Port),
	ok = gen_tcp:send(TCP, Header),
	{ok, Sock} = ssl:connect(TCP, tls_opts(), 5000),
	Sock.

tls_opts() ->
	[binary, {active, false}, {nodelay, true},
		{verify, verify_none}, {versions, ['tlsv1.2']}].

send_header(_, none) ->
	ok;
send_header(Sock, Header) ->
	gen_tcp:send(Sock, Header).

wait_tcp_closed(Sock) ->
	case gen_tcp:recv(Sock, 0, 5000) of
		{error, closed} ->
			ok;
		Other ->
			error(Other)
	end.

wait_tls_closed(Sock) ->
	case ssl:recv(Sock, 0, 5000) of
		{error, closed} ->
			ok;
		Other ->
			error(Other)
	end.

open_hold(Port, N) ->
	open_hold(Port, N, []).

open_hold(_, 0, Acc) ->
	Acc;
open_hold(Port, N, Acc) ->
	{ok, Sock} = connect_tcp(Port),
	receive
		{ready, Pid} ->
			Pid ! {hold, self()},
			open_hold(Port, N - 1, [{Pid, Sock}|Acc])
	after 5000 ->
		error(timeout)
	end.

%% Stop the newest connection and accept its replacement.
%% The other connections stay open, so the acceptor was sleeping.
replace(_, Held, 0) ->
	Held;
replace(Port, [{Pid, Sock}|Rest], N) ->
	Pid ! stop,
	_ = gen_tcp:close(Sock),
	{ok, Sock1} = connect_tcp(Port),
	receive
		{ready, Pid1} ->
			Pid1 ! {hold, self()},
			replace(Port, [{Pid1, Sock1}|Rest], N - 1)
	after 5000 ->
		error(timeout)
	end.

do_sendfile(What, Config, Kind) ->
	Ref = config(ref, Config),
	ok = ranch:set_protocol_options(Ref, #{
		mode => sendfile,
		kind => Kind,
		filename => config(sendfile, Config),
		owner => self()
	}),
	try
		Port = ranch:get_port(Ref),
		{ok, Sock} = connect_tcp(Port),
		Proto = receive
			{ready, Pid} ->
				Pid
		after 5000 ->
			error(timeout)
		end,
		flush_ready(),
		N = sends(),
		Size = N * file_size(),
		{Time, ok} = timer:tc(fun() ->
			Proto ! {go, N, self()},
			ok = recv_all(Sock, Size),
			receive
				{done, Proto} ->
					ok
			after 120000 ->
				error(timeout)
			end
		end),
		Proto ! stop,
		ok = gen_tcp:close(Sock),
		do_log_bytes(Config, What, Time, Size)
	after
		ok = ranch:set_protocol_options(Ref, #{}),
		stop_connections(Ref)
	end.

recv_all(_, 0) ->
	ok;
recv_all(Sock, Left) ->
	{ok, Data} = gen_tcp:recv(Sock, 0, 30000),
	recv_all(Sock, Left - byte_size(Data)).

wait_shutdown_queued(Pid) ->
	wait_shutdown_queued(Pid, 100).

wait_shutdown_queued(_, 0) ->
	error(timeout);
wait_shutdown_queued(Pid, N) ->
	case process_info(Pid, messages) of
		{messages, [{'EXIT', _, shutdown}|_]} ->
			ok;
		_ ->
			receive after 50 -> ok end,
			wait_shutdown_queued(Pid, N - 1)
	end.

stop_connections(Ref) ->
	flush_ready(),
	_ = [exit(Pid, shutdown) || Pid <- ranch:procs(Ref, connections)],
	wait_stopped(Ref, 200).

flush_ready() ->
	receive
		{ready, Pid} ->
			Pid ! stop,
			flush_ready()
	after 0 ->
		ok
	end.

wait_stopped(Ref, N) ->
	case ranch:procs(Ref, connections) of
		[] ->
			ok;
		_ when N =< 0 ->
			error(timeout);
		_ ->
			receive after 50 -> ok end,
			wait_stopped(Ref, N - 1)
	end.

proxy_bin(Info, Opts) ->
	iolist_to_binary(ranch_proxy_header:header(Info, Opts)).

%% The source changes on every connection. A cached header cannot
%% match the next one. IPv4 keeps the certificate header the same
%% length, so the short listen buffer still splits it.
proxy_info(v1, N) ->
	proxy_base(1, N);
proxy_info(v2, N) ->
	proxy_base(2, N);
proxy_info(continue, N) ->
	proxy_info(v2, N);
proxy_info(crc32c, N) ->
	proxy_info(v2, N);
proxy_info(cert, N) ->
	(proxy_info(v2, N))#{
		ssl => #{
			client => [ssl, cert_conn],
			verified => true,
			client_cert => binary:copy(<<$a>>, 4096)
		}
	};
proxy_info(tlvs, N) ->
	Id = integer_to_binary(N),
	(proxy_info(v2, N))#{
		alpn => <<"h2">>,
		authority => <<"app.example">>,
		unique_id => Id,
		raw_tlvs => [{16#ea, <<"i-", Id/binary>>}]
	}.

proxy_base(Version, N) ->
	#{
		version => Version,
		command => proxy,
		transport_family => ipv4,
		transport_protocol => stream,
		src_address => src_address(N),
		src_port => src_port(N),
		dest_address => {192, 168, 0, 1},
		dest_port => 443
	}.

src_address(N) ->
	V = N + 1,
	{1, 2, (V bsr 8) band 16#ff, V band 16#ff}.

src_port(N) ->
	(N rem 65535) + 1.

do_log_reqs(Config, What, Time, Conns) ->
	do_log("~32s: ~8bµs ~8.1fconns/s", [
		do_label(Config, What), Time, Conns / Time * 1000000]).

do_log_bytes(Config, What, Time, Bytes) ->
	do_log("~32s: ~8bµs ~8.1fMB/s", [
		do_label(Config, What), Time, Bytes / Time]).

do_label(Config, What) ->
	[atom_to_list(config(group, Config)), $., atom_to_list(What)].

do_log(Str, Args) ->
	ct:log(Str, Args),
	io:format(ct_default_gl, Str ++ "~n", Args).
