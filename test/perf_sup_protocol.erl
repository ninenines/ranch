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

-module(perf_sup_protocol).
-behaviour(supervisor).
-behaviour(ranch_protocol).

-export([start_link/3]).
-export([init/1]).

start_link(Ref, Transport, Opts) ->
	{ok, SupPid} = supervisor:start_link(?MODULE, []),
	{ok, ConnPid} = supervisor:start_child(SupPid, #{
		id => perf_protocol,
		start => {perf_protocol, start_link, [Ref, Transport, Opts]},
		restart => temporary,
		shutdown => brutal_kill,
		type => worker,
		modules => [perf_protocol],
		significant => true
	}),
	{ok, SupPid, ConnPid}.

%% The connection child is significant. When it exits, this
%% supervisor shuts down so Ranch observes the connection exit.
%% A normal temporary child would leave the supervisor running.
init([]) ->
	{ok, {#{
		strategy => one_for_one,
		intensity => 1,
		period => 5,
		auto_shutdown => any_significant
	}, []}}.
