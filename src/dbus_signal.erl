-module(dbus_signal).
-moduledoc """
Functions for D-Bus messages of type `SIGNAL`.

`build/4,5` builds a signal, which `dbus_connection:send/2` emits. A signal is
received as `{dbus, Conn, signal, Serial, Message}` by the processes that
called `dbus_connection:subscribe/1`.
""".
-include("dbus.hrl").

-ifdef(TEST).
-include_lib("eunit/include/eunit.hrl").
-endif.

-export([
    build/4,
    build/5,
    cast/1
]).

-record(dbus_signal, {
    path = undefined :: binary() | undefined,
    interface = undefined :: binary() | undefined,
    member = undefined :: binary() | undefined
}).
-opaque t() :: #dbus_signal{}.

-type signal_opt() :: {destination, binary()}.

-export_type([t/0, signal_opt/0]).

-doc """
Build a broadcast signal: `build/5` with no option.
""".
-spec build(
    Path :: binary(),
    Interface :: binary(),
    Member :: binary(),
    Body :: {dbus_signature(), Args :: [term()]}
) -> dbus_message().
build(Path, Interface, Member, Body) ->
    build(Path, Interface, Member, Body, []).

-doc """
Build a message of type `SIGNAL`.

`Path` is the object the signal comes from, and `Interface` and `Member` are
its name. A signal carries all three, where a method call may leave the
interface out ("Signal Emission" in the specification), so none is an option.

The body is `{Signature, Args}`, the types and the values, one value per type,
as `dbus_method_call:build/4` takes them: `{[string, uint32], [<<"text">>, 3]}`,
and `{[], []}` for a signal with no argument.

```erlang
Signal = dbus_signal:build(
    <<"/com/example/Printer">>,
    <<"com.example.Printer">>,
    <<"JobDone">>,
    {[uint32], [42]}
),
{ok, _Serial} = dbus_connection:send(Conn, Signal).
```

With no option the signal is a **broadcast**: it has no `DESTINATION`, and the
bus sends it to every connection that has a match rule for it
(`dbus_bus:add_match/2`). `{destination, Name}` makes it **unicast**: the bus
delivers it to the connection that owns `Name` and to no other, and that one
needs no match rule to get it. An option that is not known is ignored.

File descriptors travel as with any other message: set `#dbus_message.fds` on
the result, an `h` in the body being an index into that list.

Nothing is sent here, and a signal has no reply. The serial is the
connection's to set: emit the result with `dbus_connection:send/2`.
""".
-spec build(
    Path :: binary(),
    Interface :: binary(),
    Member :: binary(),
    Body :: {dbus_signature(), Args :: [term()]},
    Options :: [signal_opt()]
) -> dbus_message().
build(Path, Interface, Member, {Signature, Args}, Options) when
    is_binary(Path),
    is_binary(Interface),
    is_binary(Member),
    is_list(Signature),
    is_list(Args),
    is_list(Options)
->
    Fields = [
        {?FIELD_PATH, #dbus_variant{type = object_path, value = Path}},
        {?FIELD_INTERFACE, #dbus_variant{type = string, value = Interface}},
        {?FIELD_MEMBER, #dbus_variant{type = string, value = Member}}
        | destination(proplists:get_value(destination, Options))
    ],
    Header = #dbus_header{
        type = ?TYPE_SIGNAL,
        %% The specification calls this flag meaningless on anything but a
        %% method call ("Message Format"): no reply is owed to a signal with
        %% or without it. It is set because libdbus, GDBus and sd-bus all set
        %% it -- read off the signals of `dbus-send', `gdbus emit' and
        %% `busctl emit', and of the bus's own `NameAcquired' -- so that a
        %% signal built here has the header a peer has always been sent.
        flags = ?NO_REPLY_EXPECTED,
        fields = Fields
    },
    %% No `SIGNATURE' field here: the marshaller writes it from `body_sig',
    %% and one set by hand does not marshal.
    #dbus_message{header = Header, body_sig = Signature, body = Args}.

-spec cast(dbus_message()) -> t().
cast(Message) ->
    #dbus_signal{
        path = get_binary_field(?FIELD_PATH, Message),
        interface = get_binary_field(?FIELD_INTERFACE, Message),
        member = get_binary_field(?FIELD_MEMBER, Message)
    }.

%%%
%%% Priv
%%%

%% A broadcast is a signal with no `DESTINATION' at all ("Message Bus Message
%% Routing"): the field is left out, not left empty.
destination(undefined) ->
    [];
destination(Name) when is_binary(Name) ->
    [{?FIELD_DESTINATION, #dbus_variant{type = string, value = Name}}].

get_binary_field(Field, Message) ->
    case dbus_message:find_field(Field, Message) of
        Value when is_binary(Value) ->
            Value;
        _ ->
            error({missing_field, Field})
    end.

%%%
%%% Tests
%%%
-ifdef(TEST).

%%% As for the reply builders, every assertion is made on the message a peer
%%% would decode, not on the record built: a signal that is right by its own
%%% types and does not marshal is no signal.

-define(PATH, <<"/org/example/Object">>).
-define(IFACE, <<"org.example.Iface">>).
-define(MEMBER, <<"Changed">>).

on_the_wire(Message) ->
    Bin = dbus_marshaller:marshal_message(dbus_message:set_serial(9, Message)),
    {ok, [Decoded], <<>>} = dbus_marshaller:unmarshal_data(Bin),
    Decoded.

%% The three fields a signal must have, and the one a broadcast must not.
broadcast_test() ->
    #dbus_message{header = #dbus_header{fields = Fields}} =
        Signal = on_the_wire(build(?PATH, ?IFACE, ?MEMBER, {[string], [<<"new">>]})),
    ?assertEqual(signal, dbus_message:get_type(Signal)),
    ?assertEqual(?PATH, dbus_message:find_field(?FIELD_PATH, Signal)),
    ?assertEqual(?IFACE, dbus_message:find_field(?FIELD_INTERFACE, Signal)),
    ?assertEqual(?MEMBER, dbus_message:find_field(?FIELD_MEMBER, Signal)),
    ?assertNot(proplists:is_defined(?FIELD_DESTINATION, Fields)),
    ?assertEqual(<<"new">>, dbus_message:get_body(Signal)).

unicast_test() ->
    Signal = on_the_wire(
        build(?PATH, ?IFACE, ?MEMBER, {[string], [<<"new">>]}, [{destination, <<":1.42">>}])
    ),
    ?assertEqual(<<":1.42">>, dbus_message:find_field(?FIELD_DESTINATION, Signal)),
    ?assertEqual(?PATH, dbus_message:find_field(?FIELD_PATH, Signal)),
    ?assertEqual(<<"new">>, dbus_message:get_body(Signal)).

several_arguments_test() ->
    Signal = on_the_wire(build(?PATH, ?IFACE, ?MEMBER, {[string, uint32], [<<"new">>, 3]})),
    ?assertEqual({<<"new">>, 3}, dbus_message:get_body(Signal)).

%% A signal that says something happened, and nothing more.
no_argument_test() ->
    Signal = on_the_wire(build(?PATH, ?IFACE, ?MEMBER, {[], []})),
    ?assertEqual(signal, dbus_message:get_type(Signal)),
    ?assertEqual(?MEMBER, dbus_message:find_field(?FIELD_MEMBER, Signal)),
    ?assertEqual(undefined, dbus_message:get_body(Signal)).

%% One `SIGNATURE' field, the marshaller's.
signature_is_written_once_test() ->
    #dbus_message{header = #dbus_header{fields = Fields}} =
        on_the_wire(build(?PATH, ?IFACE, ?MEMBER, {[string], [<<"new">>]})),
    ?assertMatch([_], [Field || {?FIELD_SIGNATURE, _} = Field <- Fields]).

%% The header of a signal from libdbus, GDBus or sd-bus.
no_reply_expected_test() ->
    Signal = on_the_wire(build(?PATH, ?IFACE, ?MEMBER, {[], []})),
    ?assert(dbus_method_call:no_reply_expected(Signal)).

%% Descriptors are set on the built message, as on a method call, and the
%% marshaller counts them into `UNIX_FDS'.
descriptors_test() ->
    Signal = build(?PATH, ?IFACE, ?MEMBER, {[unix_fd], [0]}),
    Bin = dbus_marshaller:marshal_message(
        dbus_message:set_serial(9, Signal#dbus_message{fds = [7]})
    ),
    {ok, [Decoded], <<>>, []} = dbus_marshaller:unmarshal_data(Bin, [7]),
    ?assertEqual(1, dbus_message:find_field(?FIELD_UNIX_FDS, Decoded)),
    ?assertEqual({ok, 7}, dbus_message:fd(dbus_message:get_body(Decoded), Decoded)).

%% An option this function does not know is not an error, as for a method
%% call.
unknown_option_is_ignored_test() ->
    #dbus_message{header = #dbus_header{fields = Fields}} =
        on_the_wire(build(?PATH, ?IFACE, ?MEMBER, {[], []}, [no_auto_start, {interface, <<"x">>}])),
    ?assertNot(proplists:is_defined(?FIELD_DESTINATION, Fields)),
    ?assertEqual(?IFACE, proplists:get_value(?FIELD_INTERFACE, Fields)).

%% Names are binaries in this library. One that is not is refused here, where
%% the mistake is, and not by the marshaller at the time of sending.
names_are_binaries_test_() ->
    Body = {[], []},
    [
        ?_assertError(function_clause, build("/org/example/Object", ?IFACE, ?MEMBER, Body)),
        ?_assertError(function_clause, build(?PATH, 'org.example.Iface', ?MEMBER, Body)),
        ?_assertError(function_clause, build(?PATH, ?IFACE, undefined, Body)),
        ?_assertError(
            function_clause, build(?PATH, ?IFACE, ?MEMBER, Body, [{destination, "x"}])
        )
    ].

-endif.
