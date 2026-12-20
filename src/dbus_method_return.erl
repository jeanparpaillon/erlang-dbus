-module(dbus_method_return).
-moduledoc """
Functions for D-Bus messages of type `METHOD_RETURN`, the reply of a method that succeeded.

`build/3` makes one, in a process that serves an object. `cast/1` reads one, for a process that did
not use `dbus_rpc:call/2`, which returns the values and not the message. A method that fails is
answered with `m:dbus_error`.

[D-Bus types and Erlang values](types.md) says how each type is written, and which value it takes.
""".
-include("dbus.hrl").

-ifdef(TEST).
-include_lib("eunit/include/eunit.hrl").
-endif.

-export([
    build/3,
    cast/1
]).

-doc """
Build the `METHOD_RETURN` that answers `Call`.

`Call` is the method call as it was delivered. `Signature` is the types of the
body and `Args` its values, one per type, as `dbus_method_call:build/4` takes
them: `build(Call, [string], [<<"text">>])` for one argument,
`build(Call, [], [])` for none. A method with nothing to return is still
answered, so that its caller knows it ran.

The reply goes back to the `SENDER` of the call. A call that has none came over
a connection with no bus, where there is only one peer to answer, and the
reply carries no `DESTINATION`.

The serial is the connection's to set: send the result with
`dbus_connection:send/2`.
""".
-spec build(Call :: dbus_message(), dbus_signature(), Args :: [term()]) -> dbus_message().
build(#dbus_message{} = Call, Signature, Args) when is_list(Signature), is_list(Args) ->
    Header = #dbus_header{
        type = ?TYPE_METHOD_RETURN,
        fields = dbus_message:reply_fields(Call)
    },
    %% No `SIGNATURE' field here: the marshaller writes it from `body_sig',
    %% and one set by hand does not marshal.
    #dbus_message{header = Header, body_sig = Signature, body = Args}.

-doc """
The value that a reply holds, as `dbus_rpc:call/2` returns it: `undefined` when the method returned
nothing, the bare value when it returned one, and a tuple for several.

It is `dbus_message:get_body/1`. `dbus_message:get_args/1` always gives a list, where a tuple of two
may also be one structure.
""".
-spec cast(dbus_message()) -> term().
cast(Message) ->
    dbus_message:get_body(Message).

%%%
%%% Tests
%%%
-ifdef(TEST).

%%% What these pin is that a built reply survives the marshaller: `build/3'
%%% was once correct by its own types and unsendable. So every assertion is
%%% made on the message a peer would decode, not on the record built.

-define(SENDER, <<":1.42">>).
-define(CALL_SERIAL, 7).

%% A call as a serving process receives it: the header fields of a decoded
%% message are bare values, where those of a built one are variants.
received_call(Sender) ->
    Call = dbus_method_call:build(<<"Frob">>, <<"/org/example/Object">>, [], [
        {interface, <<"org.example.Iface">>}
    ]),
    on_the_wire(with_sender(Sender, Call), ?CALL_SERIAL).

with_sender(undefined, Call) ->
    Call;
with_sender(Sender, #dbus_message{header = #dbus_header{fields = Fields} = Header} = Call) ->
    Field = {?FIELD_SENDER, #dbus_variant{type = string, value = Sender}},
    Call#dbus_message{header = Header#dbus_header{fields = [Field | Fields]}}.

on_the_wire(Message, Serial) ->
    Bin = dbus_marshaller:marshal_message(dbus_message:set_serial(Serial, Message)),
    {ok, [Decoded], <<>>} = dbus_marshaller:unmarshal_data(Bin),
    Decoded.

one_argument_test() ->
    Reply = on_the_wire(build(received_call(?SENDER), [string], [<<"pong">>]), 9),
    ?assertEqual(method_return, dbus_message:get_type(Reply)),
    ?assertEqual(?CALL_SERIAL, dbus_message:find_field(?FIELD_REPLY_SERIAL, Reply)),
    ?assertEqual(?SENDER, dbus_message:find_field(?FIELD_DESTINATION, Reply)),
    ?assertEqual(<<"pong">>, cast(Reply)).

several_arguments_test() ->
    Reply = on_the_wire(build(received_call(?SENDER), [string, uint32], [<<"pong">>, 3]), 9),
    ?assertEqual({<<"pong">>, 3}, cast(Reply)).

%% The reply a method with nothing to return still owes its caller.
no_argument_test() ->
    Reply = on_the_wire(build(received_call(?SENDER), [], []), 9),
    ?assertEqual(method_return, dbus_message:get_type(Reply)),
    ?assertEqual(?CALL_SERIAL, dbus_message:find_field(?FIELD_REPLY_SERIAL, Reply)),
    ?assertEqual(undefined, cast(Reply)).

%% One `SIGNATURE' field, the marshaller's: a second one is what `build/3'
%% used to add.
signature_is_written_once_test() ->
    #dbus_message{header = #dbus_header{fields = Fields}} =
        on_the_wire(build(received_call(?SENDER), [string], [<<"pong">>]), 9),
    ?assertMatch([_], [Field || {?FIELD_SIGNATURE, _} = Field <- Fields]).

%% No bus, so no `SENDER' on the call, and nothing to address the reply to.
call_without_sender_test() ->
    #dbus_message{header = #dbus_header{fields = Fields}} =
        Reply = on_the_wire(build(received_call(undefined), [string], [<<"pong">>]), 9),
    ?assertNot(proplists:is_defined(?FIELD_DESTINATION, Fields)),
    ?assertEqual(?CALL_SERIAL, dbus_message:find_field(?FIELD_REPLY_SERIAL, Reply)),
    ?assertEqual(<<"pong">>, cast(Reply)).

-endif.
