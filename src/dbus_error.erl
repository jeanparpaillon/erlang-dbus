-module(dbus_error).
-moduledoc """
Functions for D-Bus messages of type `ERROR`.

`build/3` answers a method call with any error. `unknown_object/1`,
`unknown_interface/1` and `unknown_method/1` are the three a call gets when
nothing can take it. `cast/1` reads an error received.
""".
-include("dbus.hrl").
-include_lib("kernel/include/logger.hrl").

-ifdef(TEST).
-include_lib("eunit/include/eunit.hrl").
-endif.

-export([
    build/3,
    unknown_object/1,
    unknown_interface/1,
    unknown_method/1,
    cast/1
]).

-doc """
An error that was received: its name and its text, `{<<"org.example.Error.NoPaper">>, <<"Tray 2">>}`,
or its name alone when it has no text.
""".
-type t() :: binary() | {binary(), binary()}.
-export_type([t/0]).

-doc """
Build the `ERROR` that answers `Call`.

`Call` is the method call as it was delivered. `ErrName` is the name of the
error, formed like an interface name
(`<<"org.example.Error.OutOfPaper">>`), and `ErrText` the message a person
reads: it becomes the single string of the body, which is where
`cast/1` and every other binding look for it.

The reply goes back to the `SENDER` of the call, and carries no `DESTINATION`
when the call has none. The serial is the connection's to set: send the result
with `dbus_connection:send/2`.
""".
-spec build(
    Call :: dbus_message(),
    ErrName :: binary() | list(),
    ErrText :: binary() | list()
) -> dbus_message().
build(#dbus_message{} = Call, ErrName, ErrText) ->
    Fields = [
        {?FIELD_ERROR_NAME, #dbus_variant{type = string, value = ErrName}}
        | dbus_message:reply_fields(Call)
    ],
    Header = #dbus_header{type = ?TYPE_ERROR, fields = Fields},
    %% The body is a list of arguments even for one, and there is no
    %% `SIGNATURE' field: the marshaller writes it from `body_sig', and one set
    %% by hand does not marshal.
    #dbus_message{header = Header, body_sig = [string], body = [ErrText]}.

-doc """
The `org.freedesktop.DBus.Error.UnknownObject` that answers `Call`: nothing
serves its object path.
""".
-spec unknown_object(Call :: dbus_message()) -> dbus_message().
unknown_object(Call) ->
    Path = name(?FIELD_PATH, Call),
    build(Call, ?DBUS_ERROR_UNKNOWN_OBJECT, <<"Unknown object '", Path/binary, "'.">>).

-doc """
The `org.freedesktop.DBus.Error.UnknownInterface` that answers `Call`: its
object exists and does not implement the interface the call names.
""".
-spec unknown_interface(Call :: dbus_message()) -> dbus_message().
unknown_interface(Call) ->
    Interface = name(?FIELD_INTERFACE, Call),
    build(
        Call,
        ?DBUS_ERROR_UNKNOWN_INTERFACE,
        <<"Unknown interface '", Interface/binary, "'.">>
    ).

-doc """
The `org.freedesktop.DBus.Error.UnknownMethod` that answers `Call`: its object
exists and has no such method.

The text names the interface when the call does. `INTERFACE` is optional in a
method call, so it may name the member alone.
""".
-spec unknown_method(Call :: dbus_message()) -> dbus_message().
unknown_method(Call) ->
    Member = name(?FIELD_MEMBER, Call),
    Text =
        case dbus_message:find_field(?FIELD_INTERFACE, Call) of
            Interface when is_binary(Interface) ->
                <<"Unknown method '", Member/binary, "' on interface '", Interface/binary, "'.">>;
            _ ->
                <<"Unknown method '", Member/binary, "'.">>
        end,
    build(Call, ?DBUS_ERROR_UNKNOWN_METHOD, Text).

-doc """
The name and the text of an error that was received.

`dbus_rpc:call/2` returns this already, as `{error, Error}`. It raises
`error(invalid_error_message)` for a message that is not an error.
""".
-spec cast(dbus_message()) -> t().
cast(Message) ->
    case dbus_message:get_type(Message) of
        error ->
            Name = get_err_name(Message),
            case dbus_message:get_body(Message) of
                undefined ->
                    Name;
                Body when is_binary(Body) ->
                    {Name, Body};
                Body ->
                    ?LOG_DEBUG("Ignoring invalid error body: ~p", [Body]),
                    Name
            end;
        _ ->
            error(invalid_error_message)
    end.

%%%
%%% Private Functions
%%%
get_err_name(Message) ->
    case dbus_message:find_field(?FIELD_ERROR_NAME, Message) of
        Name when is_binary(Name) ->
            Name;
        _ ->
            error(invalid_error_message)
    end.

%% The value of a field for an error text. Nothing here checks that a call has
%% the fields the specification requires of it, and a text is no place to fail
%% over one that is missing: the error is still the right answer.
name(Code, Call) ->
    case dbus_message:find_field(Code, Call) of
        Name when is_binary(Name) -> Name;
        _ -> <<>>
    end.

%%%
%%% Tests
%%%
-ifdef(TEST).

%%% What these pin is that a built error survives the marshaller: `build/3'
%%% was once correct by its own types and unsendable. So every assertion is
%%% made on the message a peer would decode, not on the record built.

-define(SENDER, <<":1.42">>).
-define(CALL_SERIAL, 7).
-define(PATH, <<"/org/example/Object">>).
-define(IFACE, <<"org.example.Iface">>).
-define(MEMBER, <<"Frob">>).

%% A call as a serving process receives it: the header fields of a decoded
%% message are bare values, where those of a built one are variants.
received_call(Options) ->
    Call = dbus_method_call:build(?MEMBER, ?PATH, [], proplists:delete(sender, Options)),
    on_the_wire(with_sender(proplists:get_value(sender, Options), Call), ?CALL_SERIAL).

received_call() ->
    received_call([{interface, ?IFACE}, {sender, ?SENDER}]).

with_sender(undefined, Call) ->
    Call;
with_sender(Sender, #dbus_message{header = #dbus_header{fields = Fields} = Header} = Call) ->
    Field = {?FIELD_SENDER, #dbus_variant{type = string, value = Sender}},
    Call#dbus_message{header = Header#dbus_header{fields = [Field | Fields]}}.

on_the_wire(Message, Serial) ->
    Bin = dbus_marshaller:marshal_message(dbus_message:set_serial(Serial, Message)),
    {ok, [Decoded], <<>>} = dbus_marshaller:unmarshal_data(Bin),
    Decoded.

build_test() ->
    Name = <<"org.example.Error.OutOfPaper">>,
    Error = on_the_wire(build(received_call(), Name, <<"Tray 2 is empty">>), 9),
    ?assertEqual(error, dbus_message:get_type(Error)),
    ?assertEqual(?CALL_SERIAL, dbus_message:find_field(?FIELD_REPLY_SERIAL, Error)),
    ?assertEqual(?SENDER, dbus_message:find_field(?FIELD_DESTINATION, Error)),
    ?assertEqual({Name, <<"Tray 2 is empty">>}, cast(Error)).

%% Names and texts are binaries in this library, and a string still marshals.
build_from_strings_test() ->
    Error = on_the_wire(build(received_call(), "org.example.Error.Jam", "Open door B"), 9),
    ?assertEqual({<<"org.example.Error.Jam">>, <<"Open door B">>}, cast(Error)).

%% One `SIGNATURE' field, the marshaller's: a second one is what `build/3'
%% used to add.
signature_is_written_once_test() ->
    #dbus_message{header = #dbus_header{fields = Fields}} =
        on_the_wire(build(received_call(), <<"org.example.Error.Jam">>, <<"Open door B">>), 9),
    ?assertMatch([_], [Field || {?FIELD_SIGNATURE, _} = Field <- Fields]).

%% No bus, so no `SENDER' on the call, and nothing to address the error to.
call_without_sender_test() ->
    Call = received_call([{interface, ?IFACE}]),
    #dbus_message{header = #dbus_header{fields = Fields}} =
        Error = on_the_wire(build(Call, <<"org.example.Error.Jam">>, <<"Open door B">>), 9),
    ?assertNot(proplists:is_defined(?FIELD_DESTINATION, Fields)),
    ?assertEqual(?CALL_SERIAL, dbus_message:find_field(?FIELD_REPLY_SERIAL, Error)),
    ?assertEqual({<<"org.example.Error.Jam">>, <<"Open door B">>}, cast(Error)).

unknown_object_test() ->
    Error = on_the_wire(unknown_object(received_call()), 9),
    ?assertEqual(?CALL_SERIAL, dbus_message:find_field(?FIELD_REPLY_SERIAL, Error)),
    ?assertEqual(
        {?DBUS_ERROR_UNKNOWN_OBJECT, <<"Unknown object '/org/example/Object'.">>},
        cast(Error)
    ).

unknown_interface_test() ->
    Error = on_the_wire(unknown_interface(received_call()), 9),
    ?assertEqual(
        {?DBUS_ERROR_UNKNOWN_INTERFACE, <<"Unknown interface 'org.example.Iface'.">>},
        cast(Error)
    ).

unknown_method_test() ->
    Error = on_the_wire(unknown_method(received_call()), 9),
    ?assertEqual(
        {?DBUS_ERROR_UNKNOWN_METHOD, <<"Unknown method 'Frob' on interface 'org.example.Iface'.">>},
        cast(Error)
    ).

%% `INTERFACE' is optional in a method call.
unknown_method_without_interface_test() ->
    Error = on_the_wire(unknown_method(received_call([{sender, ?SENDER}])), 9),
    ?assertEqual({?DBUS_ERROR_UNKNOWN_METHOD, <<"Unknown method 'Frob'.">>}, cast(Error)).

-endif.
