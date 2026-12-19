-module(dbus_message).
-moduledoc """
Helpers for accessing low-level message structures.
""".

-include("dbus.hrl").

-elvis([
    {elvis_style, export_used_types, #{ignore => [dbus_message]}}
]).

-ifdef(TEST).
-include_lib("eunit/include/eunit.hrl").
-endif.

-type method_opt() ::
    {interface, binary()}
    | {destination, binary()}
    | no_reply_expected
    | no_auto_start.

-export_type([method_opt/0]).

-export([
    get_serial/1,
    set_serial/2,
    get_type/1,
    get_body/1,
    get_args/1,
    get_typed_args/1,
    find_field/2,
    find_field/3,
    reply_fields/1,
    fd/2
]).

-doc "Get serial number from message.".
-spec get_serial(dbus_message()) -> dbus_serial().
get_serial(#dbus_message{header = #dbus_header{serial = Serial}}) ->
    Serial.

-doc "Set serial number of a message.".
-spec set_serial(dbus_serial(), dbus_message()) -> dbus_message().
set_serial(Serial, #dbus_message{header = Header} = Message) ->
    Header2 = Header#dbus_header{serial = Serial},
    Message#dbus_message{header = Header2}.

-doc "Returns message type".
-spec get_type(dbus_message()) -> dbus_message_type().
get_type(#dbus_message{header = #dbus_header{type = Type}}) ->
    type_name(Type).

-doc "Returns message body".
-spec get_body(dbus_message()) -> term().
get_body(#dbus_message{body = Body}) ->
    Body.

-doc """
The arguments of a message, as a list: one element per complete type of its
signature, whatever the type of the message.

`get_body/1` does not tell them apart. A decoded body is `undefined`, a bare
value or a tuple, and `{<<"a">>, <<"b">>}` is two strings or one structure: only
the `SIGNATURE` header field says which.

| Message | `get_body/1` | `get_args/1` |
|---|---|---|
| decoded, no `SIGNATURE` field | `undefined` | `[]` |
| decoded, signature `s` | `<<"a">>` | `[<<"a">>]` |
| decoded, signature `(ss)` | `{<<"a">>, <<"b">>}` | `[{<<"a">>, <<"b">>}]` |
| decoded, signature `ss` | `{<<"a">>, <<"b">>}` | `[<<"a">>, <<"b">>]` |
| built, with a builder | the list given to the builder | that list |
""".
-spec get_args(dbus_message()) -> [term()].
get_args(#dbus_message{body_sig = undefined, body = Body} = Message) ->
    %% The marshaller leaves `body_sig' unset on what it decodes, so the
    %% signature is the header field, a bare binary there. It parsed once
    %% already, to decode the body: anything but `ok' here is a message that did
    %% not come from the marshaller.
    {ok, Types} = dbus_marshaller:unmarshal_signature(find_field(?FIELD_SIGNATURE, Message, <<>>)),
    case Types of
        [] -> [];
        [_] -> [Body];
        [_, _ | _] -> tuple_to_list(Body)
    end;
get_args(#dbus_message{body = undefined}) ->
    [];
get_args(#dbus_message{body = Args}) ->
    Args.

-doc """
The arguments of a message, as `get_args/1` gives them, with the type of each
variant.

A variant says its type on the wire, and decodes to its bare value: an `int32` 5
and a `uint32` 5 are both `5`, a string and an object path are both a binary, and
the signature of the message says `v`. Here each variant, at any depth, is the
`#dbus_variant{type, value}` a builder takes.

| Message | `get_args/1` | `get_typed_args/1` |
|---|---|---|
| decoded, `v` holding an `int32` | `[5]` | `[#dbus_variant{type = int32, value = 5}]` |
| decoded, `a{sv}` | `[#{<<"k">> => 5}]` | `[#{<<"k">> => #dbus_variant{type = int32, value = 5}}]` |
| decoded, `su` | `[<<"a">>, 5]` | the same |
| built, with a builder | the list given to the builder | that list |

Given back to a builder with the same signature, the list makes the same
arguments. That of `get_args/1` may not: the type of a bare value is chosen
again.

A body that has a variant is decoded a second time for this, at each call.
""".
-spec get_typed_args(dbus_message()) -> [term()].
get_typed_args(#dbus_message{body_bin = undefined} = Message) ->
    %% Built, or with no variant in its signature: nothing to add.
    get_args(Message);
get_typed_args(#dbus_message{header = #dbus_header{endian = Endian}, body_bin = Bin} = Message) ->
    dbus_marshaller:unmarshal_typed_args(find_field(?FIELD_SIGNATURE, Message), Bin, Endian).

-doc """
Find a specific field of a message, or of a message header.

The header form is what the marshaller needs: while unmarshaling, the header is
decoded before the body, so there is no message to look the signature field up in
yet.

Returns `Default` if not found.
""".
-spec find_field(Code :: integer(), dbus_message() | dbus_header(), Default) ->
    Default.
find_field(Code, #dbus_message{header = Header}, Default) ->
    find_field(Code, Header, Default);
find_field(Code, #dbus_header{fields = Fields}, Default) ->
    proplists:get_value(Code, Fields, Default).

find_field(Code, MessageOrHeader) ->
    find_field(Code, MessageOrHeader, undefined).

-doc """
The header fields every reply to `Call` carries, whatever its type.

`REPLY_SERIAL` is what makes the message a reply to this call and to no other.
`DESTINATION` is the `SENDER` of the call: on a bus it is what routes the reply
back, and the bus sets `SENDER` on everything it delivers. A call with no
`SENDER` came over a connection with no bus, and its reply is not addressed.

`Call` is the message as delivered. `m:dbus_method_return` and `m:dbus_error`
add what is their own.
""".
-spec reply_fields(Call :: dbus_message()) -> [dbus_header_field()].
reply_fields(#dbus_message{} = Call) ->
    ReplySerial = {?FIELD_REPLY_SERIAL, #dbus_variant{type = uint32, value = get_serial(Call)}},
    case find_field(?FIELD_SENDER, Call) of
        undefined ->
            [ReplySerial];
        Sender ->
            [ReplySerial, {?FIELD_DESTINATION, #dbus_variant{type = string, value = Sender}}]
    end.

-doc """
Resolve a `unix_fd` value against the descriptors a message carries.

The value of an `h` on the wire is an index into the array of file descriptors
that accompany the message, not a descriptor, so a body value has to be looked up
here before it can be used. This is where an index is validated -- bodies are not
scanned for `h` values while unmarshaling, so an out-of-range one is an error
only when someone asks for it.

The descriptor belongs to the owner of the message: the library will not close
it.
""".
-spec fd(Index :: non_neg_integer(), dbus_message()) ->
    {ok, non_neg_integer()} | {error, {bad_fd_index, term()}}.
fd(Index, #dbus_message{fds = Fds}) when is_integer(Index), Index >= 0, Index < length(Fds) ->
    {ok, lists:nth(Index + 1, Fds)};
fd(Index, #dbus_message{}) ->
    {error, {bad_fd_index, Index}}.

%%%
%%% Priv
%%%

%% No clause for the types the specification does not define: `m:dbus_connection'
%% ignores such a message, so that nobody has one to ask about.
-spec type_name(dbus_message_type_code()) -> dbus_message_type().
type_name(?TYPE_INVALID) -> invalid;
type_name(?TYPE_METHOD_CALL) -> method_call;
type_name(?TYPE_METHOD_RETURN) -> method_return;
type_name(?TYPE_ERROR) -> error;
type_name(?TYPE_SIGNAL) -> signal.

%%%
%%% Tests
%%%
-ifdef(TEST).

%%% `get_args/1': a row of the table of its documentation per test. The decoded
%%% messages go through the marshaller and back, and each test looks at the body
%%% too, since the point is what the body alone does not say.

args_call(Signature, Args) ->
    dbus_method_call:build(<<"Frob">>, <<"/org/example/Object">>, {Signature, Args}, []).

received(Signature, Args) ->
    on_the_wire(args_call(Signature, Args)).

on_the_wire(Message) ->
    Bin = dbus_marshaller:marshal_message(set_serial(7, Message)),
    {ok, [Decoded], <<>>} = dbus_marshaller:unmarshal_data(Bin),
    Decoded.

%% A body of `undefined' is what the marshaller writes no field for.
args_of_no_signature_test() ->
    Call = on_the_wire((args_call([], []))#dbus_message{body = undefined}),
    ?assertEqual(undefined, find_field(?FIELD_SIGNATURE, Call)),
    ?assertEqual(undefined, get_body(Call)),
    ?assertEqual([], get_args(Call)).

%% "If omitted, it is assumed to be the empty signature": the builders of this
%% library send the empty one, and it reads the same.
args_of_an_empty_signature_test() ->
    Call = received([], []),
    ?assertEqual(<<>>, find_field(?FIELD_SIGNATURE, Call)),
    ?assertEqual(undefined, get_body(Call)),
    ?assertEqual([], get_args(Call)).

args_of_one_string_test() ->
    Call = received([string], [<<"a">>]),
    ?assertEqual(<<"a">>, get_body(Call)),
    ?assertEqual([<<"a">>], get_args(Call)).

args_of_one_struct_test() ->
    Call = received([{struct, [string, string]}], [{<<"a">>, <<"b">>}]),
    ?assertEqual({<<"a">>, <<"b">>}, get_body(Call)),
    ?assertEqual([{<<"a">>, <<"b">>}], get_args(Call)).

args_of_two_strings_test() ->
    Call = received([string, string], [<<"a">>, <<"b">>]),
    ?assertEqual({<<"a">>, <<"b">>}, get_body(Call)),
    ?assertEqual([<<"a">>, <<"b">>], get_args(Call)).

args_of_a_built_message_test_() ->
    [
        ?_assertEqual(
            [<<"a">>, <<"b">>], get_args(args_call([string, string], [<<"a">>, <<"b">>]))
        ),
        ?_assertEqual([<<"a">>], get_args(args_call([string], [<<"a">>]))),
        ?_assertEqual([], get_args(args_call([], []))),
        ?_assertEqual([], get_args(#dbus_message{body_sig = []})),
        ?_assertEqual([], get_args(#dbus_message{}))
    ].

%%% `get_typed_args/1': the same, with `get_args/1' looked at beside it, since the
%%% point is what its answer does not say.

-define(INT32(Value), #dbus_variant{type = int32, value = Value}).

typed_args_of_a_variant_test() ->
    Call = received([variant], [?INT32(5)]),
    ?assertEqual([5], get_args(Call)),
    ?assertEqual([?INT32(5)], get_typed_args(Call)).

typed_args_of_a_dict_of_variants_test() ->
    Call = received([{dict, string, variant}], [#{<<"k">> => ?INT32(5)}]),
    ?assertEqual([#{<<"k">> => 5}], get_args(Call)),
    ?assertEqual([#{<<"k">> => ?INT32(5)}], get_typed_args(Call)).

typed_args_with_no_variant_test() ->
    Call = received([string, uint32], [<<"a">>, 5]),
    ?assertEqual([<<"a">>, 5], get_args(Call)),
    ?assertEqual([<<"a">>, 5], get_typed_args(Call)),
    %% Nothing is kept for who does not need it.
    ?assertEqual(undefined, Call#dbus_message.body_bin).

typed_args_of_a_built_message_test_() ->
    [
        ?_assertEqual([?INT32(5)], get_typed_args(args_call([variant], [?INT32(5)]))),
        ?_assertEqual([5], get_typed_args(args_call([variant], [5]))),
        ?_assertEqual([], get_typed_args(args_call([], []))),
        ?_assertEqual([], get_typed_args(#dbus_message{}))
    ].

typed_args_of_no_argument_test() ->
    ?assertEqual([], get_typed_args(received([], []))).

%% The `Set' of `org.freedesktop.DBus.Properties', and what it is refused on: the
%% two calls are the same one to `get_args/1'.
typed_args_tell_the_types_of_one_value_test() ->
    Typed = fun(Type, Value) ->
        Call = received([string, string, variant], [
            <<"a.b">>, <<"P">>, #dbus_variant{type = Type, value = Value}
        ]),
        ?assertEqual([<<"a.b">>, <<"P">>, Value], get_args(Call)),
        [<<"a.b">>, <<"P">>, Variant] = get_typed_args(Call),
        Variant
    end,
    ?assertEqual(?INT32(5), Typed(int32, 5)),
    ?assertEqual(#dbus_variant{type = uint32, value = 5}, Typed(uint32, 5)),
    ?assertEqual(#dbus_variant{type = string, value = <<"/a">>}, Typed(string, <<"/a">>)),
    ?assertEqual(#dbus_variant{type = object_path, value = <<"/a">>}, Typed(object_path, <<"/a">>)).

%% One per container that can hold a variant, the variant itself first.
typed_args_at_any_depth_test_() ->
    [
        {Title, fun() ->
            Call = received([Type], [Value]),
            ?assertEqual([Bare], get_args(Call)),
            ?assertEqual([Value], get_typed_args(Call))
        end}
     || {Title, Type, Value, Bare} <- [
            {"variant", variant, #dbus_variant{type = variant, value = ?INT32(5)}, 5},
            {"array", {array, variant}, [?INT32(5), ?INT32(6)], [5, 6]},
            {"struct", {struct, [string, variant]}, {<<"a">>, ?INT32(5)}, {<<"a">>, 5}},
            {"dict", {dict, byte, {array, variant}}, #{1 => [?INT32(5)]}, #{1 => [5]}},
            {"container in a variant", variant,
                #dbus_variant{type = {dict, string, variant}, value = #{<<"k">> => ?INT32(5)}}, #{
                    <<"k">> => 5
                }}
        ]
    ].

fd_message() ->
    #dbus_message{header = #dbus_header{serial = 1}, fds = [11, 12]}.

fd_resolves_an_index_test_() ->
    Msg = fd_message(),
    [
        ?_assertEqual({ok, 11}, fd(0, Msg)),
        ?_assertEqual({ok, 12}, fd(1, Msg))
    ].

fd_out_of_range_test_() ->
    Msg = fd_message(),
    [
        ?_assertEqual({error, {bad_fd_index, 2}}, fd(2, Msg)),
        ?_assertEqual({error, {bad_fd_index, -1}}, fd(-1, Msg)),
        ?_assertEqual({error, {bad_fd_index, 0}}, fd(0, #dbus_message{}))
    ].

-endif.
