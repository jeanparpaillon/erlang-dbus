-module(dbus_message).
-moduledoc """
Reading a message: what a process gets from a connection, and what
`dbus_rpc:call_message/2` returns.

- `get_args/1` gives the arguments, always as a list. `get_typed_args/1` also says the type of
  each variant.
- `find_field/2` gives the path, the interface, the member, the sender and the other fields of the
  header.
- `fd/2` gives the file descriptor that a `unix_fd` stands for.

```erlang
handle_dbus_signal(Signal, State) ->
    case dbus_message:find_field(?FIELD_MEMBER, Signal) of
        <<"JobDone">> ->
            [JobId] = dbus_message:get_args(Signal),
            {noreply, State#{last => JobId}};
        _ ->
            {noreply, State}
    end.
```

A message is built elsewhere: with `m:dbus_method_call`, `m:dbus_method_return`, `m:dbus_error` or
`m:dbus_signal`. And `dbus_rpc:call/2` needs neither: it returns the values of the reply.

`as_received/2` gives a message that was built as its receiver would see it, for a
test without a bus. `parse_signature/1` reads a signature written as D-Bus writes it.
""".

-include("dbus.hrl").

-elvis([
    {elvis_style, export_used_types, #{ignore => [dbus_message]}}
]).

-ifdef(TEST).
-include_lib("eunit/include/eunit.hrl").
-endif.

-doc "The same as `t:dbus_method_call:method_opt/0`, which is the one to use.".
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
    get_signature/1,
    find_field/2,
    find_field/3,
    reply_fields/1,
    fd/2,
    as_received/2,
    parse_signature/1
]).

-doc """
The serial of a message. A received one has that of its sender, which is also in
`{dbus, Conn, Type, Serial, Message}`. One that was built has 0: `dbus_connection:send/2` returns
the serial that it is sent with.
""".
-spec get_serial(dbus_message()) -> dbus_serial().
get_serial(#dbus_message{header = #dbus_header{serial = Serial}}) ->
    Serial.

-doc false.
-spec set_serial(dbus_serial(), dbus_message()) -> dbus_message().
set_serial(Serial, #dbus_message{header = Header} = Message) ->
    Header2 = Header#dbus_header{serial = Serial},
    Message#dbus_message{header = Header2}.

-doc "The type of a message: a method call, one of its two replies, or a signal.".
-spec get_type(dbus_message()) -> dbus_message_type().
get_type(#dbus_message{header = #dbus_header{type = Type}}) ->
    type_name(Type).

-doc """
The body of a message. `get_args/1` is most often what is wanted: the body of a received message is
`undefined`, a bare value or a tuple, for no argument, one or several.
""".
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

A `double` is a float, or one of the atoms `nan`, `infinity` and `neg_infinity`, which
Erlang has no float for. The sign and the payload of a NaN are not kept.

An array of bytes is a binary, where any other array is a list. Like a string, it keeps the
bytes of the whole message in memory for as long as it lives: `binary:copy/1` is for a
process that keeps a small part of a large message.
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
and a `uint32` 5 are both `5`, a string, an object path and an array of bytes are all
a binary, and the signature of the message says `v`. Here each variant, at any depth, is the
`#dbus_variant{type, value}` a builder takes.

| Message | `get_args/1` | `get_typed_args/1` |
|---|---|---|
| decoded, `v` holding an `int32` | `[5]` | `[#dbus_variant{type = int32, value = 5}]` |
| decoded, `v` holding an `ay` | `[<<1>>]` | `[#dbus_variant{type = {array, byte}, value = <<1>>}]` |
| decoded, `a{sv}` | `[#{<<"k">> => 5}]` | `[#{<<"k">> => #dbus_variant{type = int32, value = 5}}]` |
| decoded, `su` | `[<<"a">>, 5]` | the same |
| built, with a builder | the list given to the builder | that list |

Given back to a builder with the same signature, the list makes the same
arguments. That of `get_args/1` may not: the type of a bare value is chosen
again. A `double` that is a NaN is `nan` in a variant, for one, and the bare atom
is sent as the string `nan`. Here it is `#dbus_variant{type = double, value = nan}`,
which is sent as it came; so it is for `infinity` and `neg_infinity`.

A body that has a variant is decoded a second time for this, at each call.
""".
-spec get_typed_args(dbus_message()) -> [term()].
get_typed_args(#dbus_message{body_bin = undefined} = Message) ->
    %% Built, or with no variant in its signature: nothing to add.
    get_args(Message);
get_typed_args(#dbus_message{header = #dbus_header{endian = Endian}, body_bin = Bin} = Message) ->
    dbus_marshaller:unmarshal_typed_args(find_field(?FIELD_SIGNATURE, Message), Bin, Endian).

-doc """
The signature of the arguments of a message, as D-Bus writes it, whatever the type
of the message. It is `<<>>` for a message without argument.

`find_field/2` does not always give it. The `SIGNATURE` header field is written when
the message is encoded, so a message that a builder made has none, and a received one
without argument may have none either.

| Message | `find_field(?FIELD_SIGNATURE, _)` | `get_signature/1` |
|---|---|---|
| received, signature `sa{sv}` | `<<"sa{sv}">>` | `<<"sa{sv}">>` |
| received, no `SIGNATURE` field | `undefined` | `<<>>` |
| built, with `[string, {dict, string, variant}]` | `undefined` | `<<"sa{sv}">>` |

The types given to a builder are written as they are. A signature that the
specification forbids is refused when the message is sent, and not here.
""".
-spec get_signature(dbus_message()) -> binary().
get_signature(#dbus_message{body_sig = undefined} = Message) ->
    find_field(?FIELD_SIGNATURE, Message, <<>>);
get_signature(#dbus_message{body_sig = Types}) ->
    iolist_to_binary(dbus_marshaller:signature_bytes(Types)).

-doc """
The value of a field of the header of a message, as `find_field/2` gives it, or `Default` if it has
none.
""".
-spec find_field(Code :: integer(), dbus_message() | dbus_header(), Default) ->
    Default.
find_field(Code, #dbus_message{header = Header}, Default) ->
    find_field(Code, Header, Default);
%% For the marshaller, which decodes the header before the body, and looks the signature up in
%% it when there is no message yet.
find_field(Code, #dbus_header{fields = Fields}, Default) ->
    proplists:get_value(Code, Fields, Default).

-doc """
The value of a field of the header of a message, or `undefined` if it has none.

The fields have macros in `dbus.hrl`:

| Field | Macro |
|---|---|
| The object that is called, or that a signal comes from | `?FIELD_PATH` |
| The interface of the method or of the signal | `?FIELD_INTERFACE` |
| The name of the method or of the signal | `?FIELD_MEMBER` |
| The name of an error | `?FIELD_ERROR_NAME` |
| The serial of the call that a reply answers | `?FIELD_REPLY_SERIAL` |
| The name of who the message is for | `?FIELD_DESTINATION` |
| The unique name of who sent it, which the bus writes | `?FIELD_SENDER` |
| The signature of the arguments | `?FIELD_SIGNATURE` |
| The number of file descriptors | `?FIELD_UNIX_FDS` |

```erlang
<<"Ping">> = dbus_message:find_field(?FIELD_MEMBER, Call).
```

That is for a message that was received. In one that a builder made and that was not sent, the value
is a `#dbus_variant{}`; `as_received/2` gives it as its receiver sees it.

`get_signature/1` gives the signature in any case. A method call may have no interface.
""".
-spec find_field(Code :: integer(), dbus_message() | dbus_header()) -> term().
find_field(Code, MessageOrHeader) ->
    find_field(Code, MessageOrHeader, undefined).

%% The header fields every reply to `Call' carries, whatever its type.
%%
%% `REPLY_SERIAL' is what makes the message a reply to this call and to no other.
%% `DESTINATION' is the `SENDER' of the call: on a bus it is what routes the reply
%% back, and the bus sets `SENDER' on everything it delivers. A call with no
%% `SENDER' came over a connection with no bus, and its reply is not addressed.
%%
%% `Call' is the message as delivered. `m:dbus_method_return' and `m:dbus_error'
%% add what is their own.
-doc false.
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

-doc """
A message as its receiver would see it, without a bus.

What a builder makes and what a process receives are the same type, but do not hold
the same things: a received variant is its bare value, a structure given as a list is
a tuple, a string is a binary. This encodes `Message` and decodes it, so that the code
that handles a message can be tested with a real one.

```erlang
Call = dbus_method_call:build(<<"Hello">>, <<"/com/example/Greeter">>, {[string], [<<"you">>]}, []),
{ok, Received} = dbus_message:as_received(Call, 1),
[<<"you">>] = dbus_message:get_args(Received).
```

`Message` comes from a builder. `Serial` is the number a connection would give it,
which a reply to it refers to.

A message that a connection would not send is `{error, {marshal, Reason}}`, with the
reason that `dbus_connection:send/2` gives.

Two things are not as after a bus. There is no `SENDER`, which the bus adds. And the
descriptors are those of `Message`, not copies: closing one closes the other.
""".
-spec as_received(dbus_message(), Serial :: pos_integer()) ->
    {ok, dbus_message()} | {error, {marshal, term()}}.
as_received(#dbus_message{fds = Fds} = Message, Serial) ->
    %% The whole `error' class, as `m:dbus_connection' does around the same call: the
    %% header fields raise what they please.
    try dbus_marshaller:marshal_message(set_serial(Serial, Message)) of
        Bin ->
            %% One message, with nothing left of the bytes nor of the descriptors. Anything
            %% else is a fault of the marshaller, which reads what it writes.
            {ok, [Received], <<>>, []} = dbus_marshaller:unmarshal_data(Bin, Fds),
            {ok, Received}
    catch
        error:Reason ->
            {error, {marshal, Reason}}
    end.

-doc """
Parse a signature, written as D-Bus writes it, into the types that the builders take.

```erlang
{ok, [string, {dict, string, variant}]} = dbus_message:parse_signature(<<"sa{sv}">>).
```

The signature may have any number of complete types, none included.
`{error, {bad_signature, Reason}}` is for one that the specification forbids ("Valid
Signatures"), with the reason `truncated` when it only lacks its end, as `a` and `(s`
do. The other reasons are for a person to read.
""".
-spec parse_signature(binary()) -> {ok, dbus_signature()} | {error, {bad_signature, term()}}.
parse_signature(Signature) when is_binary(Signature) ->
    case dbus_marshaller:unmarshal_signature(Signature) of
        {ok, Types} -> {ok, Types};
        %% There are no more bytes to wait for: all of the signature was given.
        more -> {error, {bad_signature, truncated}};
        {error, {bad_signature, _}} = Error -> Error
    end.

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
    ?assertEqual(
        #dbus_variant{type = {array, byte}, value = <<"/a">>}, Typed({array, byte}, <<"/a">>)
    ),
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

%%% `get_signature/1'.

signature_of_a_message_test_() ->
    [
        {Signature, fun() ->
            {ok, Types} = parse_signature(Signature),
            Built = args_call(Types, Args),
            ?assertEqual(Signature, get_signature(Built)),
            ?assertEqual(Signature, get_signature(on_the_wire(Built)))
        end}
     || {Signature, Args} <- [
            {<<>>, []},
            {<<"s">>, [<<"a">>]},
            {<<"(ss)">>, [{<<"a">>, <<"b">>}]},
            {<<"sa{sv}ay">>, [<<"a">>, #{}, <<>>]}
        ]
    ].

signature_of_no_field_test() ->
    Call = on_the_wire((args_call([], []))#dbus_message{body = undefined}),
    ?assertEqual(undefined, find_field(?FIELD_SIGNATURE, Call)),
    ?assertEqual(<<>>, get_signature(Call)).

%% One that is not sent is read all the same, by who says why.
signature_that_is_forbidden_test() ->
    Call = args_call([{struct, []}], [{}]),
    ?assertMatch({error, {marshal, _}}, as_received(Call, 1)),
    ?assertEqual(<<"()">>, get_signature(Call)).

%%% `as_received/2'. That it is what a bus delivers is for `dbus_signal_SUITE' to say.

as_received_has_the_serial_and_the_fields_test() ->
    Call = dbus_method_call:build(<<"Frob">>, <<"/a">>, {[], []}, [{interface, <<"a.b">>}]),
    {ok, Received} = as_received(Call, 7),
    ?assertEqual(method_call, get_type(Received)),
    ?assertEqual(7, get_serial(Received)),
    ?assertEqual(<<"/a">>, find_field(?FIELD_PATH, Received)),
    ?assertEqual(<<"a.b">>, find_field(?FIELD_INTERFACE, Received)),
    ?assertEqual([], get_args(Received)).

as_received_decodes_the_arguments_test() ->
    Args = [#dbus_variant{type = int32, value = 5}, [<<"a">>, 1], text],
    {ok, Received} = as_received(args_call([variant, {struct, [string, byte]}, string], Args), 1),
    ?assertEqual([5, {<<"a">>, 1}, <<"text">>], get_args(Received)),
    ?assertEqual([?INT32(5), {<<"a">>, 1}, <<"text">>], get_typed_args(Received)).

as_received_keeps_the_descriptors_test() ->
    Call = (args_call([unix_fd, unix_fd], [1, 0]))#dbus_message{fds = [11, 12]},
    {ok, Received} = as_received(Call, 1),
    ?assertEqual([1, 0], get_args(Received)),
    ?assertEqual({ok, 12}, fd(1, Received)),
    ?assertEqual(2, find_field(?FIELD_UNIX_FDS, Received)).

as_received_refuses_what_is_not_sent_test_() ->
    TooMany = (args_call([], []))#dbus_message{fds = lists:seq(1, ?MAX_UNIX_FDS + 1)},
    NoPath = dbus_method_call:build(<<"Frob">>, <<"nope">>, {[], []}, []),
    [
        ?_assertEqual({error, {marshal, Reason}}, as_received(Message, Serial))
     || {Reason, Message, Serial} <- [
            {{invalid_parameters, [string]}, args_call([string], [3]), 1},
            {{bad_header_field, ?FIELD_PATH}, NoPath, 1},
            {{too_many_fds, ?MAX_UNIX_FDS + 1}, TooMany, 1},
            {invalid_serial, args_call([], []), 0}
        ]
    ].

parse_signature_test_() ->
    [
        ?_assertEqual({ok, []}, parse_signature(<<>>)),
        ?_assertEqual(
            {ok, [string, {dict, string, variant}]}, parse_signature(<<"sa{sv}">>)
        ),
        [
            ?_assertEqual({error, {bad_signature, truncated}}, parse_signature(Cut))
         || Cut <- [<<"a">>, <<"(s">>, <<"a{s">>, <<"sa{sv">>]
        ],
        [
            ?_assertMatch({error, {bad_signature, _}}, parse_signature(Bad))
         || Bad <- [<<"s)">>, <<"z">>, <<"()">>, <<"a{vs}">>, binary:copy(<<"s">>, 256)]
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
