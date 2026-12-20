-module(dbus_method_call).
-moduledoc """
Building a message of type `METHOD_CALL`, which calls a method of an object.

`build/4` makes the message, and nothing is sent. `dbus_rpc:call/2` sends it and waits for the
reply, which is what most calls want. `dbus_connection:send/2` sends it and returns at once: the
reply then comes to the process that sent it, as a message.

```erlang
Call = dbus_method_call:build(
    <<"Print">>, <<"/com/example/Printer">>, {[string, uint32], [<<"a.pdf">>, 2]}, [
        {interface, <<"com.example.Printer">>},
        {destination, <<"com.example.Printer">>}
    ]
),
{ok, JobId} = dbus_rpc:call(dbus:get_conn(session), Call).
```

[D-Bus types and Erlang values](types.md) says how each type is written, and which value it takes.

A process that receives a call reads it with `m:dbus_message`, and answers it with
`dbus_method_return:build/3` or with `m:dbus_error`.
""".
-include("dbus.hrl").

-doc """
An option of a method call.

- `{destination, Name}`: the name of who is called, on a bus. It is not needed on a connection
  without a bus, where there is one peer only;
- `{interface, Name}`: the interface of the method. D-Bus lets it out, but some services refuse a
  call without it, and an object may have the same method in two interfaces;
- `no_reply_expected`: the reply is not wanted, and an error is not either. `dbus_rpc:call/2` does
  not wait, and returns `ok`;
- `no_auto_start`: if nobody has the name, the bus is not to start the service that would.
""".
-type method_opt() ::
    {interface, binary()}
    | {destination, binary()}
    | no_reply_expected
    | no_auto_start.

-export_type([method_opt/0]).

-export([
    build/2,
    build/3,
    build/4,
    no_reply_expected/1
]).

-doc """
Build a call without arguments and without options.

It names nobody to call, so it is for a connection without a bus. On a bus, `build/3` has the
`destination`.
""".
-spec build(
    MethodName :: binary(),
    ObjectPath :: binary()
) -> dbus_message().
build(MethodName, ObjectPath) ->
    build(MethodName, ObjectPath, [], []).

-doc """
Build a call without arguments.

**The third argument is the options**, and not the arguments of the method, which `build/4` takes.
""".
-spec build(
    MethodName :: binary(),
    ObjectPath :: binary(),
    Options :: [method_opt()]
) -> dbus_message().
build(MethodName, ObjectPath, Options) ->
    build(MethodName, ObjectPath, {[], []}, Options).

-doc """
Build a call.

`InArgs` is `{Signature, Args}`: the types of the arguments, and their values, one for each type.
One string is `{[string], [<<"text">>]}`. Without arguments, it is `[]` or `{[], []}`. A variant
says its type with `#dbus_variant{}`. See [D-Bus types and Erlang values](types.md).

An option that is not known is ignored.

Nothing is checked here. `dbus_connection:send/2`, and so `dbus_rpc:call/2`, returns
`{error, {marshal, Reason}}` for a path or a name that is not valid, and for values that do not fit
their types.

To send file descriptors, set `#dbus_message.fds` on the result: the value of a `unix_fd` is an
index in that list.
""".
-spec build(
    MethodName :: binary(),
    ObjectPath :: binary(),
    InArgs :: {dbus_signature(), term()} | [],
    Options :: [method_opt()]
) -> dbus_message().
build(MethodName, ObjectPath, [], Options) ->
    build(MethodName, ObjectPath, {[], []}, Options);
build(MethodName, ObjectPath, {Signature, InArgs}, Options) ->
    NoReplyExpected = proplists:get_value(no_reply_expected, Options, false),
    NoAutoStart = proplists:get_value(no_auto_start, Options, false),
    Interface = proplists:get_value(interface, Options, undefined),
    Destination = proplists:get_value(destination, Options, undefined),
    Fields = [
        {?FIELD_PATH, #dbus_variant{type = object_path, value = ObjectPath}},
        {?FIELD_MEMBER, #dbus_variant{type = string, value = MethodName}}
    ],
    Fields1 =
        case Destination of
            undefined ->
                Fields;
            _ ->
                [{?FIELD_DESTINATION, #dbus_variant{type = string, value = Destination}} | Fields]
        end,
    Fields2 =
        case Interface of
            undefined ->
                Fields1;
            _ ->
                [{?FIELD_INTERFACE, #dbus_variant{type = string, value = Interface}} | Fields1]
        end,
    Flags = [
        {no_reply_expected, NoReplyExpected},
        {no_auto_start, NoAutoStart}
    ],
    Header = #dbus_header{
        type = ?TYPE_METHOD_CALL,
        flags = process_flags(Flags),
        fields = Fields2
    },
    #dbus_message{header = Header, body_sig = Signature, body = InArgs}.

-doc """
Whether a call was made with `no_reply_expected`.

A process that serves an object need not ask: `dbus_connection:reply/3` sends nothing for such a
call. It is for one that would work for the reply alone.
""".
-spec no_reply_expected(dbus_message()) -> boolean().
no_reply_expected(#dbus_message{header = #dbus_header{flags = Flags}}) ->
    (Flags band ?NO_REPLY_EXPECTED) =/= 0.

%%%
%%% Priv
%%%
process_flags(Opts) ->
    process_flags(Opts, 0).

process_flags([], Acc) ->
    Acc;
process_flags([{no_reply_expected, true} | Opts], Acc) ->
    process_flags(Opts, Acc bor ?NO_REPLY_EXPECTED);
process_flags([{no_auto_start, true} | Opts], Acc) ->
    process_flags(Opts, Acc bor ?NO_AUTO_START);
process_flags([_ | Opts], Acc) ->
    process_flags(Opts, Acc).

%%%
%%% Tests
%%%
-ifdef(TEST).

-include_lib("eunit/include/eunit.hrl").

%% What a peer would decode.
on_the_wire(Message) ->
    Bin = dbus_marshaller:marshal_message(dbus_message:set_serial(9, Message)),
    {ok, [Decoded], <<>>} = dbus_marshaller:unmarshal_data(Bin),
    Decoded.

%% The third argument is the options, and not the arguments of the method.
build_without_arguments_test() ->
    Call = on_the_wire(
        build(<<"Frob">>, <<"/a">>, [{interface, <<"a.b">>}, {destination, <<"c.d">>}])
    ),
    ?assertEqual(method_call, dbus_message:get_type(Call)),
    ?assertEqual(<<"Frob">>, dbus_message:find_field(?FIELD_MEMBER, Call)),
    ?assertEqual(<<"/a">>, dbus_message:find_field(?FIELD_PATH, Call)),
    ?assertEqual(<<"a.b">>, dbus_message:find_field(?FIELD_INTERFACE, Call)),
    ?assertEqual(<<"c.d">>, dbus_message:find_field(?FIELD_DESTINATION, Call)),
    ?assertEqual([], dbus_message:get_args(Call)).

%% The numbers are those of the table of flags ("Message Format"), written out.
flags_test_() ->
    [
        ?_assertEqual(Flags, flags(on_the_wire(build(<<"M">>, <<"/a">>, Options))))
     || {Flags, Options} <- [
            {0, []},
            {1, [no_reply_expected]},
            {2, [no_auto_start]},
            {3, [no_auto_start, no_reply_expected]},
            {0, [{no_auto_start, false}]}
        ]
    ].

flags(#dbus_message{header = #dbus_header{flags = Flags}}) ->
    Flags.

-endif.
