-elvis([
    {elvis_style, no_types, #{ignore => [dbus]}}
]).

-ifndef(DBUS_HRL).
-define(DBUS_HRL, true).

-define(DBUS_VERSION_MAJOR, 1).

-define(DBUS_AUTH_EXTERNAL, <<"EXTERNAL">>).
-define(DBUS_AUTH_DBUS_COOKIE_SHA1, <<"DBUS_COOKIE_SHA1">>).
-define(DBUS_AUTH_ANONYMOUS, <<"ANONYMOUS">>).

-define(TYPE_INVALID, 0).
-define(TYPE_METHOD_CALL, 1).
-define(TYPE_METHOD_RETURN, 2).
-define(TYPE_ERROR, 3).
-define(TYPE_SIGNAL, 4).

-define(FIELD_INVALID, 0).
-define(FIELD_PATH, 1).
-define(FIELD_INTERFACE, 2).
-define(FIELD_MEMBER, 3).
-define(FIELD_ERROR_NAME, 4).
-define(FIELD_REPLY_SERIAL, 5).
-define(FIELD_DESTINATION, 6).
-define(FIELD_SENDER, 7).
-define(FIELD_SIGNATURE, 8).
-define(FIELD_UNIX_FDS, 9).

%% The header flags a METHOD_CALL may carry. `ALLOW_INTERACTIVE_AUTHORIZATION'
%% is the one added after 1.0 (specification 0.30, `dbus-daemon' 1.10): a
%% caller sets it to say it can wait while the peer's policy asks the user,
%% and a peer that does not know the flag ignores it.
-define(NO_REPLY_EXPECTED, 1).
-define(NO_AUTO_START, 2).
-define(ALLOW_INTERACTIVE_AUTHORIZATION, 4).

%% The errors a peer gets for a call nothing can take. The specification
%% defines none of these names: they are the reference implementation's
%% (`dbus-protocol.h'), and what the other bindings send.
-define(DBUS_ERROR_UNKNOWN_OBJECT, <<"org.freedesktop.DBus.Error.UnknownObject">>).
-define(DBUS_ERROR_UNKNOWN_INTERFACE, <<"org.freedesktop.DBus.Error.UnknownInterface">>).
-define(DBUS_ERROR_UNKNOWN_METHOD, <<"org.freedesktop.DBus.Error.UnknownMethod">>).

%% The error with nothing more precise to say, and the one of these the
%% specification does name ("Error names").
-define(DBUS_ERROR_FAILED, <<"org.freedesktop.DBus.Error.Failed">>).

%% The answer of a service to a call without `ALLOW_INTERACTIVE_AUTHORIZATION',
%% for an operation it would allow after asking the user: the caller may call
%% again with the flag. The specification names it, under the flag ("Message
%% Format").
-define(DBUS_ERROR_INTERACTIVE_AUTHORIZATION_REQUIRED,
    <<"org.freedesktop.DBus.Error.InteractiveAuthorizationRequired">>
).

%% The number of file descriptors one message may carry. `libdbus' allows 16,
%% and `dbus-daemon' publishes the number as `max_message_unix_fds' --
%% `/usr/share/dbus-1/system.conf' carries the stock value, commented out, at
%% 16.
-define(MAX_UNIX_FDS, 16).

-doc "Internal. The byte order of a message: `$l` for little-endian, `$B` for big-endian.".
-type endianness() ::
    $l
    | $B.

%% The header of a received message may hold another one.
-doc "Internal. The number of each type of message that the specification defines.".
-type dbus_message_type_code() ::
    ?TYPE_INVALID
    | ?TYPE_METHOD_CALL
    | ?TYPE_METHOD_RETURN
    | ?TYPE_ERROR
    | ?TYPE_SIGNAL.

-doc """
The type of a message, as `dbus_message:get_type/1` gives it. A connection delivers the last
four, and `invalid` is the type of none.
""".
-type dbus_message_type() ::
    invalid
    | method_call
    | method_return
    | error
    | signal.

-doc """
Internal. A header field: its number, which is one of the `FIELD_` macros of `dbus.hrl`, and its
value. `dbus_message:find_field/2` reads one.
""".
-type dbus_header_field() :: {integer(), term()}.

-doc """
A type of D-Bus, as the builders take it.

The types that hold others are:

- `{array, Type}`: a list of values of one type, or a binary for `{array, byte}`;
- `{struct, Types}`: a tuple, with a value for each type;
- `{dict, KeyType, ValueType}`: a map. The key is of a type that holds no other;
- `variant`: a value that says its own type, with `#dbus_variant{}` when it is sent.

`dbus_message:parse_signature/1` gives the types of a signature that is written as D-Bus writes
it. `empty` is no type of D-Bus: it is that of a `#dbus_variant{}` that was given none, which is
refused when it is sent.
""".
-type dbus_type() ::
    byte
    | boolean
    | int16
    | uint16
    | int32
    | uint32
    | int64
    | uint64
    | double
    | unix_fd
    | string
    | object_path
    | signature
    | {array, dbus_type()}
    | {struct, [dbus_type()]}
    | variant
    | {dict, dbus_type(), dbus_type()}
    | empty.

-doc "Which argument a match rule looks at, from 0 for the first one up to 63.".
-type dbus_arg_index() :: non_neg_integer().
-doc """
The types of the arguments of a message: one for each argument, and `[]` for none. Two strings are
`[string, string]`, and one structure of two strings is `[{struct, [string, string]}]`.
""".
-type dbus_signature() :: [dbus_type()].

-record(dbus_variant, {
    type = empty :: dbus_type(),
    value :: term()
}).
-doc """
The value of a variant, with its type: `#dbus_variant{type = uint32, value = 5}`.

A builder takes it where the type is `variant`. A received variant is its bare value, unless it is
read with `dbus_message:get_typed_args/1`.
""".
-type dbus_variant() :: #dbus_variant{}.

-doc """
The number of a message, which a reply refers to. The connection gives it when the message is sent,
and no message that was sent has 0.
""".
-type dbus_serial() :: non_neg_integer().

-doc """
One restriction of a match rule. A message matches the rule when it fits all of them.

- `type`, `sender`, `interface`, `member`, `path` and `destination`: the message has that type, or
  that value in its header. A `sender` may be any name of who sends it, not its unique name alone;
- `path_namespace`: its path is this one, or is below it;
- `{arg, {N, Value}}`: its argument `N` is the string `Value`;
- `{arg_path, {N, Value}}`: its argument `N` is a string or an object path that is `Value`, or one
  of the two ends with `/` and the other starts with it;
- `arg0_namespace`: its first argument is this name, or starts with it and a dot;
- `eavesdrop`: with `true`, the messages that are for other connections too, if the bus allows it.
  Where the rule matches method calls or replies, the connection is one started with
  `{monitor, true}`.

`m:dbus_match` has an example, and the "Match Rules" of the specification the details.
""".
-type dbus_match_rule() ::
    {type, dbus_message_type()}
    | {sender, binary()}
    | {interface, binary()}
    | {member, binary()}
    | {path, binary()}
    | {path_namespace, binary()}
    | {destination, binary()}
    | {arg, {dbus_arg_index(), binary()}}
    | {arg_path, {dbus_arg_index(), binary()}}
    | {arg0_namespace, binary()}
    | {eavesdrop, boolean()}.

-record(dbus_header, {
    endian = $l :: endianness(),
    type = ?TYPE_INVALID :: byte(),
    flags = 0 :: integer(),
    version = ?DBUS_VERSION_MAJOR :: integer(),
    size = 0 :: integer(),
    serial = 0 :: dbus_serial(),
    fields = [] :: [dbus_header_field()]
}).
-doc "Internal. The header of a message. Its fields are read with `dbus_message:find_field/2`.".
-type dbus_header() :: #dbus_header{}.

-record(dbus_message, {
    header = #dbus_header{} :: dbus_header(),
    body_sig = undefined :: undefined | dbus_signature(),
    body = undefined :: undefined | term(),
    %% The bytes `body' was decoded from, in the byte order of the header, when
    %% its signature has a variant. Set by the marshaller and by nobody else:
    %% the type of a variant is in these bytes and not in `body', and
    %% `dbus_message:get_typed_args/1' reads it there.
    body_bin = undefined :: undefined | binary(),
    %% The file descriptors that accompany the message. A `unix_fd' value in
    %% the body is an index into this list, not a descriptor;
    %% `dbus_message:fd/2' resolves one. The `UNIX_FDS' header field is
    %% synthesised from it while marshalling, so a caller sets this and never
    %% the field.
    fds = [] :: [non_neg_integer()],
    %% Accumulator field used when building messages
    errors = #{} :: map()
}).

-doc """
A message, built or received.

`dbus_method_call:build/4`, `dbus_method_return:build/3`, `dbus_error:build/3` and
`dbus_signal:build/4` make one, and the functions of `m:dbus_message` read it. The only field of the
record to use is `fds`, the file descriptors that go with the message: a list in which the value of
a `unix_fd` is an index, from 0. The other fields are internal.
""".
-type dbus_message() :: #dbus_message{}.

-doc """
The transport of an address, as it is written there: `<<"unix">>`, `<<"tcp">>` and
`<<"nonce-tcp">>` can be connected to. `dbus_address:parse/1` looks at the syntax only, so it may be
any other name.
""".
-type scheme() :: binary().

-doc """
The key of an option of an address. One that the specification names is an atom, as `path` or
`host`. Any other is kept as it was written, a binary, the `argv1` of `unixexec` among them: what
an address holds makes no atom.
""".
-type dbus_address_option() :: atom() | binary().

-record(dbus_address, {
    scheme :: scheme(),
    guid = undefined :: binary() | undefined,
    options = [] :: [{dbus_address_option(), binary()}]
}).
-doc """
One address, as `dbus_address:parse/1` gives it and `dbus_connection:start_link/2` takes it.

`scheme` is the transport, and `options` the rest of the address, with its values unescaped. `guid`
is that of the server, or `undefined` when the address has none.
""".
-type dbus_address() :: #dbus_address{}.

-record(dbus_auth, {
    guid :: binary() | undefined,
    agree_unix_fd = false :: boolean()
}).
-doc "Internal. What the authentication of a connection gave.".
-type dbus_auth() :: #dbus_auth{}.

-endif.
