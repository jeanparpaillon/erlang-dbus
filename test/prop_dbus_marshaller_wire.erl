-module(prop_dbus_marshaller_wire).
-moduledoc """
Wire-level laws for `dbus_marshaller'.

Where `prop_dbus_marshaller' states how a value encodes, this module states how
a byte stream off a socket behaves:

1. a marshalled message decodes back to itself;
2. decoding is incremental -- splitting the stream anywhere and feeding it in
   two goes yields the same messages, in the same order, as one pass. A
   truncated message is `more', never an error, and never silently dropped;
3. decoding arbitrary and corrupted input terminates and returns one of the
   three documented answers, rather than raising. `unmarshal_data/1' is fed
   straight off the socket and the lengths it trusts are written by the peer;
4. a message whose bytes are all here is never `more', however damaged. The
   connection answers `more' by waiting for the next `recv', so a `more' that no
   further byte can settle freezes it, without an error to show for it;
5. a marshalled header is a multiple of 8 bytes long, so the body begins on an
   8-byte boundary;
6. a message in big-endian, header included, decodes to what the same one in
   little-endian does. `dbus_marshaller' only writes the latter: the bytes are
   those of `dbus_marshaller_gen:encoded_message/2';
7. a message that breaks one rule of the specification is an error, in either byte
   order, and the valid ones before it are decoded all the same;
8. an array whose last item ends after the length that it gives is an error that says by
   how many bytes, wherever the array is in the body;
9. a message sent with the header of one that came in big-endian is written in
   little-endian, and says so: it is the bytes of the same message with a header of its own.

Law 5 is the one thing here that law 1 does not already imply: `marshal_header/1'
and `unmarshal_header/1' agree with each other about the padding that ends the
header, and a round trip is satisfied by any amount of it they agree on.
""".

-include_lib("proper/include/proper.hrl").
-include_lib("dbus/include/dbus.hrl").

-export([
    prop_message_roundtrip/0,
    prop_incremental_decode/0,
    prop_never_crashes/0,
    prop_complete_is_never_more/0,
    prop_header_is_multiple_of_8/0,
    prop_big_endian_message/0,
    prop_broken_message_is_an_error/0,
    prop_overrun_array_is_an_error/0,
    prop_big_endian_header_is_sent_little_endian/0
]).

%%%
%%% 1. Messages
%%%

prop_message_roundtrip() ->
    ?FORALL(
        {Msg, Decoded},
        dbus_marshaller_gen:message(),
        begin
            Bin = dbus_marshaller:marshal_message(Msg),
            dbus_marshaller:unmarshal_data(Bin) =:= {ok, [Decoded], <<>>}
        end
    ).

%%%
%%% 2. Incremental decoding
%%%

prop_incremental_decode() ->
    ?FORALL(
        Pairs,
        dbus_marshaller_gen:messages(),
        begin
            Bin = marshal_all([M || {M, _} <- Pairs]),
            Expected = [D || {_, D} <- Pairs],
            ?FORALL(
                Cut,
                integer(0, byte_size(Bin)),
                begin
                    <<Prefix:Cut/binary, Suffix/binary>> = Bin,
                    case dbus_marshaller:unmarshal_data(Prefix) of
                        more ->
                            decodes_to(<<Prefix/binary, Suffix/binary>>, Expected);
                        {ok, Head, Rest} ->
                            Tail = lists:nthtail(length(Head), Expected),
                            Head =:= lists:sublist(Expected, length(Head)) andalso
                                decodes_to(<<Rest/binary, Suffix/binary>>, Tail);
                        {error, _} ->
                            false
                    end
                end
            )
        end
    ).

decodes_to(<<>>, Expected) ->
    %% An empty buffer is `more', not an empty result.
    Expected =:= [] andalso dbus_marshaller:unmarshal_data(<<>>) =:= more;
decodes_to(Bin, Expected) ->
    dbus_marshaller:unmarshal_data(Bin) =:= {ok, Expected, <<>>}.

%%%
%%% 3. Robustness
%%%

prop_never_crashes() ->
    ?FORALL(
        Bin,
        fuzz(),
        ?TIMEOUT(
            5000,
            %% And not `catch', which gives a thrown `more' as an answer.
            try dbus_marshaller:unmarshal_data(Bin) of
                more -> true;
                {ok, Msgs, Rest} -> is_list(Msgs) andalso is_binary(Rest);
                {error, _} -> true;
                _Other -> false
            catch
                _:_ -> false
            end
        )
    ).

fuzz() ->
    union([binary(), corrupted_stream()]).

%% A valid stream, corrupted: the shapes a real peer produces when it is buggy
%% or hostile, which random binaries almost never reach past the header check.
corrupted_stream() ->
    ?LET(
        Pairs,
        dbus_marshaller_gen:messages(),
        ?LET(
            Bin,
            exactly(marshal_all([M || {M, _} <- Pairs])),
            dbus_marshaller_gen:corrupted(Bin)
        )
    ).

marshal_all(Msgs) ->
    iolist_to_binary([dbus_marshaller:marshal_message(M) || M <- Msgs]).

%%%
%%% 4. Completeness
%%%

%% The length of a message is in its first 16 bytes: the length of the body, the
%% length of the header fields, and nothing else ("Message Format"). Those are
%% left alone, so that the damaged message is as long as the original says, and
%% everything after them is fair game: the length of a string or of an array, a
%% signature, the bytes of a value.
%%
%% The queue holds as many descriptors as a message may carry. Damage can write
%% a `UNIX_FDS' field, and `more' is the right answer to a message whose
%% descriptors are in flight.
prop_complete_is_never_more() ->
    ?FORALL(
        Bin,
        ?LET(
            {Msg, _Decoded},
            dbus_marshaller_gen:message(),
            dbus_marshaller_gen:overwritten(dbus_marshaller:marshal_message(Msg), 16)
        ),
        case dbus_marshaller:unmarshal_data(Bin, lists:seq(1, ?MAX_UNIX_FDS)) of
            {ok, [_Msg], <<>>, _Fds} -> true;
            {error, _} -> true;
            _Other -> false
        end
    ).

%%%
%%% 5. Header length
%%%

%% "The length of the header must be a multiple of 8, allowing the body to begin
%% on an 8-byte boundary" -- Message Format. `marshal_message/1' appends the
%% encoded body to the header without padding between them, so what it emits
%% beyond the body is the header.
prop_header_is_multiple_of_8() ->
    ?FORALL(
        {#dbus_message{body_sig = Sig, body = Vs} = Msg, _Decoded},
        dbus_marshaller_gen:message(),
        begin
            Bin = dbus_marshaller:marshal_message(Msg),
            (byte_size(Bin) - dbus_marshaller_gen:body_size(Sig, Vs)) rem 8 =:= 0
        end
    ).

%%%
%%% 6. The other byte order
%%%

prop_big_endian_message() ->
    ?FORALL(
        {Msg, _Decoded},
        dbus_marshaller_gen:message(),
        begin
            Bin = dbus_marshaller_gen:encoded_message($B, Msg),
            dbus_marshaller:unmarshal_data(Bin) =:=
                {ok, [dbus_marshaller_gen:decoded($B, Msg)], <<>>}
        end
    ).

%%%
%%% 7. What is not accepted
%%%

%% The valid ones are returned with the bytes of the other after them, which are then an
%% error, and not `more': nothing that may follow would make them valid.
prop_broken_message_is_an_error() ->
    ?FORALL(
        {{Rule, Broken}, {Valid, Decoded}, Endian},
        {dbus_marshaller_gen:broken_message(), dbus_marshaller_gen:message(), union([$l, $B])},
        aggregate(
            with_title("rule"),
            [Rule],
            begin
                Bad = dbus_marshaller_gen:encoded_message(Endian, Broken),
                Good = dbus_marshaller:marshal_message(Valid),
                Stream = <<Good/binary, Bad/binary>>,
                dbus_marshaller:unmarshal_data(Stream) =:= {ok, [Decoded], Bad} andalso
                    is_error(dbus_marshaller:unmarshal_data(Bad))
            end
        )
    ).

is_error({error, _Reason}) -> true;
is_error(_Answer) -> false.

%%%
%%% 8. An array that is longer than it says
%%%

%% The bytes are those of a valid signal, but for one length. Its header says how long
%% the body is, so that the answer is never `more', and the items before the last one are
%% in the array: the first thing wrong is the item that ends after it.
prop_overrun_array_is_an_error() ->
    ?FORALL(
        {Bin, Bytes},
        dbus_marshaller_gen:overrun_array(),
        dbus_marshaller:unmarshal_data(Bin) =:= {error, {array_overrun, Bytes}}
    ).

%%%
%%% 9. A header that says the other byte order
%%%

%% A process that sends a message on has the header that it came with in hand, which says
%% `B' when the peer is big-endian. It gives it fields with their types, since those of a
%% received message have none, and the body. `SIGNATURE' is not one of them: the marshaller
%% writes it.
prop_big_endian_header_is_sent_little_endian() ->
    ?FORALL(
        {#dbus_message{header = Typed} = Msg, Decoded},
        dbus_marshaller_gen:message(),
        begin
            Came = dbus_marshaller_gen:encoded_message($B, Msg),
            {ok, [#dbus_message{header = #dbus_header{endian = $B} = Header}], <<>>} =
                dbus_marshaller:unmarshal_data(Came),
            On = Msg#dbus_message{
                header = Header#dbus_header{fields = Typed#dbus_header.fields}
            },
            Bin = dbus_marshaller:marshal_message(On),
            Bin =:= dbus_marshaller:marshal_message(Msg) andalso
                dbus_marshaller:unmarshal_data(Bin) =:= {ok, [Decoded], <<>>}
        end
    ).
