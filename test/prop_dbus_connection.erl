-module(prop_dbus_connection).
-moduledoc """
What a connection delivers does not depend on how its bytes were cut.

A socket gives the bytes as they come: a message in many reads, or many messages in one. The
connection does not look at them at each read, but when there are enough for a message, so
what it takes for enough is under test here. `prop_dbus_marshaller_wire` has the same law for
the decoder, which is told nothing of a size.
""".

-include_lib("proper/include/proper.hrl").
-include_lib("dbus/include/dbus.hrl").

-export([prop_pieces_deliver_what_the_whole_does/0]).

%% Signals only: they go to the subscribers whatever they say, where a reply is looked for
%% among the calls, and a method call is answered.
prop_pieces_deliver_what_the_whole_does() ->
    ?FORALL(
        Pairs,
        ?LET(N, integer(1, 4), vector(N, dbus_marshaller_gen:message([?TYPE_SIGNAL]))),
        ?FORALL(
            Sizes,
            %% Around the 16 bytes that say the size of a message, and of any length.
            list(oneof([integer(1, 17), integer(1, 300)])),
            begin
                Bin = iolist_to_binary([dbus_marshaller:marshal_message(M) || {M, _} <- Pairs]),
                Delivered = deliver(pieces(Bin, Sizes), dbus_connection:negotiated_state()),
                collect(
                    {pieces, min(10, length(pieces(Bin, Sizes)))},
                    Delivered =:= [Decoded || {_, Decoded} <- Pairs]
                )
            end
        )
    ).

pieces(<<>>, _Sizes) ->
    [];
pieces(Bin, [Size | Sizes]) when Size < byte_size(Bin) ->
    <<Piece:Size/binary, Rest/binary>> = Bin,
    [Piece | pieces(Rest, Sizes)];
pieces(Bin, _Sizes) ->
    [Bin].

%% This process is the reader of the connection and its subscriber.
deliver(Pieces, State) ->
    _ = lists:foldl(
        fun(Piece, State1) ->
            {noreply, State2} = dbus_connection:handle_info({data, Piece, [], self()}, State1),
            State2
        end,
        State,
        Pieces
    ),
    delivered().

delivered() ->
    receive
        {dbus, _Conn, signal, _Serial, Message} -> [Message | delivered()]
    after 0 -> []
    end.
