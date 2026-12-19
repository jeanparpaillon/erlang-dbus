-module(checksum_pipe).
-moduledoc """
Two connected sockets: what is written to one is read from the other.

`org.example.Checksum` takes a file descriptor, and OTP gives no way to get the one
of an open file. It gives that of a socket. So the client passes one end of a pair,
and writes the content to the other.

It also gives the client the last word: the job does not end before the writing end
is closed.
""".

-export([open/0]).

-doc "The end to write to, and the end to read from. Both are the caller's to close.".
-spec open() -> {Writer :: socket:socket(), Reader :: socket:socket()}.
open() ->
    %% OTP has no `socketpair(2)'. The names start with a zero: they are abstract,
    %% which is Linux's, and leave no file behind.
    Name = <<0, "checksum-", (binary:encode_hex(crypto:strong_rand_bytes(16)))/binary>>,
    ReaderAddress = #{family => local, path => <<Name/binary, "-reader">>},
    WriterAddress = #{family => local, path => <<Name/binary, "-writer">>},
    {ok, Listener} = socket:open(local, stream),
    ok = socket:bind(Listener, ReaderAddress),
    ok = socket:listen(Listener),
    {ok, Writer} = socket:open(local, stream),
    ok = socket:bind(Writer, WriterAddress),
    ok = socket:connect(Writer, ReaderAddress),
    {ok, Reader} = socket:accept(Listener),
    %% Any program on the machine could connect before we did.
    {ok, WriterAddress} = socket:peername(Reader),
    ok = socket:close(Listener),
    {Writer, Reader}.
