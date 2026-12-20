# Large messages: a message of a few megabytes takes milliseconds, not seconds

**Feature:** [#146](https://github.com/jeanparpaillon/erlang-dbus/issues/146), part of the story [#79](https://github.com/jeanparpaillon/erlang-dbus/issues/79)
**Repositories:** erlang-dbus, and ex_dbus for one task (11.15)
**State:** accepted on 2026-12-20, all of it for 1.0.0

## 1. Goal

- The time to receive a message grows with its size, and not with the square of its size.
- An array of numbers or of bytes costs about what its bytes cost, not a function call for each
  item.
- A small message costs what it costs today.

Out of scope: arrays of strings, of structs and of variants, whose cost is in proportion to their
size (17 to 90 ms for each MB); a limit on what a peer may have in flight; sending, but for the
arrays of §3.2.

## 2. What is slow today

Measured on 2026-12-20 at `f5e0773`, with OTP 29 on 8 cores that had other work: the orders of
magnitude count, not the digits. The peer is in the same VM, on a unix socket, unless said.

### 2.1 Receiving is quadratic

| One string of | Before | With §3.1 | Memory at the peak, before | With §3.1 |
|---|---|---|---|---|
| 1 MB | 51 ms | 1.4 ms | 11 MB | 1 MB |
| 4 MB | 704 ms | 5.7 ms | 35 MB | 5 MB |
| 16 MB | 10.1 s | 23 ms | 154 MB | 21 MB |
| 64 MB | not measured | 90 ms | | 73 MB |

A call that sends a string and gets it back, through `dbus-daemon`:

| String of | Before | With §3.1 |
|---|---|---|
| 1 MB | 122 ms | 15 ms |
| 4 MB | 1.7 s | 60 ms |
| 8 MB | 5.7 s | 133 ms |
| 32 MB | not measured | 392 ms |

A socket gives 8 KiB at a time. `dbus_connection` appends each read to what it has, then asks the
marshaller whether the message is complete. The runtime appends in place only to a binary that
nothing has matched since, so each read copies all that came before it.

It is more than slow. `dbus_rpc:call/2` waits 5 seconds, so a reply of 16 MB **times out** today.
And the connection does nothing else in that time: every process that uses it waits.

### 2.2 An array is decoded one item at a time

| 1 MB of | Decode, before | With §3.2 | Encode, before | With §3.2 |
|---|---|---|---|---|
| `au` | 100 ms | 8 ms | 41 ms | 13 ms |
| `an` | 226 ms | 17 ms | 157 ms | 24 ms |
| `ab` | 116 ms | 33 ms | 50 ms | 12 ms |
| `ad` | 74 ms | 52 ms | 27 ms | 13 ms |
| `ay`, from a list | 460 to 670 ms | nothing, with §3.3 | 237 ms | 42 ms |

A `double` gains least when it is decoded: each is still looked at for a NaN or an infinity, which
the bit syntax does not read. A message with an array of 4 items, or of none, takes the same time
within the noise, about 10 µs each way. A call for 32 MB of `au` through the bus went from 8.5 s to
3 s.

Once §2.1 is mended this is what is left: 16 MB of `ay` take 9.5 s to receive, and 1.3 GB of memory
at the peak. It is the usual type of a large message: an image, a file, a secret.

The checks of #123 are not the cause: the commit before them takes the same time.

### 2.3 Bytes are a list

An `ay` decodes to a list of integers, 16 bytes of memory for each byte, copied whole for each
process that receives the message. Building that list in one pass would be fast, and not small. The
same bytes are *sent* from a binary.

## 3. Design

### 3.1 The bytes are left alone until the message is whole

The runtime appends to a binary in place for as long as nothing matches it. So `dbus_connection`
goes on appending each read to `acc`, and keeps beside it how many bytes are `needed` before there
is anything to decode. Until they are there it compares two sizes, and does nothing else.

- The size comes from the 16 fixed bytes: `dbus_marshaller:message_size/1`, internal, made of what
  `unmarshal_header/1` uses. Whether a message is complete stays decided in one place
  ([wire-format.md](wire-format.md) §3.1). Below 16 bytes, what is needed is 16.
- **The limits are checked before anything is waited for**, as before: the 16 bytes are decoded when
  they come, so a message that announces too much is refused then.
- **Nothing is allocated from what a peer announces.**
- A message whose bytes are complete and whose descriptors are not is decoded again at the next
  read, as before. They come with its first byte, so this does not last.

A list of the reads, joined once, was tried too. It is a little faster, 55 ms for 64 MB where this
takes 90, but holds each byte twice when it joins them, 128 MB for 73. And a peer that writes a byte
at a time makes it hold an element for each.

**Reads of 64 KiB** instead of 8: the option `{otp, rcvbuf}`, set once on the socket, which both
`recv` and `recvmsg` follow. Alone it does not mend anything: 16 MB still take 1.5 s. Small messages
do not change, in time or in the memory that 5000 of them keep. 256 KiB gave nothing more that could
be told from noise.

### 3.2 An array of fixed-width items is decoded and encoded in one pass

For `boolean`, the integers, `double` and `unix_fd`, whose items have no padding between them, and
for a list of `byte` that is sent (those that are received are §3.3's):

- **Decoding** cuts the array out at its length, then reads it with one comprehension for each type
  and each endianness. A length that is not a
  multiple of the width is the error it is today. So is a boolean that is neither 0 nor 1.
- **Encoding** does the same from the list. The range of each item is still checked, by the same
  function as for one value alone.
- The values do not change, nor do the errors. `Variants` and `Depth` do not matter: such an item
  holds nothing.

### 3.3 An `ay` decodes to a binary

**Decided on 2026-12-20.** A received `ay` is `<<1, 2>>` and not `[1, 2]`; an empty one is `<<>>`
and not `[]`. So it is at any depth: in a struct, in a dict, in a variant, in an `aay`. It has to
come before 1.0.0, since it breaks code that reads a list.

- It costs nothing, whatever the size and the number of processes that receive it.
- What is received can be sent again as it is, where its type is stated.
- dbus-fast and python-sdbus give `bytes` too. dbus-python gives an array by default, and has a
  `ByteArray` type on the side.

Two consequences, which the documentation says:

- **In a variant, bytes look like a string.** `dbus_message:get_typed_args/1` tells them apart. Sent
  again bare, they are a string, or are refused when they are not a valid one.
- **The binary keeps the bytes of its message in memory**, as a string does already.
  `binary:copy/1` is for who keeps a few bytes of a large message.

Arrays of any other type stay lists. A list of bytes is still taken when sending.

## 4. Checked against the model

| # | Check | Answer |
|---|---|---|
| 1 | Repository and layer | **Decided:** erlang-dbus: the connection, the wire format, and the read size in the transport. The transport still does not frame. |
| 2 | Specification | **Decided:** nothing changes on the wire. The limits are those of [conformance.md](conformance.md): 64 MiB for an array, 128 MiB for a message. |
| 3 | Public API | **Decided:** none for §3.1 and §3.2. §3.3 is breaking, and is in `docs/public-api.md`. |
| 4 | Processes and delivery | **Decided:** unchanged. The connection is blocked for less time. |
| 5 | Wire | **Decided:** the order of the descriptors is unchanged: they are queued at each read, as today. |
| 6 | The chain | **Decided:** §3.3 only. In ex_dbus the type of a received `{:array, :byte}` becomes `binary()` in the functions of a contract. Nothing in its `lib/` reads the bytes as a list. |
| 7 | Failure | **Decided:** a connection that closes in the middle of a message drops it, as today. |
| 8 | Tests and docs | §5. |

## 5. Tests and checks

**No test compares two durations**: they fail on a busy machine. A test proves the outcome, with a
margin that today's code misses by far.

- EUnit, `dbus_connection`: bytes that are no message are not an error before the last one that is
  needed has come. A message cut at every position, in two and in three, is delivered the same, with its
  descriptors. A size over the limit is refused at the 16th byte.
- PropEr: a stream of messages, cut anywhere, is delivered as it is when it comes whole. The
  existing laws of the marshaller cover §3.2, given arrays of every fixed-width type, in both
  endiannesses, at every alignment, empty ones included.
- EUnit, `dbus_marshaller`: an array of 100,000 numbers is decoded and encoded in a few reductions
  for each item, which is what the VM counts work in. Item by item takes 8, on any machine.
- Common Test, through the bus: a reply arrives within the 5 seconds of `dbus_rpc:call/2`, for a
  string of 32 MiB (15.1) and 16 MiB of `ay` (15.2). Before each task, its own takes nearly twice
  that at least. One of 8 MiB of `au` arrives whole (15.3). It proves nothing about time: a reply
  that is being decoded when the 5 seconds are over is delivered all the same.
- The closing commit of each task gives its measures, before and after, small messages included.
- `make checks`, then `CI=1 dbus-run-session -- make tests PROPS_ITER=1000`, then
  `make coverage-check`.

## 6. Tasks

Workstream 15, Performance, and one task of workstream 11 in ex_dbus. All are for 1.0.0.

| Task | Outcome | Requires |
|---|---|---|
| 15.1, [#147](https://github.com/jeanparpaillon/erlang-dbus/issues/147) | The time to receive a message is in proportion to its size (§3.1) | none |
| 15.2, [#148](https://github.com/jeanparpaillon/erlang-dbus/issues/148) | Bytes are received as a binary (§3.3) | 15.1, and 6.33, which changes the same module. Before 14.3, which writes the received values down |
| 15.3, [#149](https://github.com/jeanparpaillon/erlang-dbus/issues/149) | An array of numbers is decoded and encoded in one pass (§3.2) | 15.2 |
| 11.15, [ex_dbus#55](https://github.com/jeanparpaillon/ex_dbus/issues/55) | ex_dbus: the specs and the documentation say that received bytes are a binary | 15.2 |

15.1 comes first and can start now: it is most of the gain, and changes nothing that a user sees.
