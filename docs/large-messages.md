# Large messages: a message of a few megabytes takes milliseconds, not seconds

**Feature:** [#146](https://github.com/jeanparpaillon/erlang-dbus/issues/146), part of the story [#79](https://github.com/jeanparpaillon/erlang-dbus/issues/79)
**Repositories:** erlang-dbus, and the types of the functions of a contract in ex_dbus

## 1. Goal

- The time to receive a message grows with its size, and not with the square of its size.
- An array of numbers or of bytes costs about what its bytes cost, not a function call for each
  item.
- A small message costs no more for it.

Out of scope: arrays of strings, of structs and of variants, whose cost is in proportion to their
size (17 to 90 ms for each MB); a limit on what a peer may have in flight; sending, but for the
arrays of §2.2.

The figures below were measured on 2026-12-20 with OTP 29, on 8 cores that had other work: the
orders of magnitude count, not the digits. "Before" is commit `f5e0773`, or, in §2.2, the commit
before that change.

## 2. Design

### 2.1 The bytes are left alone until the message is whole

The runtime appends to a binary in place for as long as nothing matches it. So `dbus_connection`
appends each read to `acc`, and keeps beside it how many bytes are `needed` before there is
anything to decode. Until they are there it compares two sizes, and does nothing else. If it looked
at them after each read, each read would copy all that came before it.

- The size comes from the 16 fixed bytes: `dbus_marshaller:message_size/1`, internal, made of what
  `unmarshal_header/1` uses. Whether a message is complete is decided in one place
  ([wire-format.md](wire-format.md) §3.1). Below 16 bytes, what is needed is 16.
- **The limits are checked before anything is waited for**: the 16 bytes are decoded when they come,
  so a message that announces too much is refused then.
- **Nothing is allocated from what a peer announces.**
- A message whose bytes are complete and whose descriptors are not is decoded again at the next
  read. They come with its first byte, so this does not last.

One string, received from a peer in the same VM:

| String of | Before | Now | Memory at the peak, before | Now |
|---|---|---|---|---|
| 1 MB | 51 ms | 1.4 ms | 11 MB | 1 MB |
| 4 MB | 704 ms | 5.7 ms | 35 MB | 5 MB |
| 16 MB | 10.1 s | 23 ms | 154 MB | 21 MB |
| 64 MB | not measured | 90 ms | not measured | 73 MB |

It is more than speed. `dbus_rpc:call/2` waits 5 seconds, so a reply of 16 MB timed out. And the
connection does nothing else in that time: every process that uses it waits.

A list of the reads, joined once, is a little faster, 55 ms for 64 MB where this takes 90, but holds
each byte twice when it joins them, 128 MB for 73. And a peer that writes a byte at a time makes it
hold an element for each.

**Reads are of 64 KiB**, and not of the 8 that a socket gives by default: the option
`{otp, rcvbuf}`, set once on the socket, which both `recv` and `recvmsg` follow. Alone it would not
be enough: 16 MB would take 1.5 s. Small messages do not change, in time or in the memory that 5000
of them keep. 256 KiB gives nothing more that can be told from noise.

### 2.2 An array of fixed-width items is decoded and encoded in one pass

For `boolean`, the integers, `double` and `unix_fd`, whose items have no padding between them, and
for a list of `byte` that is sent (those that are received are §2.3's):

- **Decoding** cuts the array out at its length, then reads it with one comprehension for each type
  and each endianness. A length that is not a multiple of the width is an error, and so is a boolean
  that is neither 0 nor 1.
- **Encoding** does the same from the list. The range of each item is checked by the same function
  as for one value alone.
- `Variants` and `Depth` do not matter: such an item holds nothing.

| 1 MB of | Decode, item by item | In one pass | Encode, item by item | In one pass |
|---|---|---|---|---|
| `au` | 100 ms | 8 ms | 41 ms | 13 ms |
| `an` | 226 ms | 17 ms | 157 ms | 24 ms |
| `ab` | 116 ms | 33 ms | 50 ms | 12 ms |
| `ad` | 74 ms | 52 ms | 27 ms | 13 ms |
| `ay`, from a list | | | 237 ms | 42 ms |

A `double` gains least when it is decoded: each is looked at for a NaN or an infinity, which the bit
syntax does not read. A message with an array of 4 items, or of none, takes the same time within the
noise, about 10 µs each way.

### 2.3 An `ay` decodes to a binary

A received `ay` is `<<1, 2>>` and not `[1, 2]`; an empty one is `<<>>` and not `[]`. So it is at any
depth: in a struct, in a dict, in a variant, in an `aay`. It is the usual type of a large message:
an image, a file, a secret.

- It costs nothing, whatever the size and the number of processes that receive it. A list takes 16
  bytes of memory for each byte, copied whole for each process: decoded item by item, 16 MB took
  9.5 s, and 1.3 GB at the peak.
- What is received can be sent again as it is, where its type is stated.
- dbus-fast and python-sdbus give `bytes` too. dbus-python gives an array by default, and has a
  `ByteArray` type on the side.

Two consequences, which the documentation says:

- **In a variant, bytes look like a string.** `dbus_message:get_typed_args/1` tells them apart. Sent
  again bare, they are a string, or are refused when they are not a valid one.
- **The binary keeps the bytes of its message in memory**, as a string does.
  `binary:copy/1` is for who keeps a few bytes of a large message.

Arrays of any other type are lists. A list of bytes is taken too when sending.

In ex_dbus, the type of a received `{:array, :byte}` is `binary()` in the functions of a contract.

## 3. What does not change

- Nothing on the wire. The limits are those of [conformance.md](conformance.md): 64 MiB for an
  array, 128 MiB for a message.
- The transport does not frame: the size of a message is the marshaller's to say.
- The descriptors are queued at each read, in their order.
- A connection that closes in the middle of a message drops it.

## 4. Tests

**No test compares two durations**: they fail on a busy machine. A test proves the outcome, with a
margin that the code before missed by far, or counts the work.

- EUnit, `dbus_connection`: bytes that are no message are not an error before the last one that is
  needed has come. A message cut at every position, in two and in three, is delivered the same, with
  its descriptors. A size over the limit is refused at the 16th byte.
- PropEr: `prop_dbus_connection` cuts a stream of messages anywhere, and it is delivered as it is
  when it comes whole. `prop_dbus_marshaller` has arrays of every fixed-width type, in both
  endiannesses, at every alignment, empty ones included.
- EUnit, `dbus_marshaller`: an array of 100,000 numbers is decoded and encoded in a few reductions
  for each item, which is what the VM counts work in. Item by item takes 8, on any machine.
- Common Test, `dbus_export_SUITE`, through the bus: a reply arrives within the 5 seconds of
  `dbus_rpc:call/2`, for a string of 32 MiB and 16 MiB of `ay`. The code before took nearly twice
  that at least. One of 8 MiB of `au` arrives whole. It proves nothing about time: a reply that is
  being decoded when the 5 seconds are over is delivered all the same.

To measure: in a new process each time, with nothing else running, small messages included, and
before and after in the same run. A test that fails on a large value prints it: compare sizes, or
whether they are equal.
