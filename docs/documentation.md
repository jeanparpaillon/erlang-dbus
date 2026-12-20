# Documentation: a developer learns the library from HexDocs alone

**Feature:** [#85](https://github.com/jeanparpaillon/erlang-dbus/issues/85),
part of the story [#79](https://github.com/jeanparpaillon/erlang-dbus/issues/79)
**Repository:** erlang-dbus only
**State:** in place since tasks 14.1 to 14.5,
[#132](https://github.com/jeanparpaillon/erlang-dbus/issues/132) to [#136](https://github.com/jeanparpaillon/erlang-dbus/issues/136)

This is the design of what HexDocs shows of this library, of the guide, and of what keeps both
true.

## 1. Goal

- An Erlang developer who knows D-Bus a little writes a client and a service from the published
  pages, without opening the source.
- What they read is the public API, and all of it. What is internal is not on their way.
- CI fails when a public function has no documentation, when a page refers to something that does
  not exist, and when the code of the guide is not code that runs.

Out of scope: the page on what is covered of the specification, whose design is
[conformance.md](conformance.md); the promise of 1.0.0, which is
[#86](https://github.com/jeanparpaillon/erlang-dbus/issues/86)'s. So was the page on upgrading from 0.8, which
is kept true as the guide is (§2.4).

## 2. Design

### 2.1 Only the public API is on HexDocs

`filter_modules`, in the `ex_doc` options of `rebar.config`, keeps the 13 modules of
[the public API](public-api.md). `groups_for_modules` puts them in the order of the guide:

| Group | Modules |
|---|---|
| Connecting | `dbus`, `dbus_connection`, `dbus_bus`, `dbus_match`, `dbus_address` |
| Calling and serving | `dbus_rpc`, `dbus_proxy` |
| Messages | `dbus_message`, `dbus_method_call`, `dbus_method_return`, `dbus_error`, `dbus_signal` |
| File descriptors | `dbus_fd` |

**The internal modules keep their `-moduledoc`**, for who works on them. Not taken: `-moduledoc
false`, which would throw that text away or turn it into comments. With the filter, ex_doc warns of
a reference to a module that is filtered out, so a public page does not send its reader to nothing.

**An internal function of a public module has `-doc false`**: the callbacks of the behaviours, and
those that the public API names as internal, such as `dbus_connection:abandon/2`.

### 2.2 Each public function, type and callback has a documentation

It says what the function is for, what it returns, its errors, and what it does not do when that
is easy to get wrong. The documentation of a module says when to use it, and what to use instead.

The types of `dbus.hrl` have theirs in that file, once, and it is shown wherever they are. **None of
them is hidden**: the compiler warns of a hidden type in the specification of an exported function,
and it would warn in the modules of the users, who include this file. The internal ones say that
they are internal.

### 2.3 The guide

Two pages, in `guides/`, that the README links to first. The first one goes in the order in which
things are needed, and the second one is to be looked up.

**`guides/guide.md`**, read from the top:

1. What this library is: a client of a bus, and not a bus. A link to what is covered of the
   specification. The four words that the rest needs: name, object, interface, member.
2. Connecting: `dbus` in a supervision tree, `get_conn/1` and `get_proxy/1`, a name for an instance.
3. Calling a method, with its three outcomes.
4. Receiving signals: the match rule, the process that receives, and why it filters too.
5. Serving an object: the export, the name, the reply, the refusals, a reply that is sent later.
6. Emitting a signal.
7. File descriptors: sending one, receiving one, who closes it.
8. When the connection is lost: what goes with it, the supervisor that starts again what used it,
   and `{reconnect, true}` with `dbus:watch/1`.
9. Where to go next: the example, the types, the API.

**`guides/types.md`**: a table of each D-Bus type with its signature, its term and its Erlang value,
sent and received; variants; a body of one argument and of several; the range of the integers; the
values of a `double` that are atoms.

One page for the guide, and not one for each subject: it is short enough to be read in one go, and
it is found with the search of one page.

### 2.4 The code of the guide is that of the example

Each block of Erlang of `guides/guide.md`, `guides/upgrading.md` and `README.md` is an excerpt of `examples/checksum`, whose suite CI runs
on a real bus. `tools/check-guide.escript` fails for a block that is not found in a source file of
the example, the indentation of the whole block aside. It needs no bus and no marker in the sources:
who changes the example is told which block to change, and at which line.

The example has the code of each section:

| Section | Where the code is |
|---|---|
| Connecting | `checksum_client_sup:init/1` |
| Calling | `checksum_client:call/4`, `running/0` and `result/2` |
| Receiving signals | `checksum_client:watch/0`, `finished_rule/0` and `handle_dbus_signal/2` |
| Serving | `checksum_service:init/2`, `handle_dbus_method_call/2`, `route/5`, `result/2`, `job/5` and `ended/3` |
| Emitting | `checksum_service:announce/3` |
| File descriptors | `checksum_client:submit/1`, `checksum_service:checksum/3` and `submit/3` |
| A lost connection | `checksum_client:start_link/0`, and the same supervisor |

The code of 0.8 that `guides/upgrading.md` shows is in blocks of `erl`, and not of `erlang`: no example
has it, and the script does not look at them. Its functions are named without their arity: ex_doc would take
`dbus_proxy:interface/2` for a function of now, and warn that there is none.

`{reconnect, true}` is not in the example, which shows the default. The guide explains it without
code of its own, and links to `dbus:watch/1`.

The examples of `guides/types.md` are terms, and not functions. EUnit tests of `dbus_marshaller`,
`types_page_*`, read the tables of the page: each value is sent and received, and is what the page
says. Its few blocks of code are not checked.

Not taken: a second example, smaller, for the guide alone.
Its sections would be simpler to read, but it would be one more application to keep.

### 2.5 The README is the short way in

What it is and is not, the installation, one connection and one call, the links to the guide, to the
types and to the example, and the part on coding agents. It does not teach signals, serving an object
or file descriptors: the guide does, and the documentation of the modules has the details. One place
for each thing, so that two do not come to differ.

Its links to the pages are relative, `guides/guide.md`: they work on GitHub, and ex_doc writes them
for HexDocs. An absolute link to HexDocs would lead to the pages of another version.

### 2.6 What is published, and what is not

| Page | On HexDocs |
|---|---|
| `README.md`, `guides/guide.md`, `guides/types.md`, `guides/upgrading.md` | yes |
| `docs/public-api.md` | yes: it is what a user can count on |
| `docs/specification.md` | yes: it is what is covered, section by section |
| `ChangeLog`, `usage-rules.md`, `LICENSE` | yes |
| The other documents of `docs/` | no |

The design documents say why the library is as it is, to who changes it. They cite issues and lines
of code, and some describe what was not taken. On HexDocs they would be beside the guide, and be
read as if they were it. They stay in the repository.

### 2.7 What CI checks

`make docs-check`, on one release of OTP:

1. **`rebar3 ex_doc` gives no warning**, of any page or module. It exits with 0 whatever it warns
   of, so `tools/check-docs.sh` reads what it prints. The script also fails when a page is
   missing, or when the modules that have one are not those of `docs/public-api.md`.
2. **`tools/check-api.escript`** reads the documentation in the `.beam` files. For the modules of
   `docs/public-api.md`, the functions that are not hidden are those of its column *Public*, no more
   and no less. Each of them, each callback and each exported type has a documentation.
3. **`tools/check-guide.escript`**, of §2.4.
4. **`tools/check-links.escript`**: each relative link of a document that git tracks leads to a file,
   and so does each link to this repository on GitHub, on `master`. Anchors are not looked at. Links to other sites are not followed:
   CI would fail for a site that is down.
