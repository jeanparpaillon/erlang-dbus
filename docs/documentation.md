# Documentation: a developer learns the library from HexDocs alone

**Feature:** [#85](https://github.com/jeanparpaillon/erlang-dbus/issues/85),
part of the story [#79](https://github.com/jeanparpaillon/erlang-dbus/issues/79)
**Repository:** erlang-dbus only
**State:** agreed; tasks 14.1 to 14.5 are
[#132](https://github.com/jeanparpaillon/erlang-dbus/issues/132) to [#136](https://github.com/jeanparpaillon/erlang-dbus/issues/136)

This is the design of what HexDocs shows of this library, of the guide, and of what keeps both
true.

## 1. Goal

- An Erlang developer who knows D-Bus a little writes a client and a service from the published
  pages, without opening the source.
- What they read is the public API, and all of it. What is internal is not on their way.
- CI fails when a public function has no documentation, when a page refers to something that does
  not exist, and when the code of the guide is not code that runs.

Out of scope: the page on what is covered of the specification, which is
[#125](https://github.com/jeanparpaillon/erlang-dbus/issues/125); the upgrade notes from 0.8 and
the promise of 1.0.0, which are [#86](https://github.com/jeanparpaillon/erlang-dbus/issues/86)'s.

## 2. What is there

Measured at `38a4af5`, with the documentation that the compiler writes in the `.beam` files and
the pages that `rebar3 ex_doc` makes.

- **Internal and public modules are on the same list.** Of the 27 modules, 13 are public
  ([the public API](public-api.md)). The pages of these show their internal functions as well:
  `handle_call/3`, `terminate/2` and the like.
- **13 public functions have no documentation**, and 5 callbacks. They are:

  | Module | Without documentation |
  |---|---|
  | `dbus_bus` | `start_link/2` |
  | `dbus_connection` | `stop/1` |
  | `dbus_message` | `find_field/2` |
  | `dbus_method_call` | `build/2`, `build/3`, `no_reply_expected/1` |
  | `dbus_method_return` | `cast/1` |
  | `dbus_proxy` | `call/2`, `call/3`, `rpc_call/2`, `rpc_call/3`, `get_conn/1`, `stop/1`; the callbacks `init/2`, `handle_call/3`, `handle_dbus_method_return/2`, `handle_dbus_error/2`, `handle_dbus_signal/2` |

  `dbus_address` has no documentation of the module. That of `dbus_bus`, of `dbus_method_call` and
  of `dbus_message` is a line that does not say when to use them.
- **The types of `dbus.hrl` are on up to nine pages each, and explained on none.** They are
  compiled in each module that includes the file.
- **Nothing says which Erlang value is which D-Bus type.** How an `a{sv}` is written, or what a
  structure decodes to, is in `dbus_marshaller`, which is internal, and in part in
  `usage-rules.md`, for coding agents. A developer cannot call a method with arguments without it.
- **No page calls a method of a remote object** but that of `dbus_rpc`. The README does not.
- **ex_doc gives four warnings**, and `rebar3 ex_doc` succeeds all the same. `make rules` looks at
  those of `usage-rules.md` only.
- **Documents out of date:** `TODO.md`, all of it; `docs/arch.md`, which names 17 modules that do
  not exist, most of them in its module list; the link of the README to `doc/README.md`. `CLAUDE.md` describes a `demo/`
  that was removed. In the README, the paragraph on a connection that has a name follows the section
  on a bus that goes away, where it makes no sense.

## 3. Design

### 3.1 Only the public API is on HexDocs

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
those that the public API names as internal. `dbus_connection:abandon/2` has it already.

### 3.2 Each public function, type and callback has a documentation

It says what the function is for, what it returns, its errors, and what it does not do when that
is easy to get wrong. The documentation of a module says when to use it, and what to use instead.

The types of `dbus.hrl` have theirs in that file, once, and it is shown wherever they are. **None of
them is hidden**: the compiler warns of a hidden type in the specification of an exported function,
and it would warn in the modules of the users, who include this file. The internal ones say that
they are internal.

### 3.3 The guide

Two pages, in `guides/`, that the README links to first.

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

### 3.4 The code of the guide is that of the example

Each block of Erlang of `guides/guide.md` is an excerpt of `examples/checksum`, whose suite CI runs
on a real bus. `tools/check-guide.escript` fails for a block that is not found in a source file of
the example, the indentation of the whole block aside. It needs no bus and no marker in the sources:
who changes the example is told which block to change.

The example has a function for each section but one:

| Section | Where the code is |
|---|---|
| Connecting | `checksum_client_sup:init/1` |
| Calling | `checksum_client:running/0`, `result/2` and `call/4` |
| Receiving signals | `checksum_client:watch/0`, `finished_rule/0` and `handle_dbus_signal/2` |
| Serving | `checksum_service:init/2`, `handle_dbus_method_call/2`, `route/5` and `ended/3` |
| Emitting | `checksum_service:announce/3` |
| File descriptors | `checksum_client:submit/1`, `checksum_service:submit/3` |
| A lost connection | `checksum_client:start_link/0`, and the same supervisor |

`{reconnect, true}` is not in the example, which shows the default. The guide explains it without
code of its own, and links to `dbus:watch/1`.

The blocks of `guides/types.md` are terms, and not functions. An EUnit test of `dbus_marshaller`
reads the table of the page: each value is sent and received, and is what the page says.

The README is checked as the guide is. Not taken: a second example, smaller, for the guide alone.
Its sections would be simpler to read, but it would be one more application to keep, and the issue
wants one.

### 3.5 The README is the short way in

What it is and is not, the installation, one connection and one call, the links to the guide, to the
types and to the example, and the part on coding agents, shorter. What it says today of signals, of
serving an object and of file descriptors goes in the guide or in the documentation of the modules:
nothing is dropped without a place to be read.

Its links to the pages are relative, `guides/guide.md`: they work on GitHub, and ex_doc writes them
for HexDocs. An absolute link to HexDocs would lead to the pages of another version.

### 3.6 What is published, and what is not

| Page | On HexDocs |
|---|---|
| `README.md`, `guides/guide.md`, `guides/types.md` | yes |
| `docs/public-api.md` | yes: it is what a user can count on |
| The page of [#125](https://github.com/jeanparpaillon/erlang-dbus/issues/125) | yes |
| `ChangeLog`, `usage-rules.md`, `LICENSE` | yes |
| The other documents of `docs/` | no |

The design documents say why the library is as it is, to who changes it. They cite issues and lines
of code, and some describe what was not taken. On HexDocs they would be beside the guide, and be
read as if they were it. They stay in the repository.

### 3.7 What CI checks

`make docs-check`, on one release of OTP, takes the place of `make rules`:

1. **`rebar3 ex_doc` gives no warning**, of any page or module. It exits with 0 whatever it warns
   of, so `tools/check-docs.sh` reads what it prints. The script also fails when a page is
   missing, or when the modules that have one are not those of `docs/public-api.md`.
2. **`tools/check-api.escript`** reads the documentation in the `.beam` files. For the modules of
   `docs/public-api.md`, the functions that are not hidden are those of its column *Public*, no more
   and no less. Each of them, each callback and each exported type has a documentation. The page was
   kept by hand until now.
3. **`tools/check-guide.escript`**, of §3.4.
4. **Each relative link of a document that git tracks leads to a file**, and each link to this
   repository on GitHub, on `master`, to a file that exists. Links to other sites are not followed:
   CI would fail for a site that is down.

### 3.8 The documents out of date

- `TODO.md` is removed. What is left of it is in the issues.
- `docs/arch.md` loses its module list. The layers are in `CLAUDE.md`, which is kept up to date.
  Its sections on the transport and on authentication stay, with the names that the modules have.
- `CLAUDE.md` loses its paragraph on the documents that describe the old tree.

## 4. Checked against the model

1. **Repository and layer.** erlang-dbus only. No page names ex_dbus.
2. **Specification.** Nothing changes. The guide uses its words.
3. **Public API.** No function is added, changed or removed. What the pages hide was internal
   already.
4. **Processes, wire, failure.** Nothing changes in `src/` but attributes, and `-doc` in `dbus.hrl`.
5. **The chain.** ex_dbus needs nothing. Reading the records of `dbus.hrl` from Elixir still works
   with `-doc` in the file: tried on a small one.
6. **Tests.** §3.4 and §3.7. `make checks` and `make tests` pass, and `make package`, whose example
   includes `dbus.hrl` as a user does: it compiles without a warning.

## 5. Tasks

A new workstream, **14 — Documentation**.

| # | Outcome | Requires |
|---|---|---|
| 14.1 ([#132](https://github.com/jeanparpaillon/erlang-dbus/issues/132)) | HexDocs shows the public modules alone, in groups, and CI fails on a warning of the documentation | — |
| 14.2 ([#133](https://github.com/jeanparpaillon/erlang-dbus/issues/133)) | Each public function, type and callback has a documentation, and CI fails for one that has none | 14.1 |
| 14.3 ([#134](https://github.com/jeanparpaillon/erlang-dbus/issues/134)) | A page says which Erlang value is which D-Bus type, and a test reads it | 14.1 |
| 14.4 ([#135](https://github.com/jeanparpaillon/erlang-dbus/issues/135)) | A guide goes from the connection to the file descriptors, with the code of the example | 14.1, 14.3 |
| 14.5 ([#136](https://github.com/jeanparpaillon/erlang-dbus/issues/136)) | The README is the short way in, and no document names a module or a file that does not exist | 14.4 |

14.2 and 14.3 can be done at the same time. [#125](https://github.com/jeanparpaillon/erlang-dbus/issues/125)
depends on none of them; the guide links to its page, or to its issue until it is there.

## 6. Decided on review

The questions this plan left open, as answered on 2026-12-20.

1. **The design documents do not go on HexDocs**, but for the public API (§3.6).
2. **The code of the guide comes from the checksum example alone** (§3.4). The price is that each
   excerpt is a piece of something larger, where a small greeter would be whole.
3. **What the README says of signals, of serving and of file descriptors moves to the guide**
   (§3.5). The README alone then no longer teaches the library.
