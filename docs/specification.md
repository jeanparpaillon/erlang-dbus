# What is covered of the D-Bus specification

This library is a **client** of D-Bus. It connects to a bus, calls methods, serves objects, and
sends and receives signals.

This page goes through the
[D-Bus specification](https://dbus.freedesktop.org/doc/dbus-specification.html), version 0.43, one
section after the other, and says what you can count on. Two parts are not here, on purpose:

- **What only a message bus implements**: listening for connections, the side of the server in
  authentication, routing messages, giving names, starting services. The program at the other end
  does it, `dbus-daemon` or `dbus-broker`.
- **`Introspectable`, `Properties`, `ObjectManager` and the introspection format.** They need a
  description of your interfaces, which this library does not have. It carries their messages as any
  other: you can call them, and answer them.

| Coverage | Means |
|---|---|
| **Covered** | What the section asks of a client is done, and tested |
| **Partly** | The same, except for what the line says |
| **Not covered** | Not done. The line says what happens, or what to do instead |
| **Out of scope** | For a bus or a server, for the author of an interface, or nothing to do |

The last column names tests, for who works on this library: `module:function`, in
[`src/`](https://github.com/jeanparpaillon/erlang-dbus/tree/master/src) for EUnit, and in
[`test/`](https://github.com/jeanparpaillon/erlang-dbus/tree/master/test) for the others. CI runs
them all, and checks that each section has its line and that each test exists.

What is neither sent nor accepted comes back as `{error, {marshal, Reason}}` from
`dbus_connection:send/2`, and closes the connection when it is a peer that sends it.

## Introduction

| Section | Coverage | Tests |
|---|---|---|
| [Introduction](https://dbus.freedesktop.org/doc/dbus-specification.html#introduction) | **Out of scope.** States nothing to implement. |  |
| [Protocol and Specification Stability](https://dbus.freedesktop.org/doc/dbus-specification.html#stability) | **Out of scope.** States nothing to implement. |  |

## Type System

| Section | Coverage | Tests |
|---|---|---|
| [Type System](https://dbus.freedesktop.org/doc/dbus-specification.html#type-system) | **Covered.** | `prop_dbus_marshaller:prop_signature_roundtrip`, `prop_dbus_marshaller:prop_value_roundtrip`, `dbus_wire_SUITE:nested_mix_is_received`, `dbus_wire_SUITE:shapes_are_sent` |
| [Basic types](https://dbus.freedesktop.org/doc/dbus-specification.html#basic-types) | **Covered.** In a `double`, a NaN and the infinities are the atoms `nan`, `infinity` and `neg_infinity`. | `dbus_marshaller:integer_range_test_`, `dbus_marshaller:special_double_test_`, `dbus_marshaller:special_double_is_written_test_`, `dbus_marshaller:invalid_string_is_refused_test_`, `dbus_marshaller:verdict_of_libdbus_test_`, `dbus_marshaller:reason_is_short_test_` |
| [Valid Object Paths](https://dbus.freedesktop.org/doc/dbus-specification.html#message-protocol-marshaling-object-path) | **Covered.** An invalid path is neither sent nor accepted. | `dbus_valid:object_path_test_`, `dbus_marshaller:invalid_string_is_refused_test_`, `dbus_marshaller:verdict_of_libdbus_test_`, `dbus_signal_SUITE:invalid_text_costs_an_error_and_not_the_connection` |
| [Valid Signatures](https://dbus.freedesktop.org/doc/dbus-specification.html#message-protocol-marshaling-signature) | **Covered.** An invalid signature is neither sent nor accepted. | `prop_dbus_marshaller:prop_signature_accepts_only_valid`, `prop_dbus_marshaller:prop_signature_encodes_only_valid`, `prop_dbus_marshaller:prop_signature_rejects_invalid`, `prop_dbus_marshaller:prop_array_nesting_depth`, `dbus_marshaller:invalid_signature_is_refused_test_` |
| [Container types](https://dbus.freedesktop.org/doc/dbus-specification.html#container-types) | **Covered.** A key given twice in a dict is accepted, and its last value is kept. | `dbus_marshaller:forbidden_type_test_`, `dbus_marshaller:array_of_dicts_test_`, `dbus_marshaller:nesting_test_`, `dbus_marshaller:verdict_of_libdbus_test_`, `prop_dbus_marshaller:prop_signature_rejects_invalid` |
| [Summary of types](https://dbus.freedesktop.org/doc/dbus-specification.html#id-1.3.8) | **Covered.** The reserved type codes are refused. | `prop_dbus_marshaller:prop_signature_rejects_invalid`, `prop_dbus_marshaller:prop_value_roundtrip` |

## Marshaling (Wire Format)

| Section | Coverage | Tests |
|---|---|---|
| [Marshaling (Wire Format)](https://dbus.freedesktop.org/doc/dbus-specification.html#message-protocol-marshaling) | **Covered.** | `dbus_marshaller:glib_message_test_`, `dbus_wire_SUITE:nested_mix_is_received`, `dbus_wire_SUITE:shapes_are_sent` |
| [Byte order and alignment](https://dbus.freedesktop.org/doc/dbus-specification.html#id-1.4.3) | **Covered.** Both byte orders are read, and little-endian is written, whatever the header of the message says: the header of one received from a big-endian peer says `$B`, and a message sent with it is in little-endian all the same. | `prop_dbus_marshaller:prop_alignment`, `prop_dbus_marshaller:prop_endian_agreement`, `prop_dbus_marshaller_wire:prop_big_endian_message`, `prop_dbus_marshaller_wire:prop_big_endian_header_is_sent_little_endian`, `dbus_marshaller:byte_order_and_version_are_those_that_are_written_test_`, `dbus_marshaller:reason_is_short_test_` |
| [Marshalling basic types](https://dbus.freedesktop.org/doc/dbus-specification.html#id-1.4.4) | **Covered.** | `prop_dbus_marshaller:prop_spec_figures`, `prop_dbus_marshaller:prop_value_roundtrip` |
| [Marshalling containers](https://dbus.freedesktop.org/doc/dbus-specification.html#id-1.4.5) | **Covered.** An array over 64 MiB, and containers nested deeper than 64, are neither sent nor accepted. | `prop_dbus_marshaller:prop_spec_figures`, `prop_dbus_marshaller:prop_array_length_excludes_padding`, `dbus_marshaller:array_length_test_`, `dbus_marshaller:length_of_an_array_test_`, `dbus_marshaller:nesting_test_`, `dbus_marshaller:verdict_of_libdbus_test_` |
| [Summary of D-Bus marshalling](https://dbus.freedesktop.org/doc/dbus-specification.html#id-1.4.6) | **Covered.** | `prop_dbus_marshaller:prop_alignment`, `prop_dbus_marshaller:prop_position_accounts_for_bytes` |

## Message Protocol

| Section | Coverage | Tests |
|---|---|---|
| [Message Protocol](https://dbus.freedesktop.org/doc/dbus-specification.html#message-protocol) | **Covered.** | `prop_dbus_marshaller_wire:prop_message_roundtrip`, `prop_dbus_marshaller_wire:prop_incremental_decode` |
| [Message Format](https://dbus.freedesktop.org/doc/dbus-specification.html#message-protocol-messages) | **Covered.** The flag `ALLOW_INTERACTIVE_AUTHORIZATION` is set by the option `allow_interactive_authorization` of `dbus_method_call:build/4`, never by default, and read by `dbus_method_call:allow_interactive_authorization/1`. A message over 128 MiB, of the type `INVALID` or with a serial of 0 is neither sent nor accepted, one of another version closes the connection and none is sent, and an unknown type is ignored. | `dbus_marshaller:byte_order_and_version_are_those_that_are_written_test_`, `dbus_marshaller:message_length_test_`, `dbus_marshaller:size_of_a_message_test_`, `dbus_marshaller:type_zero_is_not_sent_test`, `dbus_marshaller:fixed_header_that_is_not_valid_test_`, `dbus_marshaller:bad_fixed_header_test_`, `dbus_marshaller:header_padding_is_zero_test`, `dbus_message:as_received_refuses_what_is_not_sent_test_`, `dbus_method_call:flags_test_`, `dbus_method_call:readers_test_`, `dbus_export_SUITE:interactive_authorization_reaches_the_exporting_process`, `dbus_wire_SUITE:interactive_authorization_is_received`, `dbus_connection:framing_test_`, `prop_dbus_marshaller_wire:prop_message_roundtrip` |
| [Header Fields](https://dbus.freedesktop.org/doc/dbus-specification.html#message-protocol-header-fields) | **Partly.** "Implementations must not invent their own header fields" is left to you: a field with an unknown code is sent as it is given. The rest is covered: a known field of the wrong type is neither sent nor accepted, and the reserved path and interface `org.freedesktop.DBus.Local` are not sent. | `dbus_marshaller:header_that_is_not_sent_test_`, `dbus_marshaller:verdict_of_libdbus_test_`, `dbus_marshaller:unix_fds_field_is_synthesised_test`, `dbus_valid:required_fields_test_`, `dbus_valid:known_field_test_`, `dbus_valid:value_of_a_field_test_`, `dbus_valid:field_code_test_`, `dbus_signal_SUITE:invalid_message_costs_an_error_and_not_the_connection` |
| [Valid Names](https://dbus.freedesktop.org/doc/dbus-specification.html#message-protocol-names) | **Covered.** An invalid name is neither sent nor accepted. | `dbus_valid:length_of_a_name_test_`, `prop_dbus_marshaller:prop_invalid_name_refused`, `dbus_marshaller:verdict_of_libdbus_test_` |
| [Interface names](https://dbus.freedesktop.org/doc/dbus-specification.html#message-protocol-names-interface) | **Covered.** | `dbus_valid:elements_of_a_name_test_`, `dbus_valid:digit_at_the_start_of_an_element_test_`, `dbus_valid:hyphen_is_for_bus_names_test_` |
| [Bus names](https://dbus.freedesktop.org/doc/dbus-specification.html#message-protocol-names-bus) | **Covered.** | `dbus_valid:elements_of_a_name_test_`, `dbus_valid:digit_at_the_start_of_an_element_test_`, `dbus_valid:hyphen_is_for_bus_names_test_` |
| [Member names](https://dbus.freedesktop.org/doc/dbus-specification.html#message-protocol-names-member) | **Covered.** | `dbus_valid:elements_of_a_name_test_`, `dbus_valid:digit_at_the_start_of_an_element_test_` |
| [Error names](https://dbus.freedesktop.org/doc/dbus-specification.html#message-protocol-names-error) | **Covered.** | `dbus_valid:elements_of_a_name_test_`, `dbus_marshaller:verdict_of_libdbus_test_` |
| [Message Types](https://dbus.freedesktop.org/doc/dbus-specification.html#message-protocol-types) | **Covered.** | `dbus_valid:required_fields_test_` |
| [Method Calls](https://dbus.freedesktop.org/doc/dbus-specification.html#message-protocol-types-method) | **Covered.** A call flagged `NO_REPLY_EXPECTED` gets no reply, not even an error. | `dbus_export_SUITE:call_reaches_the_exporting_process`, `dbus_export_SUITE:built_return_reaches_the_caller`, `dbus_export_SUITE:built_error_reaches_the_caller`, `dbus_export_SUITE:no_reply_expected_gets_no_error`, `prop_dbus_rpc:prop_reply_expected`, `prop_dbus_rpc:prop_no_reply_expected` |
| [Mapping method calls to native APIs](https://dbus.freedesktop.org/doc/dbus-specification.html#message-protocol-types-method-apis) | **Out of scope.** A convention for those who generate code. |  |
| [Signal Emission](https://dbus.freedesktop.org/doc/dbus-specification.html#message-protocol-types-signal) | **Covered.** | `dbus_signal:broadcast_test`, `dbus_signal_SUITE:broadcast_reaches_a_matching_connection`, `dbus_signal_SUITE:foreign_listener_reads_the_signal` |
| [Errors](https://dbus.freedesktop.org/doc/dbus-specification.html#message-protocol-types-errors) | **Covered.** | `dbus_error:build_test`, `dbus_export_SUITE:foreign_caller_reads_the_error` |
| [Notation in this document](https://dbus.freedesktop.org/doc/dbus-specification.html#message-protocol-types-notation) | **Out of scope.** States nothing to implement. |  |
| [Invalid Protocol and Spec Extensions](https://dbus.freedesktop.org/doc/dbus-specification.html#message-protocol-handling-invalid) | **Covered.** An invalid message closes the connection, once the valid ones before it are delivered. The extension points are ignored, or answered as the specification asks. | `dbus_connection:framing_test_`, `prop_dbus_marshaller_wire:prop_broken_message_is_an_error`, `dbus_auth_SUITE:unknown_command_while_waiting_for_ok`, `dbus_client_SUITE:unknown_addresses_leave_the_next_one` |

## Authentication Protocol

| Section | Coverage | Tests |
|---|---|---|
| [Authentication Protocol](https://dbus.freedesktop.org/doc/dbus-specification.html#auth-protocol) | **Covered.** The side of the client. That of the server is out of scope. | `dbus_unix_fd_SUITE:unix_fd_is_negotiated`, `dbus_auth_SUITE:accepted_without_a_challenge` |
| [Protocol Overview](https://dbus.freedesktop.org/doc/dbus-specification.html#auth-protocol-overview) | **Covered.** | `dbus_sasl:round_trip_test_`, `dbus_sasl:parse_test_`, `dbus_sasl:parse_unknown_test_`, `dbus_auth_SUITE:line_too_long` |
| [Special credentials-passing nul byte](https://dbus.freedesktop.org/doc/dbus-specification.html#auth-nul-byte) | **Covered.** The byte is sent alone. On Linux, the server asks the system who the client is. | `dbus_auth_SUITE:accepted_without_a_challenge` |
| [AUTH command](https://dbus.freedesktop.org/doc/dbus-specification.html#auth-command-auth) | **Covered.** | `dbus_sasl:command_auth_test_`, `dbus_sasl:list_mechanisms_example_test_`, `dbus_auth_SUITE:accepted_without_a_challenge` |
| [CANCEL Command](https://dbus.freedesktop.org/doc/dbus-specification.html#auth-command-cancel) | **Covered.** | `dbus_sasl:cancel_example_test_`, `dbus_auth_SUITE:unexpected_answer_instead_of_rejected` |
| [DATA Command](https://dbus.freedesktop.org/doc/dbus-specification.html#auth-command-data) | **Covered.** | `dbus_sasl:command_data_test_`, `dbus_auth_SUITE:failed_mechanism_leaves_the_next_one` |
| [BEGIN Command](https://dbus.freedesktop.org/doc/dbus-specification.html#auth-command-begin) | **Covered.** | `dbus_auth_SUITE:descriptors_are_agreed_or_not` |
| [REJECTED Command](https://dbus.freedesktop.org/doc/dbus-specification.html#auth-command-rejected) | **Covered.** | `dbus_sasl:parse_rejected_extra_spaces_test_`, `dbus_auth_SUITE:refused_mechanism_leaves_the_next_one`, `dbus_auth_SUITE:every_mechanism_is_refused` |
| [OK Command](https://dbus.freedesktop.org/doc/dbus-specification.html#auth-command-ok) | **Covered.** `dbus_connection:get_guid/1` gives the GUID of the server. | `dbus_auth_SUITE:accepted_without_a_challenge` |
| [ERROR Command](https://dbus.freedesktop.org/doc/dbus-specification.html#auth-command-error) | **Covered.** | `dbus_sasl:command_error_test_`, `dbus_auth_SUITE:unknown_command_while_waiting_for_ok`, `dbus_auth_SUITE:unknown_command_while_waiting_for_data` |
| [NEGOTIATE_UNIX_FD Command](https://dbus.freedesktop.org/doc/dbus-specification.html#auth-command-negotiate-unix-fd) | **Covered.** Sent on `unix:` only. | `dbus_unix_fd_SUITE:unix_fd_is_negotiated`, `dbus_unix_fd_SUITE:unix_fd_is_not_negotiated` |
| [AGREE_UNIX_FD Command](https://dbus.freedesktop.org/doc/dbus-specification.html#auth-command-agree-unix-fd) | **Covered.** No descriptor is sent, or accepted, without it. | `dbus_auth_SUITE:descriptors_are_agreed_or_not`, `dbus_auth_SUITE:unexpected_answer_about_descriptors`, `dbus_unix_fd_SUITE:descriptors_are_refused`, `dbus_connection:framing_test_` |
| [Future Extensions](https://dbus.freedesktop.org/doc/dbus-specification.html#auth-command-future) | **Covered.** | `dbus_auth_SUITE:unknown_command_while_waiting_for_ok`, `dbus_auth_SUITE:unknown_command_while_waiting_for_data` |
| [Authentication examples](https://dbus.freedesktop.org/doc/dbus-specification.html#auth-examples) | **Covered.** | `dbus_sasl:external_example_test_`, `dbus_sasl:list_mechanisms_example_test_`, `dbus_sasl:unknown_command_example_test_`, `dbus_sasl:no_initial_response_example_test_`, `dbus_sasl:cancel_example_test_`, `dbus_sasl:negotiate_unix_fd_example_test_`, `dbus_sasl:refuse_unix_fd_example_test_` |
| [Authentication state diagrams](https://dbus.freedesktop.org/doc/dbus-specification.html#auth-states) | **Covered.** The side of the client. | `dbus_auth_SUITE:accepted_without_a_challenge` |
| [Client states](https://dbus.freedesktop.org/doc/dbus-specification.html#auth-states-client) | **Covered.** The first command is an `AUTH` without a mechanism, to ask the server for those it has. | `dbus_auth_SUITE:unknown_command_while_waiting_for_ok`, `dbus_auth_SUITE:unknown_command_while_waiting_for_data`, `dbus_auth_SUITE:failed_mechanism_leaves_the_next_one`, `dbus_auth_SUITE:unexpected_answer_instead_of_rejected`, `dbus_auth_SUITE:unexpected_answer_about_descriptors` |
| [Server states](https://dbus.freedesktop.org/doc/dbus-specification.html#auth-states-server) | **Out of scope.** Only a bus, or a server, listens. |  |
| [Authentication mechanisms](https://dbus.freedesktop.org/doc/dbus-specification.html#auth-mechanisms) | **Covered.** The three below, in the order that the server offers them. Any other is skipped. | `dbus_auth_SUITE:refused_mechanism_leaves_the_next_one`, `dbus_auth_SUITE:every_mechanism_is_refused` |
| [EXTERNAL](https://dbus.freedesktop.org/doc/dbus-specification.html#auth-mechanisms-external) | **Partly.** The identity is a Unix user ID. The security identifier of Windows is not covered. | `dbus_auth_external:uid_1000_test`, `dbus_auth_external:default_is_detected_uid_test`, `dbus_auth_external:no_identity_test_`, `dbus_sasl:external_example_test_`, `dbus_unix_fd_SUITE:unix_fd_is_negotiated` |
| [DBUS_COOKIE_SHA1](https://dbus.freedesktop.org/doc/dbus-specification.html#auth-mechanisms-sha) | **Covered.** The side of the client, which only reads the cookies. A directory that other users can read is ignored. | `dbus_auth_cookie_sha1:successful_challenge_test`, `dbus_auth_cookie_sha1:response_test`, `dbus_auth_cookie_sha1:response_is_lowercase_hex_test`, `dbus_auth_cookie_sha1:loose_keyring_dir_test`, `dbus_auth_cookie_sha1:invalid_context_test` |
| [ANONYMOUS](https://dbus.freedesktop.org/doc/dbus-specification.html#auth-mechanisms-anonymous) | **Covered.** | `dbus_auth_anonymous:initial_response_test`, `dbus_auth_anonymous:challenge_test`, `dbus_auth_SUITE:accepted_without_a_challenge` |

## Server Addresses

| Section | Coverage | Tests |
|---|---|---|
| [Server Addresses](https://dbus.freedesktop.org/doc/dbus-specification.html#addresses) | **Covered.** To connect. The `guid` of an address is read, and not compared with the connections that are open. | `dbus_address:two_addresses_test`, `dbus_address:each_byte_is_escaped_or_not_test`, `dbus_address:invalid_hex_escape_test`, `dbus_address:truncated_escape_test`, `dbus_address:unescaped_space_test`, `dbus_address:bad_address_test_`, `dbus_client_SUITE:unusable_server_leaves_the_next_address` |

## Transports

| Section | Coverage | Tests |
|---|---|---|
| [Transports](https://dbus.freedesktop.org/doc/dbus-specification.html#transports) | **Partly.** `unix:`, `tcp:` and `nonce-tcp:`, to connect. | `dbus_transport_unix:roundtrip_test`, `dbus_transport_tcp:roundtrip_test`, `dbus_transport_nonce_tcp:roundtrip_test` |
| [Unix Domain Sockets](https://dbus.freedesktop.org/doc/dbus-specification.html#transports-unix-domain-sockets) | **Covered.** To connect. | `dbus_transport_unix:roundtrip_test`, `dbus_transport_unix:abstract_roundtrip_test_`, `dbus_client_SUITE:session_bus_from_the_environment` |
| [Server Address Format](https://dbus.freedesktop.org/doc/dbus-specification.html#transports-unix-domain-sockets-addresses) | **Covered.** `path` and `abstract`. An address with `dir`, `tmpdir` or `runtime` is for a server: it is skipped, and the next one is tried. | `dbus_transport_unix:roundtrip_test`, `dbus_transport_unix:abstract_roundtrip_test_`, `dbus_transport_unix:listen_only_test_`, `dbus_transport_unix:conflicting_parameters_test`, `dbus_transport_unix:no_options_test` |
| [launchd](https://dbus.freedesktop.org/doc/dbus-specification.html#transports-launchd) | **Not covered.** An address of this kind is skipped, and the next one is tried. |  |
| [Server Address Format](https://dbus.freedesktop.org/doc/dbus-specification.html#transports-launchd-addresses) | **Not covered.** An address of this kind is skipped, and the next one is tried. |  |
| [systemd](https://dbus.freedesktop.org/doc/dbus-specification.html#transports-systemd) | **Out of scope.** Only a bus, or a server, listens. |  |
| [TCP Sockets](https://dbus.freedesktop.org/doc/dbus-specification.html#transports-tcp-sockets) | **Covered.** To connect. | `dbus_transport_tcp:roundtrip_test`, `dbus_transport_tcp:unix_fd_test`, `dbus_unix_fd_SUITE:unix_fd_is_not_negotiated` |
| [Server Address Format](https://dbus.freedesktop.org/doc/dbus-specification.html#transports-tcp-sockets-addresses) | **Covered.** To connect. | `dbus_transport_tcp:family_test_`, `dbus_transport_tcp:missing_port_test`, `dbus_transport_tcp:port_zero_test`, `dbus_transport_tcp:bind_is_ignored_test`, `dbus_transport_tcp:ipv6_only_host_test`, `dbus_transport_tcp:next_family_test`, `dbus_transport_tcp:first_address_refuses_test` |
| [Nonce-authenticated TCP Sockets](https://dbus.freedesktop.org/doc/dbus-specification.html#transports-nonce-tcp-sockets) | **Covered.** To connect. | `dbus_transport_nonce_tcp:roundtrip_test`, `dbus_transport_nonce_tcp:short_noncefile_test_`, `dbus_transport_nonce_tcp:long_noncefile_is_truncated_test` |
| [Server Address Format](https://dbus.freedesktop.org/doc/dbus-specification.html#transports-nonce-tcp-sockets-addresses) | **Covered.** To connect. | `dbus_transport_nonce_tcp:roundtrip_test`, `dbus_transport_nonce_tcp:missing_noncefile_test`, `dbus_transport_nonce_tcp:missing_port_test`, `dbus_transport_nonce_tcp:next_address_test` |
| [Executed Subprocesses on Unix](https://dbus.freedesktop.org/doc/dbus-specification.html#transports-exec) | **Not covered.** An address of this kind is skipped, and the next one is tried. |  |
| [Server Address Format](https://dbus.freedesktop.org/doc/dbus-specification.html#transports-exec-addresses) | **Not covered.** An address of this kind is skipped, and the next one is tried. |  |

## Meta Transports

| Section | Coverage | Tests |
|---|---|---|
| [Meta Transports](https://dbus.freedesktop.org/doc/dbus-specification.html#meta-transports) | **Not covered.** |  |
| [Autolaunch](https://dbus.freedesktop.org/doc/dbus-specification.html#meta-transports-autolaunch) | **Not covered.** An address of this kind is skipped, and the next one is tried. |  |
| [Server Address Format](https://dbus.freedesktop.org/doc/dbus-specification.html#meta-transports-autolaunch-addresses) | **Not covered.** An address of this kind is skipped, and the next one is tried. |  |
| [Windows implementation](https://dbus.freedesktop.org/doc/dbus-specification.html#meta-transports-autolaunch-windows-implementation) | **Not covered.** |  |

## UUIDs

| Section | Coverage | Tests |
|---|---|---|
| [UUIDs](https://dbus.freedesktop.org/doc/dbus-specification.html#uuids) | **Partly.** The machine ID is checked. The GUID of a server is given as it came. | `dbus_peer:machine_id_test_` |

## Standard Interfaces

| Section | Coverage | Tests |
|---|---|---|
| [Standard Interfaces](https://dbus.freedesktop.org/doc/dbus-specification.html#standard-interfaces) | **Partly.** `Peer` only. | `dbus_export_SUITE:peer_ping_is_answered_on_any_path` |
| [org.freedesktop.DBus.Peer](https://dbus.freedesktop.org/doc/dbus-specification.html#standard-interfaces-peer) | **Partly.** Answered by the connection, on every path. There is no machine ID on Windows. | `dbus_export_SUITE:peer_ping_is_answered_on_any_path`, `dbus_export_SUITE:peer_machine_id_is_the_one_the_bus_gives`, `dbus_export_SUITE:peer_no_reply_expected_gets_no_reply`, `dbus_export_SUITE:foreign_caller_reads_the_peer_replies` |
| [org.freedesktop.DBus.Introspectable](https://dbus.freedesktop.org/doc/dbus-specification.html#standard-interfaces-introspectable) | **Out of scope.** This library knows nothing of what an interface contains. A service can answer it itself. `dbus_connection:children/2` gives the names below its path. |  |
| [org.freedesktop.DBus.Properties](https://dbus.freedesktop.org/doc/dbus-specification.html#standard-interfaces-properties) | **Out of scope.** This library knows nothing of what an interface contains. A service can answer it itself. |  |
| [org.freedesktop.DBus.ObjectManager](https://dbus.freedesktop.org/doc/dbus-specification.html#standard-interfaces-objectmanager) | **Out of scope.** This library knows nothing of what an interface contains. A service can answer it itself. |  |

## Introspection Data Format

| Section | Coverage | Tests |
|---|---|---|
| [Introspection Data Format](https://dbus.freedesktop.org/doc/dbus-specification.html#introspection-format) | **Out of scope.** See `Introspectable` above. |  |

## Message Bus Specification

`dbus_bus` has a function for the methods that most clients need: `Hello`, which it calls when it
starts, `RequestName`, `ReleaseName`, `AddMatch` and `RemoveMatch`. The bus is a service like any
other, so the rest of its methods are called with `dbus_rpc`:

```erlang
{ok, _Sup} = dbus:start_link(session),
Conn = dbus:get_conn(session),
ListNames = dbus_method_call:build(<<"ListNames">>, <<"/org/freedesktop/DBus">>, [], [
    {destination, <<"org.freedesktop.DBus">>},
    {interface, <<"org.freedesktop.DBus">>}
]),
{ok, Names} = dbus_rpc:call(Conn, ListNames).
```

Those are *not covered* below: nothing here is made for them, and they work as any call does.

| Section | Coverage | Tests |
|---|---|---|
| [Message Bus Specification](https://dbus.freedesktop.org/doc/dbus-specification.html#message-bus) | **Partly.** The side of the client. | `dbus_bus_SUITE:unique_name_is_the_owner_the_bus_gives` |
| [Message Bus Overview](https://dbus.freedesktop.org/doc/dbus-specification.html#message-bus-overview) | **Covered.** The side of the client. | `dbus_bus_SUITE:released_name_goes_to_the_one_that_waits`, `dbus_signal_SUITE:broadcast_reaches_a_matching_connection`, `dbus_signal_SUITE:unicast_reaches_its_destination_alone` |
| [Message Bus Names](https://dbus.freedesktop.org/doc/dbus-specification.html#message-bus-names) | **Covered.** `dbus_bus:unique_name/1` gives the unique name. The bus refuses a name that is not valid. | `dbus_bus_SUITE:unique_name_is_the_owner_the_bus_gives`, `dbus_bus_SUITE:bus_refuses_an_invalid_name` |
| [Message Bus Message Routing](https://dbus.freedesktop.org/doc/dbus-specification.html#message-bus-routing) | **Out of scope.** It is the bus that does it. A signal that you send is for every connection that has a rule for it, or for one. |  |
| [Eavesdropping](https://dbus.freedesktop.org/doc/dbus-specification.html#message-bus-routing-eavesdropping) | **Covered.** A connection started with `{monitor, true}` answers no method call, and gives each to its subscribers: see `m:dbus_connection`. Any other answers the calls that it receives, and is not to have a rule with `eavesdrop` that matches method calls. | `dbus_monitor_SUITE:caller_gets_one_reply_from_the_one_it_called`, `dbus_connection:monitor_test_` |
| [Match Rules](https://dbus.freedesktop.org/doc/dbus-specification.html#message-bus-routing-match-rules) | **Covered.** Every key. See `m:dbus_match`. | `dbus_match:spec_example_test`, `dbus_match:spec_quoting_test`, `dbus_match:every_key_test_`, `dbus_match:bad_key_test_`, `dbus_match:path_and_path_namespace_test`, `dbus_bus_SUITE:rule_selects_by_argument`, `dbus_bus_SUITE:quoting_survives_the_bus`, `dbus_bus_SUITE:name_owner_changes_in_a_namespace` |
| [Message Bus Starting Services (Activation)](https://dbus.freedesktop.org/doc/dbus-specification.html#message-bus-starting-services) | **Out of scope.** It is the bus that does it. A call has the option `no_auto_start`. |  |
| [Message Bus Service Scope](https://dbus.freedesktop.org/doc/dbus-specification.html#message-bus-starting-services-scope) | **Out of scope.** It is the bus that does it. |  |
| [systemd Activation](https://dbus.freedesktop.org/doc/dbus-specification.html#message-bus-starting-services-systemd) | **Out of scope.** It is the bus that does it. |  |
| [Mediating Activation with AppArmor](https://dbus.freedesktop.org/doc/dbus-specification.html#message-bus-starting-services-apparmor) | **Out of scope.** It is the bus that does it. |  |
| [Well-known Message Bus Instances](https://dbus.freedesktop.org/doc/dbus-specification.html#message-bus-types) | **Partly.** See the two below. | `dbus_client_SUITE:session_bus_from_the_environment`, `dbus_client_SUITE:system_bus_from_the_environment` |
| [Login session message bus](https://dbus.freedesktop.org/doc/dbus-specification.html#message-bus-types-login) | **Partly.** `DBUS_SESSION_BUS_ADDRESS`, then `/run/user/<uid>/bus`. When the variable is `autolaunch:`, no bus is looked for, and none is ever started. | `dbus:session_address_from_the_environment_test`, `dbus:session_fallback_test`, `dbus_client_SUITE:session_bus_from_the_environment` |
| [X Windowing System](https://dbus.freedesktop.org/doc/dbus-specification.html#message-bus-types-login-x-windows) | **Not covered.** |  |
| [Finding session services](https://dbus.freedesktop.org/doc/dbus-specification.html#id-1.13.6.3.6) | **Out of scope.** It is the bus that does it. |  |
| [System message bus](https://dbus.freedesktop.org/doc/dbus-specification.html#message-bus-types-system) | **Covered.** `DBUS_SYSTEM_BUS_ADDRESS`, then `/var/run/dbus/system_bus_socket`. | `dbus:system_address_from_the_environment_test`, `dbus:system_fallback_test`, `dbus_client_SUITE:system_bus_from_the_environment` |
| [Message Bus Interface: org.freedesktop.DBus](https://dbus.freedesktop.org/doc/dbus-specification.html#message-bus-messages) | **Partly.** Five methods have a function in `dbus_bus`. The others are called with `dbus_rpc`. | `dbus_bus_SUITE:request_name_tells_the_replies_apart`, `dbus_bus_SUITE:release_name_tells_the_replies_apart`, `dbus_bus_SUITE:removed_rule_stops_delivery` |
| [Method: org.freedesktop.DBus.Hello](https://dbus.freedesktop.org/doc/dbus-specification.html#bus-messages-hello) | **Covered.** `dbus_bus` sends it when it starts. | `dbus_bus_SUITE:unique_name_is_the_owner_the_bus_gives`, `dbus_bus_SUITE:bus_refuses_a_second_hello` |
| [Method: org.freedesktop.DBus.RequestName](https://dbus.freedesktop.org/doc/dbus-specification.html#bus-messages-request-name) | **Covered.** `dbus_bus:request_name/2` and `dbus_bus:request_name/3` | `dbus_bus:request_name_flags_test_`, `dbus_bus:request_name_reply_test_`, `dbus_bus_SUITE:request_name_tells_the_replies_apart`, `dbus_bus_SUITE:name_is_taken_from_an_owner_that_allows_it`, `dbus_bus_SUITE:name_is_not_taken_from_an_owner_that_does_not` |
| [Method: org.freedesktop.DBus.ReleaseName](https://dbus.freedesktop.org/doc/dbus-specification.html#bus-messages-release-name) | **Covered.** `dbus_bus:release_name/2` | `dbus_bus:release_name_reply_test_`, `dbus_bus_SUITE:release_name_tells_the_replies_apart`, `dbus_bus_SUITE:released_name_goes_to_the_one_that_waits` |
| [Method: org.freedesktop.DBus.ListQueuedOwners](https://dbus.freedesktop.org/doc/dbus-specification.html#bus-messages-list-queued-owners) | **Not covered.** No function of its own: call it with `dbus_rpc`. |  |
| [Method: org.freedesktop.DBus.ListNames](https://dbus.freedesktop.org/doc/dbus-specification.html#bus-messages-list-names) | **Not covered.** No function of its own: call it with `dbus_rpc`. |  |
| [Method: org.freedesktop.DBus.ListActivatableNames](https://dbus.freedesktop.org/doc/dbus-specification.html#bus-messages-list-activatable-names) | **Not covered.** No function of its own: call it with `dbus_rpc`. |  |
| [Method: org.freedesktop.DBus.NameHasOwner](https://dbus.freedesktop.org/doc/dbus-specification.html#bus-messages-name-exists) | **Not covered.** No function of its own: call it with `dbus_rpc`. |  |
| [Signal: org.freedesktop.DBus.NameOwnerChanged](https://dbus.freedesktop.org/doc/dbus-specification.html#bus-messages-name-owner-changed) | **Covered.** A signal like any other: it needs a match rule. | `dbus_bus_SUITE:name_owner_changes_in_a_namespace` |
| [Signal: org.freedesktop.DBus.NameLost](https://dbus.freedesktop.org/doc/dbus-specification.html#bus-messages-name-lost) | **Covered.** Received without a match rule. | `dbus_bus_SUITE:name_is_taken_from_an_owner_that_allows_it` |
| [Signal: org.freedesktop.DBus.NameAcquired](https://dbus.freedesktop.org/doc/dbus-specification.html#bus-messages-name-acquired) | **Covered.** Received without a match rule. | `dbus_bus_SUITE:released_name_goes_to_the_one_that_waits` |
| [Signal: org.freedesktop.DBus.ActivatableServicesChanged](https://dbus.freedesktop.org/doc/dbus-specification.html#bus-messages-activatable-services-changed) | **Not covered.** Received like any other signal, with a match rule. No test has it. |  |
| [Method: org.freedesktop.DBus.StartServiceByName](https://dbus.freedesktop.org/doc/dbus-specification.html#bus-messages-start-service-by-name) | **Not covered.** No function of its own: call it with `dbus_rpc`. |  |
| [Method: org.freedesktop.DBus.UpdateActivationEnvironment](https://dbus.freedesktop.org/doc/dbus-specification.html#bus-messages-update-activation-environment) | **Not covered.** No function of its own: call it with `dbus_rpc`. |  |
| [Method: org.freedesktop.DBus.GetNameOwner](https://dbus.freedesktop.org/doc/dbus-specification.html#bus-messages-get-name-owner) | **Not covered.** No function of its own: call it with `dbus_rpc`. |  |
| [Method: org.freedesktop.DBus.GetConnectionUnixUser](https://dbus.freedesktop.org/doc/dbus-specification.html#bus-messages-get-connection-unix-user) | **Not covered.** No function of its own: call it with `dbus_rpc`. |  |
| [Method: org.freedesktop.DBus.GetConnectionUnixProcessID](https://dbus.freedesktop.org/doc/dbus-specification.html#bus-messages-get-connection-unix-process-id) | **Not covered.** No function of its own: call it with `dbus_rpc`. |  |
| [Method: org.freedesktop.DBus.GetConnectionCredentials](https://dbus.freedesktop.org/doc/dbus-specification.html#bus-messages-get-connection-credentials) | **Not covered.** No function of its own: call it with `dbus_rpc`. |  |
| [Method: org.freedesktop.DBus.GetAdtAuditSessionData](https://dbus.freedesktop.org/doc/dbus-specification.html#bus-messages-get-adt-audit-session-data) | **Not covered.** No function of its own: call it with `dbus_rpc`. |  |
| [Method: org.freedesktop.DBus.GetConnectionSELinuxSecurityContext](https://dbus.freedesktop.org/doc/dbus-specification.html#bus-messages-get-connection-selinux-security-context) | **Not covered.** No function of its own: call it with `dbus_rpc`. |  |
| [Method: org.freedesktop.DBus.AddMatch](https://dbus.freedesktop.org/doc/dbus-specification.html#bus-messages-add-match) | **Covered.** `dbus_bus:add_match/2` | `dbus_bus_SUITE:rule_selects_by_argument`, `dbus_bus_SUITE:rules_are_counted`, `dbus_bus_SUITE:bus_refuses_an_invalid_rule` |
| [Method: org.freedesktop.DBus.RemoveMatch](https://dbus.freedesktop.org/doc/dbus-specification.html#bus-messages-remove-match) | **Covered.** `dbus_bus:remove_match/2` | `dbus_bus_SUITE:removed_rule_stops_delivery`, `dbus_bus_SUITE:removing_an_unknown_rule_is_an_error` |
| [Method: org.freedesktop.DBus.GetId](https://dbus.freedesktop.org/doc/dbus-specification.html#bus-messages-get-id) | **Not covered.** No function of its own: call it with `dbus_rpc`. |  |
| [Property: org.freedesktop.DBus.Features](https://dbus.freedesktop.org/doc/dbus-specification.html#message-bus-properties-features) | **Not covered.** Read it with a call to `Get` of `org.freedesktop.DBus.Properties`. |  |
| [Property: org.freedesktop.DBus.Interfaces](https://dbus.freedesktop.org/doc/dbus-specification.html#message-bus-properties-interfaces) | **Not covered.** Read it with a call to `Get` of `org.freedesktop.DBus.Properties`. |  |
| [Message Bus Introspection](https://dbus.freedesktop.org/doc/dbus-specification.html#id-1.13.8) | **Out of scope.** It is the bus that does it. |  |
| [Message Bus as a Peer](https://dbus.freedesktop.org/doc/dbus-specification.html#id-1.13.9) | **Out of scope.** It is the bus that does it. |  |
| [Message Bus Properties](https://dbus.freedesktop.org/doc/dbus-specification.html#message-bus-properties) | **Out of scope.** It is the bus that does it. |  |
| [Monitoring Interface: org.freedesktop.DBus.Monitoring](https://dbus.freedesktop.org/doc/dbus-specification.html#message-bus-monitoring-interface) | **Covered.** No function of its own. | `dbus_monitor_SUITE:monitor_is_still_there_after_the_calls_it_saw` |
| [Method: org.freedesktop.DBus.Monitoring.BecomeMonitor](https://dbus.freedesktop.org/doc/dbus-specification.html#bus-messages-become-monitor) | **Covered.** Call it with `dbus_rpc`, on a connection started with `{monitor, true}`: a monitor must not send anything, and the bus closes one that answers a method call. Each message comes to the processes that subscribed. Send nothing afterwards. | `dbus_monitor_SUITE:monitor_is_still_there_after_the_calls_it_saw`, `dbus_monitor_SUITE:nothing_is_exported_on_a_monitor` |
| [Debug Statistics Interface: org.freedesktop.DBus.Debug.Stats](https://dbus.freedesktop.org/doc/dbus-specification.html#message-bus-debug-stats-interface) | **Not covered.** |  |
| [Method: org.freedesktop.DBus.Debug.Stats.GetStats](https://dbus.freedesktop.org/doc/dbus-specification.html#bus-messages-get-stats) | **Not covered.** No function of its own: call it with `dbus_rpc`. |  |
| [Method: org.freedesktop.DBus.Debug.Stats.GetConnectionStats](https://dbus.freedesktop.org/doc/dbus-specification.html#bus-messages-get-connection-stats) | **Not covered.** No function of its own: call it with `dbus_rpc`. |  |
| [Method: org.freedesktop.DBus.Debug.Stats.GetAllMatchRules](https://dbus.freedesktop.org/doc/dbus-specification.html#bus-messages-get-all-match-rules) | **Not covered.** No function of its own: call it with `dbus_rpc`. |  |
| [Verbose Interface: org.freedesktop.DBus.Verbose](https://dbus.freedesktop.org/doc/dbus-specification.html#message-bus-verbose-interface) | **Not covered.** |  |
| [Method: org.freedesktop.DBus.Verbose.EnableVerbose](https://dbus.freedesktop.org/doc/dbus-specification.html#bus-messages-enable-verbose) | **Not covered.** No function of its own: call it with `dbus_rpc`. |  |
| [Method: org.freedesktop.DBus.Verbose.DisableVerbose](https://dbus.freedesktop.org/doc/dbus-specification.html#bus-messages-disable-verbose) | **Not covered.** No function of its own: call it with `dbus_rpc`. |  |

## Glossary

| Section | Coverage | Tests |
|---|---|---|
| [Glossary](https://dbus.freedesktop.org/doc/dbus-specification.html#id-1.14) | **Out of scope.** States nothing to implement. |  |
