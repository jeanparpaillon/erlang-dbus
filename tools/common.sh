# Shared by the scripts of this directory, which source it from the root of the
# repository.

# The directory everything is tried in, removed on the way out.
tmp=$(mktemp -d)
trap 'rm -rf "${tmp:?}"' EXIT
trap 'exit 1' INT TERM

# The version of the application, as `src/dbus.app.src' says it.
dbus_vsn() {
    erl -noshell -eval '
        {ok, [{application, dbus, Keys}]} = file:consult("src/dbus.app.src"),
        io:put_chars(proplists:get_value(vsn, Keys)),
        halt().'
}

# Copies the example to `$tmp/examples/checksum', without the link to this repository
# that it takes `dbus' from: the caller says where it comes from. What git tracks is
# copied, so that nothing built here is used there.
copy_example() {
    git ls-files -z examples/checksum | tar -cf "$tmp/example.tar" --null -T -
    tar -xf "$tmp/example.tar" -C "$tmp"
    rm "$tmp/examples/checksum/_checkouts/dbus"
}
