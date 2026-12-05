# The core object model

Mermaid diagrams for `cl-wayland-core`: what lives in each package, which
runtime structures own which, how an object id is allocated, how a message
travels through the layers, and how the schema and generator relate.

The core deliberately defines **no display, client, proxy or resource type**.
Its object table maps ids to opaque objects; `wayland.client` stores proxies in
it and `wayland.server` stores resources in it (`docs/architecture.md` §3,
`docs/protocol-layer.md` §3–4). The last diagram shows that boundary.

---

## 1. Packages and the direction of dependency

```mermaid
flowchart TD
    subgraph core["cl-wayland-core"]
        ffi["wayland.ffi<br/><small>libc: sockets, sendmsg/recvmsg,<br/>memfd, signalfd, errno</small>"]
        wire["wayland.wire<br/><small>framing, argument codec,<br/>fd bookkeeping — no socket</small>"]
        io["wayland.io<br/><small>socket path, flush,<br/>pump into whole messages</small>"]
        object["wayland.object<br/><small>object table and the<br/>two id namespaces</small>"]
        reactor["wayland.reactor<br/><small>epoll loop, timers, idles,<br/>commands, signals</small>"]
        protocol["wayland.protocol<br/><small>XML → CLOS metadata,<br/>registry, define-* forms</small>"]
        codegen["wayland.codegen<br/><small>metadata → Lisp source</small>"]

        ffi --> io
        wire --> io
        ffi --> reactor
        protocol --> codegen
    end

    subgraph consumers["dispatch layers"]
        client["wayland.client"]
        server["wayland.server"]
    end

    asdf["wayland.asdf<br/><small>:wayland-protocol component</small>"]

    core --> consumers
    codegen --> asdf
```

`wayland.client` and `wayland.server` build on `wayland.wire`, `wayland.object`,
`wayland.io`, `wayland.reactor` and `wayland.protocol`; `wayland.asdf` is the
build-time component that drives `wayland.codegen`.

`epoll.lisp` is part of `wayland.reactor` (it holds the packed-event syscall
wrapper), not a separate package. `wayland.wire` and `wayland.object` are
leaves: neither opens a socket nor knows what a client is.

---

## 2. Runtime structures

```mermaid
classDiagram
    class reactor {
        +fixnum epfd
        +fixnum wake-fd
        +fixnum timer-fd
        +pointer events
        +fixnum max-events
        +hash-table sources
        +list timers
        +list idles
        +list commands
        +mutex command-lock
        +boolean dispatching-p
        +boolean stop-p
        +real armed-deadline
        +boolean closed-p
    }

    class fd-source {
        +fixnum fd
        +keyword interest
        +function on-readable
        +function on-writable
        +string name
    }

    class timer {
        +real deadline
        +real interval
        +function function
        +boolean cancelled-p
    }

    class object-table {
        +hash-table objects
        +fixnum client-next-id
        +list client-free-ids
        +fixnum server-next-id
        +list server-free-ids
    }

    class registered-object {
        <<opaque>>
        proxy or resource
    }

    class message-buffer {
        +octets octets
        +fixnum size
        +list fds
    }

    class input-buffer {
        +octets octets
        +fixnum size
        +list fds
    }

    class reader {
        +octets octets
        +fixnum position
        +fixnum end
        +vector fds
        +fixnum fd-index
    }

    reactor "1" --> "0..*" fd-source : sources (key = fd)
    reactor "1" --> "0..*" timer : timers
    reactor "1" --> "0..*" function : idles and commands
    object-table "1" o-- "0..*" registered-object : objects (key = id)
    message-buffer ..> reader : encoded by put-*, decoded by read-*
    input-buffer ..> reader : drain-input makes one per message
```

Notes:

- `reactor` owns `epfd`, `wake-fd` (eventfd) and `timer-fd` (timerfd); it does
  **not** own the descriptors of its sources — the owner closes them after
  `remove-source`.
- `fd-source` is one descriptor's registration: `interest` is `:read`,
  `:write`, `:read-write` or `:none`, and becomes the epoll mask. The timerfd
  and wakeup eventfd are sources like any other.
- `timer` is not a descriptor. Timers live on a list; the timerfd is armed for
  the nearest deadline, and `run-due-timers` compares deadlines on the
  monotonic clock.
- `message-buffer.fds` is newest-first internally but presented in send order;
  `input-buffer.fds` and `reader.fds` are in arrival order, and a message
  claims them in argument order via `reader-fds-consumed`.
- `object-table.objects` never stores id 0, so `NIL` unambiguously means "no
  such object". `client-free-ids` and `server-free-ids` stay ascending, so an
  allocation takes the lowest free id.

---

## 3. The 32-bit id space

```mermaid
flowchart LR
    subgraph space["one 32-bit id field"]
        direction LR
        null["0<br/><b>null object</b><br/>never a table key"]
        display["1<br/><b>wl_display</b><br/>on both ends, never allocated"]
        cids["2 .. 0xFEFFFFFF<br/><b>client range</b><br/>client allocates, server records"]
        sids["0xFF000000 .. 0xFFFFFFFF<br/><b>server range</b><br/>server-created objects"]
    end
    null --- display --- cids --- sids
```

Allocation is per table, and the same two-step rule applies to both ranges:

```mermaid
flowchart TD
    start([allocate-client-id<br/>or allocate-server-id]) --> free{"free list<br/>non-empty?"}
    free -- yes --> pop["pop the lowest released id"]
    free -- no --> counter["take the next counter value"]
    counter --> room{"inside the<br/>range?"}
    room -- no --> exhaust["signal ID-SPACE-EXHAUSTED"]
    room -- yes --> advance["advance the counter"]
    pop --> done([return the id])
    advance --> done
    done --> register["caller registers it<br/>with object-table-set"]

    release([release id]) --> inrange{"id in this<br/>range?"}
    inrange -- no --> ignore["ignore it<br/>and return the id"]
    inrange -- yes --> duplicate{"already on<br/>the free list?"}
    duplicate -- yes --> ignore
    duplicate -- no --> insert["merge into the free list,<br/>keeping it ascending"]
```

Destruction is not in `wayland.object`: who sends `wl_display.delete_id` and
when is the dispatch layer's business, and differs between the two directions.

---

## 4. Outbound: values to a socket

```mermaid
sequenceDiagram
    autonumber
    participant Owner as dispatch layer<br/>(outside core)
    participant Wire as wayland.wire
    participant IO as wayland.io
    participant FFI as wayland.ffi
    participant Kernel as kernel socket

    Owner->>Wire: begin-message(buffer, object-id, opcode)
    Note over Wire: writes an 8-byte header,<br/>returns the start offset
    loop each argument in wire order
        Owner->>Wire: put-int / put-string / put-object / put-array
        Owner->>Wire: put-fd
        Note over Wire: put-fd writes no octets,<br/>it only queues the descriptor
    end
    Owner->>Wire: end-message(buffer, start)
    Note over Wire: patches the size into the header<br/>(size includes header, pad4, at least 8)
    Owner->>IO: flush-buffer(socket, buffer)
    IO->>FFI: send-with-ancillary(fd, octets, fds)
    FFI->>Kernel: sendmsg with SCM_RIGHTS
    Kernel-->>IO: bytes written or EAGAIN
    IO->>Wire: trim-buffer(written, drop-fds = t)
    Note over Wire: fds travel with the octets<br/>that were accepted
```

At most 28 descriptors ride in one flush (`+max-fds-per-flush+`), matching
libwayland's 128-byte cmsg buffer.

---

## 5. Inbound: a socket to a handler

```mermaid
sequenceDiagram
    autonumber
    participant Reactor as wayland.reactor
    participant IO as wayland.io
    participant FFI as wayland.ffi
    participant Wire as wayland.wire
    participant Table as wayland.object
    participant Handler as dispatch layer<br/>(outside core)

    Reactor->>Reactor: epoll-wait returns (fd, events)
    Reactor->>Handler: on-readable(source, events)
    Handler->>IO: pump(socket, input-buffer, handler)
    IO->>FFI: receive-with-ancillary(...)
    FFI-->>IO: octets + arrival-ordered fds
    IO->>IO: append octets and fds to input-buffer

    IO->>Wire: decode-header(octets, start, end)
    Wire-->>IO: object-id, opcode, size
    alt whole message is buffered
        IO->>Wire: make-reader(body, fds)
        IO->>Handler: handler(object-id, opcode, reader)
        Handler->>Wire: read-int / read-string / read-object / read-fd
        Handler->>Table: object-table-ref(table, object-id)
        Table-->>Handler: proxy or resource (opaque to the core)
        Handler->>Wire: reader-fds-consumed
        IO->>IO: drop the claimed fds from the queue
    else only a partial tail arrived
        IO->>IO: move the tail to the front, wait for the next read
    end
```

The dispatch layer decodes arguments with the typed readers (`read-int`,
`read-object`, …) chosen by the generated code; signatures exist for debug
dumps and for validating our tables against `wayland-scanner`, not for runtime
parsing. An `fd` argument consumes no octets.

---

## 6. Schema metadata

```mermaid
classDiagram
    direction LR
    class wl-protocol {
        +string name
        +string copyright
        +list interfaces
        +string source
    }
    class wl-interface {
        +string name
        +integer version
        +list requests
        +list events
        +list enums
        +string summary
        +string description
        +wl-protocol protocol
    }
    class wl-message {
        +string name
        +integer opcode
        +keyword kind
        +list args
        +integer since
        +string summary
        +string description
        +wl-interface interface
        +symbol symbol
    }
    class wl-arg {
        +string name
        +keyword type
        +string interface
        +boolean allow-null
        +string enum
        +string summary
    }
    class wl-enum {
        +string name
        +boolean bitfield-p
        +list entries
        +string summary
        +string description
        +wl-interface interface
    }
    class wl-entry {
        +string name
        +integer value
        +integer since
        +string summary
        +string description
    }

    wl-protocol "1" --> "0..*" wl-interface : interfaces
    wl-interface "1" --> "0..*" wl-message : requests
    wl-interface "1" --> "0..*" wl-message : events
    wl-interface "1" --> "0..*" wl-enum : enums
    wl-message "1" --> "0..*" wl-arg : args
    wl-enum "1" --> "0..*" wl-entry : entries
    wl-arg ..> wl-interface : interface name (string)
```

The order of `requests`, `events` and `args` is wire order: a message's position
in its interface's request or event list **is** its opcode, and an arg's
position **is** its place in the layout. `wl-message.symbol` is the generic
function defined by `define-request`/`define-event`, and is `NIL` for metadata
parsed from XML alone.

Global registry (special variables, not slots):

| Variable | Key → value |
|---|---|
| `*interfaces*` | interface wire name (`"wl_surface"`) → `wl-interface` |
| `*interface-symbols*` | Lisp symbol name (`"WL-SURFACE"`) → `wl-interface` |
| `*protocols*` | loaded `wl-protocol` objects, most recent first |

---

## 7. Schema to generated code

```mermaid
flowchart LR
    xml["protocol XML<br/><small>protocols/wayland.xml, …</small>"] --> parse["wayland.protocol<br/>parse-xml<br/>parse-protocol-file"]
    parse --> meta["wl-protocol / wl-interface /<br/>wl-message / wl-arg /<br/>wl-enum / wl-entry"]
    meta --> registry["registry<br/>*interfaces*<br/>*interface-symbols*"]
    meta --> gen["wayland.codegen<br/>generate-protocol-text"]
    gen --> pkg["one package per protocol<br/>WAYLAND, XDG-SHELL, …"]
    pkg --> forms["define-interface<br/>define-enum<br/>define-request / define-event"]
    forms --> names["version constant<br/>enum constants<br/>opcode constants<br/>one generic function per message"]
    forms --> meta

    asdf["wayland.asdf<br/>:wayland-protocol component"] --> parse
    asdf --> gen
    asdf -.->|"writes to the ASDF<br/>output cache"| pkg

    names --> client["wayland.client<br/>calls the generic function"]
    names --> server["wayland.server<br/>specialises the generic function"]
```

Generation is a re-spelling of the metadata, never a second opinion on it. The
generated forms both define names and register metadata: `%define-interface`
fills the registry, `%define-enum` appends to `interface-enums`, and
`%define-message` installs the message at its opcode (padding the list with
`NIL` when opcodes arrive out of order).

---

## 8. Where the core stops

```mermaid
flowchart LR
    subgraph core["cl-wayland-core"]
        table["object-table<br/><small>id → opaque object</small>"]
        iface["wl-interface / wl-message<br/><small>opcode → argument layout</small>"]
        codec["message-buffer / reader<br/><small>the wire codec</small>"]
        loop["reactor<br/><small>descriptors, timers, commands</small>"]
        ids["id allocators<br/><small>ranges, free lists</small>"]
    end

    subgraph client["wayland.client"]
        cdisplay["display<br/>socket + reactor + object table"]
        proxy["proxy<br/>display, id, interface, version, hooks"]
        cdispatch["event dispatch<br/>hooks then event methods"]
    end

    subgraph server["wayland.server"]
        sdisplay["display<br/>socket + reactor + clients"]
        clientobj["client<br/>fd, credentials, input, output,<br/>object table, resources"]
        resource["resource<br/>client, id, interface, version,<br/>destroyed-p, destroy-function"]
        sdispatch["request dispatch<br/>generated generic functions"]
    end

    table --> proxy
    table --> resource
    codec --> cdisplay
    codec --> clientobj
    loop --> cdisplay
    loop --> sdisplay
    ids --> proxy
    ids --> resource
    iface --> cdispatch
    iface --> sdispatch
```

The core supplies identity (ids, table), format (codec), time (reactor) and
metadata (interface/message). The two dispatch layers supply meaning: a client
proxy and a server resource are the objects the table holds, and destruction,
`delete_id`, version gating and handler specialisation live with them.
