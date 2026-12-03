# Configuration and control (`coppice`)

Two subjects: how the compositor is **configured** (declarative, s-expression, reloadable —
D11) and how it is **controlled at runtime** (D14). The second is where Lisp changes the
architecture of a compositor, so it comes first: **`coppice` has no IPC message layer.**

---

## 1. No message layer

Compositors grow message layers — `swaymsg`, `riverctl`, Umbriel's JSON socket, i3's IPC —
because their running state is not addressable from outside the process. A C or Rust
compositor cannot be asked "what is focused?"; it can only be sent a request that some
dispatch table knows how to answer. So the layer accumulates: a command registry, a wire
format, request/reply framing, an event stream, subscriptions, schema versioning, a client
library, and tests for all of it.

In Lisp the state *is* addressable, from any thread, at any time, by any process that can
open a socket:

```lisp
(coppice:focus :direction :down)
(coppice:workspace-windows "2")
(coppice:dispatch :spawn "kitty")
```

That is the message layer, and it is already in the language. Consequently `coppice` does
**not** build:

| Not built | Because |
|---|---|
| command registry + argument schemas | functions have lambda lists, docstrings and `check-type` |
| JSON request/reply protocol | `read` and `print` are the protocol |
| event bus and subscriptions | `(push fn *hooks*)` is the subscription |
| schema versioning | the image has one version, and redefinition is how you upgrade |
| client library | `socat` is the client |
| IPC conformance tests | the tests are the ordinary function tests |

What is *kept* is a transport for processes that are not the image — a script, a bar, a
test harness — because those cannot call a function directly. That transport evaluates
forms; it does not define a second protocol on top of Lisp.

## 2. The three ways to talk to a running compositor

### 2.1 The image (canonical)

This is not a theory: StumpWM has shipped it for X11 for two decades. `C-t :` in a running
StumpWM is `eval` — an input box whose text is read and evaluated on the spot, in
`STUMPWM-USER` — and its rc file is Lisp loaded at startup, so a keystroke, a file and a
REPL form are the same mechanism (`docs/prior-art.md`). What that precedent also shows is
where the wire creeps back in: for a real REPL a StumpWM user starts Swank from their rc and
connects an editor to *that*, and `stumpish` is the shell client for it. §2.2 is the same
transport without the server vocabulary — Lisp text in, printed values out.

Attach SLY/SLIME to the compositor's SLYNK server and use it like any other Lisp process:
inspect the scene tree, redefine a layout function, look at a client's surface state, fix a
bug in a running session.

```lisp
(coppice:windows)                     ; list of window objects
(mapcar #'coppice:window-title *)     ; CLOS readers, not string keys
(describe (coppice:focused-window))
(coppice:reload-config)
```

Discipline (because a compositor is a real-time-ish server):

- Evaluations run **between dispatches**, not inside a protocol handler (D9).
- Long work uses `(coppice:defer (lambda () …))`, which runs it on a worker and returns
  immediately, rather than blocking the loop.
- The debugger is available to a human who asked for it, and the watchdog logs when a cycle
  is late. Sitting in a debugger prompt stops all clients — that is a property of the
  architecture, not a bug, and it is why the eval channel below never enters one.

### 2.2 The eval channel (scripts, tools, tests)

A Unix socket in `$XDG_RUNTIME_DIR` that reads s-expressions and returns the values of the
evaluations:

```sh
$ printf '(coppice:focus :direction :down)' | socat - UNIX-CONNECT:$COPPICE_SOCKET
NIL

$ printf '(mapcar (function coppice:workspace-name) (coppice:workspaces))' | socat - UNIX-CONNECT:$COPPICE_SOCKET
("1" "2" "3")

$ printf '(coppice:dispatch :spawn "kitty")' | socat - UNIX-CONNECT:$COPPICE_SOCKET
;;; error: no such command: :spwan
```

- **Wire format:** forms in, printed values out, one line per form; errors are printed as
  `;;; error: <condition>` comments so a shell script sees them without a parser. Multi-line
  forms work because the reader, not a line splitter, delimits them.
- **Execution:** at the next safe point in the main loop, from the queue, with a wall-clock
  deadline (default 5 s) that aborts runaway forms. `enqueue` from `coppice` is how a script
  asks for work that should not block the loop.
- **No debugger, no thread control, no interruption of live handlers.** Errors are values.
- **Auth:** socket mode 0600, owned by the compositor's uid, `SO_PEERCRED` matched, optional
  token file for hosts where `$XDG_RUNTIME_DIR` is shared. Same-uid only.
- **Logging:** every evaluation logs the peer pid and the form at `:debug`; anything that
  changes configuration logs at `:info`.

Since the transport is just Lisp text, there is no client library to write or version:
`socat`, `nc`, `emacsclient --eval`, or a five-line Lisp script all work. A small
`coppice-cmd` wrapper exists for convenience (`coppice-cmd '(coppice:focus :down)'`), and is
nothing more than a socket and a `prin1`.

### 2.3 Wayland clients (bars, launchers, lockers)

Panels, notification daemons, launchers and lock screens stay **separate Wayland clients**,
not in-image code, so a crash in a bar does not take the session with it. They talk to the
compositor through protocols, not IPC: `wlr-layer-shell`, `wlr-foreign-toplevel` (window
list and activation), `xdg-activation`, `ext-session-lock`, `wlr-screencopy`.

A bar written in Lisp may use the eval channel to ask for workspace state, or simply keep its
own connection and subscribe by evaluating one form:

```lisp
;; sent once over the eval channel; the closure lives in the compositor and writes
;; events to the caller's stream
(coppice:subscribe
 (lambda (event)
   (print-event-to-my-socket event)))
```

That is the entire "event bus": a closure and a stream. It has no schema, no version, no
subscription registry, and no backpressure logic beyond what the stream itself does.

### 2.4 Compatibility, only where someone actually needs it

If a third-party bar requires a foreign protocol (`swaymsg`'s IPC, say), the answer is a
small compatibility *adapter* maintained outside the compositor's core — phase 7, only on
request, only as far as a real tool needs. It is not the architecture.

## 3. Stability surface

Functions are the API, so the API is discoverable and documented in the ordinary way:

- Package `coppice` exports the stable command and query functions, each with a docstring and
  a real lambda list: `focus`, `move`, `resize`, `close`, `workspace`, `move-to-workspace`,
  `workspaces`, `windows`, `outputs`, `spawn`, `reload-config`, `screenshot`, `subscribe`,
  `defer`.
- `(documentation 'coppice:focus 'function)` and `(apropos "WORKSPACE")` answer "what can I
  call?" without reading a protocol document.
- Internal modules (`coppice.layout`, `coppice.scene`, …) are not exported; scripts that reach
  into them are on their own, which is a much smaller promise than a versioned IPC schema and
  costs nothing to make.
- Deprecation is a warning from a function, not a protocol version bump.

## 4. Safety, honestly

Evaluating a form in the compositor is exactly as powerful as running a shell as that user.
That is the trade: no schema, no sandbox, full power.

- The channel is **opt-in** (`(control :eval-socket t)` in the config) and off in the
  default config for a new user.
- Mode 0600 + peer-credential check means sandboxed applications (Flatpak, etc.), which get
  a private `$XDG_RUNTIME_DIR`, cannot reach it.
- A read-only mode binds a flag that mutating commands check; it is advisory (documented as
  such) and exists to protect against accidents, not attackers.
- The deadline protects the loop from `(loop)`; it cannot make an interrupted mutation safe,
  so commands are expected to be short, and long work is `defer`red.
- The watchdog (§2.1) names the offending form when a cycle runs long.

## 5. Configuration (D11)

### 5.1 Reading it safely

```lisp
(defun read-config (path)
  "Read PATH as data. Returns (values forms source-lines) or signals CONFIG-ERROR."
  (let ((source (read-file-string path :limit (* 512 1024))))
    (with-input-from-string (in source)
      (let ((*read-eval* nil)                 ; no #. reader evaluation
            (*package* (find-package :coppice.config))
            (*readtable* *config-readtable*)
            (forms '()) (lines '()))
        (loop for start = (file-position in)
              for form = (read in nil :eof)
              until (eq form :eof)
              do (push form forms)
                 (push (line-number source start) lines))
        (values (nreverse forms) (nreverse lines))))))
```

- `*read-eval*` is `nil`, the readtable has no dispatch macros, and the file is size-capped.
- Line numbers come from a newline index, so diagnostics point at a line.
- Unknown sections and unknown keys are errors with a suggestion ("did you mean `:gaps`?"),
  not silently ignored.
- Referential integrity is checked before applying: command names exist, workspaces exist,
  outputs are connected or marked `:hotplug`.
- `(enable-lisp-config)` switches to full evaluation for users who want loops, helpers,
  `defun`, plugins and computed values.  It is an explicit, documented opt-in: pasting a
  stranger's config should not execute code.  §5.5 defines what code in a config may do and
  how it is loaded.

### 5.2 Shape

```lisp
;; ~/.config/coppice/init.lisp
(output "DP-1" :mode '(2560 1440) :refresh 165 :scale 1.0
                :transform :normal :position '(0 0)
                :workspaces ("1" "2" "3" "4"))
(output "HDMI-A-1" :scale 1.5 :position '(2560 0) :workspaces ("5" "6"))

(layout :default :master :master-count 1 :master-ratio 0.6 :gaps 8)
(workspace-layout "3" :scrolling)

(bind "Super+Return"  :spawn "kitty")
(bind "Super+j"       (focus :direction :down))
(bind "Super+Shift+1" (move-to-workspace "1"))
(bind "XF86AudioRaiseVolume" :spawn "wpctl set-volume @DEFAULT_AUDIO_SINK@ 5%+")

(device "keyboard" "*" :layout "us" :variant "colemak" :repeat '(25 600))
(device "pointer"  "*" :accel 0.3 :natural-scroll t)

(rule :app-id "firefox" :workspace "2" :layout :master)
(layer-rule :namespace "waybar" :output "*" :exclusive-zone 34)

(startup "waybar")
(env "MOZ_ENABLE_WAYLAND" "1")
(control :eval-socket t :deadline 5)
```

A file that wants to be code says so on its first line, and a file that wants a plugin
names it; both are explicit steps, so the default shape still executes nothing:

```lisp
(enable-lisp-config)
(plugin "media-keys")

(defun workspace-name (index) (if (zerop index) "main" (format nil "~D" index)))

(layout :default :master :master-count (if (wide-screen-p) 2 1))
(bind "Super+Return" (spawn "kitty"))
```

Sections are declarative; nothing in the default dialect has side effects at read time.
`:spawn` is a command string for `/bin/sh -c`, never Lisp. Binding actions are calls to the
same exported functions the eval channel uses, so a binding, a script and a REPL call are
the same code path.

**Implemented so far (D139).**  The reader refuses every `#` dispatch macro, caps the file
at 512 KiB and a form at 32 levels, and reports the line a form starts on.  The schema
covers `layout`, `workspace-layout` and `bind`, with suggestions for unknown sections and
keys and referential checks against the session's workspace names; binding actions are
checked command forms, not code.  `coppice --check-config [PATH]`, `(current-config)` and
`(config-schema)` exist.  The reload machinery in §5.3 and the remaining sections in
§5.2 (`output`, `device`, `rule`, `layer-rule`, `startup`, `env`, `control`) are not
implemented; the schema refuses them rather than accepting settings it cannot apply.

### 5.3 Applying and reloading

```
read → validate → resolve references → build desired state
     → diff against current → apply (transaction) → publish
```

- **Atomic:** output changes go through the same commit path as hotplug (`framework.md` §3);
  failure restores the previous state. A bad reload cannot leave the session outputless.
- **Diffed:** unchanged sections are not reapplied, so changing one binding does not
  re-create outputs or re-flow windows.
- **Rules apply to new windows** unless `(rule … :reapply t)` says otherwise.
- **Triggers:** `SIGHUP`, `(coppice:reload-config)`, or an inotify fd in the reactor
  (fallback: mtime poll).
- **Failure:** the running config stays in force, errors are logged with file and line, and
  the same list is returned by the call.

### 5.4 Diagnostics

- `coppice --check-config [path]` validates without starting, exit 1 on error.
- Errors carry `:file`, `:line`, `:form`, `:expected`, `:got`, `:hint`.
- Warnings (deprecated key, unconnected output, unknown device) do not abort.
- `(coppice:current-config)` and `(coppice:config-schema)` are REPL-inspectable: the running
  image is the source of truth.

### 5.5 Extending coppice: functions, redefinition and plugins

**Status:** the design is accepted (D140).  The reader, schema and declarative sections in
§5.1-§5.4 are implemented (D139); the Lisp mode, plugins and the extension API are the next
items on the phase 6 roadmap, and this section describes what they will do.

The declarative dialect is the default because a config pasted from a stranger must not
execute code.  It is not the ceiling: a compositor whose state is an image is meant to be
extended in the language the image is written in.

**Three levels, each an explicit step.**

1. **Declarative (default).**  Data only, schema-checked, nothing evaluated.
2. **Lisp config.**  `(enable-lisp-config)` as the first form makes the file code.  It is
   read by the safe reader, the first form is recognised, and the rest is evaluated in
   `COPPICE-USER`, a package that uses `COPPICE.CONFIG` for the section forms and `COPPICE`
   for the commands.  Helpers, loops, `defun`, `defmacro` and computed values live here.
   The section forms remain available as macros: `bind` quotes its action, so a binding's
   action is still the data the schema checks, and `layout`/`workspace-layout` evaluate
   their options so a computed master count works.
3. **Plugins.**  `(plugin "media-keys")` loads
   `$XDG_CONFIG_HOME/coppice/plugins/media-keys.lisp` -- or `(plugin "media-keys" :path
   "...")` -- as code, into its own package (`COPPICE.PLUGIN/MEDIA-KEYS`), once per session,
   before bindings are resolved.  A plugin is a file, a package and a contract; it is not a
   dynamic-library ABI and needs no build step.

**What an extension may do.**

- **Define commands.**
  `(coppice:define-command volume-up (&optional (step 5)) "Raise the volume by STEP." ...)`
  defines an ordinary function and records its name, lambda list and docstring, so
  `(coppice:commands)` can list it and the schema can check
  `(bind "XF86AudioRaiseVolume" (volume-up))` before anything runs.  A command is callable
  from a binding, the eval channel, a REPL and another command: one path, no registry
  protocol (D14).
- **Define a layout.**  Subclass `coppice:layout` and specialize `layout-rectangles`; name
  the class in the layout section.  The layout seam already carries everything a layout
  needs, and the geometry is testable without a screen.
- **Bind hooks.**  Commands and CLOS methods on the documented generic functions
  (`cf:on-new-toplevel`, the pointer and keyboard hooks) are the v1 hooks.  A plugin that
  specializes an internal generic is on its own, exactly as a script that reaches into an
  internal module is (D14 §3).
- **Redefine a built-in function or method**, including `coppice:focus-window` or a layout
  method.  The image supports it, it is how the compositor is developed, and it is the
  documented upgrade path (architecture §8).  The contract is that policy is called through
  symbols between dispatches, so a redefinition takes effect on the next event.  A
  redefinition with a different lambda list works where the call sites still fit and fails
  where they do not; the supported way to change behaviour is a command or a hook, and the
  supported way to change geometry is a layout.

**Load order.**

```
read data -> validate -> load plugins -> evaluate lisp config
          -> resolve binding commands (built-ins + registered) -> apply -> publish
```

`--check-config` reads and validates the data and checks that each `(plugin ...)` file
exists and lives where plugins live; it does not execute plugin code, because a checker
that runs what it checks is not a checker.  A plugin that fails to load stops the session
before any of its state is applied, with the file and the backtrace in the log.

**Reload.**  Declarative state is transactional: diff, apply, roll back on failure (D11).
Code is not undone: reloading a lisp config or a plugin re-evaluates it, redefining what it
defines, and a definition the new file no longer contains stays in the image until restart.
That asymmetry is deliberate.  Loading code into a throwaway package and swapping it would
break every closure and binding that captured the old one, so it would be a rollback that
does not roll back.  A plugin may define `plugin-unload` (an ordinary function in its
package) to release resources; it is called before the file is evaluated again.

**Security.**  Lisp config and plugins run with the compositor's full authority, exactly as
the user's shell does.  They are off by default, on by naming them in the user's own file,
and reachable by nothing else: the eval channel has its own opt-in and its own
authentication (§2.2).  The declarative default answers "I pasted a config from the wiki";
`enable-lisp-config` and `plugin` answer "this is my machine and this is my code".

## 6. Testing

- Reader: `#.` inert; oversized file rejected; unknown keys reported with line numbers; depth
  cap enforced.
- Schema: valid/invalid fixture per section; every error names the offending key.
- Reload: a broken config changes nothing (assert outputs, binds, workspace assignment);
  a good one changes exactly what it says.
- Atomic output config: an impossible mode must not blank the display.
- Eval channel: forms round-trip; errors are values, never debugger entries; deadline aborts
  `(loop)`; peer check rejects another uid; socket mode is 0600; a slow reader cannot grow
  the compositor.
- Functions: ordinary unit tests, which is the point — the control surface has no separate
  conformance suite to maintain.

## 7. Non-goals

- A message layer, command registry, JSON schema, event bus or subscription protocol (D14).
- A TOML reader (D11).
- Remote control. The socket is local, `0600`, peer-checked; there is no TCP listener,
  because a compositor is not a network service.
- A sandbox around the eval channel. It is a shell; treat it like one.
