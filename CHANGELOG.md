# Changelog

All notable changes to this project will be documented in this file.

## [Unreleased]

### Added
- Windows works without a TCP address of the server.  This machine's
  server is reached at its named pipe through `rex`, an `ssh://` address
  can name a host with Windows, and Emacs on Windows can use `ssh://`
  addresses.  Where ssh has no socket to forward, each terminal and
  transfer is an ssh login of its own.
- `rexel-attach-all` (`C-c C-r A`) attaches to every session of a
  server without showing any, such as after a restart of Emacs.
- In `consult-rexel`, Embark's `a` through `embark-act-all` attaches all
  the sessions marked with `embark-select` without showing any.

### Changed
- A block's output no longer keeps Emacs busy.  With a ghostel newer
  than 0.69.0, its native module makes a terminal's connection itself
  and parses the output on a thread of its own, for a server at a Unix
  socket, an http address or behind ssh.  4 MB of output, which kept a
  fresh Emacs busy for half a second, most of it collecting garbage,
  take Emacs under a millisecond besides drawing the result.
- Where Emacs reads the output itself, it takes a fraction of the time:
  about 0.1 s for those 4 MB.  That is so for a server at an https
  address, as one on Tailscale has, and with an older ghostel.
  The output goes to the terminal as it arrives and is copied twice on
  the way, not 15 times.

### Fixed
- A block's output could be shown out of order at the start of its
  stream or after a reconnect, when more of it arrived while Emacs
  waited to send the server a request.
- A block stopped updating with "malformed data handshake" when its
  connection dropped again while a reconnect was being answered.
- A block could get a second buffer that stayed blank when a function on
  `ghostel-mode-hook` waited for a process, such as one that looks up a
  password.
- A block got a second buffer when its tab was moved to another session
  while its stream was being opened.

## [0.8.0] — 2026-12-16

### Added
- `rex open URL` in a block opens the link with `browse-url`, a link to
  localhost through a forward of its port, and `rex open FILE` visits
  the file in Emacs.  Rexel asks first; `rexel-open-urls` set to `t`
  opens what a program on the server's machine asks for unasked, and
  `nil` refuses.
- `rexel-forward-ssh-agent` forwards this machine's ssh agent to the
  terminals of a session on another machine's server, as `ssh -A` does:
  ssh and git there use its keys, which stay on this machine.  It
  replaces the agent another Rex client forwards to the session and ends
  with `rexel-port-forward-close`, a detach or its session.
- `rexel-port-forward` and `rexel-port-forward-reverse` take the path of
  a Unix socket for either end, and `LISTEN:TARGET`, as `ssh -L` spells
  it, names the port or socket to listen on: `8080:/run/app.sock`,
  `/tmp/docker.sock:/var/run/docker.sock`.
- This machine's server on Windows, where Rex listens on a named pipe,
  which Emacs cannot open: rexel connects to a TCP address the server
  listens on too.  `rexel-server-arguments` adds arguments to the
  `rex server start` that `rexel-start-server` runs, such as the
  `--extra-listen` for that address; see Windows in the README.  There
  `rexel-start-server` reports a server Emacs cannot connect to, and
  socket paths and `ssh://` addresses are left out.
- `rexel-define-action` offers an action of Emacs to the clients of
  the Rex servers, which `rex -C LABEL do ACTION` calls, and
  `rexel-remove-action` withdraws it.  `rexel-client-label` is the label
  the servers show for this Emacs.
- `rexel-request` calls a method of Rex's control API on a server Emacs
  is connected to, also for a session Emacs is not attached to.  Its
  `session.attach_all` asks for the events of every session.
- `rexel-create-session` and `rexel-create-tab` start a shell in a new
  session or tab on a server, `rexel-attach-session` attaches to a
  session by its ID, `rexel-detach-session` detaches from it, and
  `rexel-attached-p` tells whether Emacs is attached to one.
  `rexel-move-tab` takes the ID of the session to move the tab to.
- `rexel-show-block` shows a block by its ID, attaching to its session
  when Emacs is not attached to it, in the window a `display-buffer`
  action chooses.
- `rexel-event-functions` are called with each event a server sends, and
  `rexel-connection-functions` when a connection to a server opens, drops
  or ends.
- `rexel-known-hosts`, `rexel-connected-hosts` and `rexel-connect` list
  the servers and connect to one without attaching to a session, and
  `rexel-disconnect` leaves a server.
- `rexel-status-entry` turns a program status record of a server into an
  entry ghostel's functions take, for blocks without a buffer.
- `rexel-environment` sets environment variables in the shells of the
  blocks rexel creates, such as `REX_CLIENT`, which has `rex do` and
  `rex open` there ask this Emacs.

### Changed
- Requires Rex 1.0.0 or later, for its API revision 31.
- Requires ghostel 0.69.0.
- A message over the server's size limit, such as a paste of more than
  a megabyte, is dropped with a message; sent, the server closed the
  connection.
- An IPv6 address in the target of a port forward needs brackets, as in
  `[::1]:80`, since a colon also ends where the forward listens.

### Fixed
- Emacs before version 31 used a whole CPU core for as long as a server
  at an `ssh://` address was connected.
- A block buffer kept the program status of a program that was
  interrupted or ended without clearing it, in a shell that marks no
  prompts.
- Each connection of a reverse port forward whose target on this machine
  refused it left a process behind in Emacs.
- `consult-rexel-detach-session` left the tunnels of the session's port
  forwards open on the server.
- A session detached, or a port forward closed, while the connection to
  the server was lost: once reconnected, Emacs stayed attached to the
  session on the server, and the forward's port stayed open there.
- The path typed for a file dropped or pasted on a block of this
  machine's server is quoted for the block's shell, not for that of
  Emacs, whose escapes PowerShell and Nushell do not read.

## [0.7.0] — 2026-11-30

### Added
- `rexel-undo-close` (`C-c C-r /`) reopens the block closed last, from
  a killed buffer or `rexel-close-block`, with its program and
  scrollback.  The server keeps a closed block for about a minute, and
  its program runs on meanwhile; `rexel-undoable-close` set to `nil`
  ends it at once.
- `rexel-move-tab` (`C-c C-r m`) moves the current block's tab, its
  programs running, to another session on the same server or to a new
  one.  Its buffers stay in their windows, and their port forwards go
  along.
- Servers at `ssh://[USER@]HOST[:PORT][/SOCKET]` addresses, as `rex
  hosts add` stores them: ssh forwards the server's socket to this
  machine.  Without a socket, `rex` on the host tells it and starts the
  server when none runs.
- In a TRAMP directory over ssh on a machine without a known server,
  `rexel` and the project commands use the server at the directory's
  `ssh://` address.  The block buffers of a server at an `ssh://`
  address follow their shells' directories under its `/ssh:` prefix.
- A Rex menu in block buffers, with the commands of the prefix map.

### Changed
- Requires Rex 0.1.0-preview.25 or later, for its API revision 24.  On
  macOS rexel finds `rex` inside `/Applications/Rex.app`.
- `rexel-autostart-server` defaults to `t`, as Rex starts a missing
  server without asking.
- Connecting to a server on another machine says so in the echo area,
  and again once connected.  A server that did not answer showed
  nothing until each of its addresses had timed out.
- With consult-ghostel installed, `consult-rexel` and
  `consult-rexel-project` offer its new terminal after the new Rex tabs
  and sessions.  It came first.

### Fixed
- The servers `rex hosts list` names are offered again; with Rex
  0.1.0-preview.25 none were.

## [0.6.0] — 2026-11-17

### Added
- `rexel-port-forward` (`C-c C-r f`) forwards a port of the machine a
  block runs on to a port of this one, for servers on other machines.
  A block that listens on one port has that port forwarded, with
  several the command reads one, and without any or with a prefix
  argument it reads a port, a `host:port` or a URL.  The forward
  listens on 127.0.0.1, on the same port when that is free, and its URL
  is shown and put in the kill ring.
- `rexel-port-forward-reverse` (`C-c C-r F`) forwards a port of this
  machine, or a `host:port` this machine reaches, to a port of the
  machine a block runs on.  The server listens on 127.0.0.1 there, on
  the same port when that is free.
- `rexel-port-forward-close` closes a forward of either direction.
- A link to localhost in a block buffer opens through a forward of its
  port, made when needed; `rexel-port-forward-links` turns that off.
- A port a block starts to listen on is named in the echo area, or
  forwarded with `rexel-port-forward-new-ports` set to `t`.
- A forward whose block stops listening on its port closes, and opens
  again on the same local port once the block listens again;
  `rexel-port-forward-when-port-closes` can be `close` or `keep`
  instead.
- Each key of the prefix map works with Control held too: `C-c C-r C-d`
  detaches like `C-c C-r d`.
- `rexel-buffer-name-function` names the block buffers.  It is called
  with the name of a block in its session when that name, the session's
  label or the terminal's title or directory changes.

### Changed
- Requires Rex 0.1.0-preview.20 or later, for its API revision 16.
- Requires ghostel 0.66.0.
- A tab and a block keep their numbers: closing a tab no longer
  renumbers the buffers of the tabs after it, and a new tab takes the
  lowest number left.  `C-u N M-x rexel` and the prompts for a tab
  use these numbers.
- A block buffer renamed by hand keeps its name, and
  `ghostel-buffer-name-function` no longer renames block buffers.

## [0.5.0] — 2026-11-15

### Added
- `rexel-download-file` copies a file from a block's machine to this
  one.  It reads the path there, with completion of the files there, and
  where to save it; with a prefix argument it visits the copy.
  `rexel-cancel-download` stops the downloads of a block, as does
  killing its buffer.
- Functions for packages that build on rexel, see "For other packages"
  in the README: `rexel-block-p`, `rexel-block-id`, `rexel-session-id`,
  `rexel-session-label`, `rexel-host`, `rexel-block-live-p`,
  `rexel-block-buffers` and `rexel-block-buffer`.

### Changed
- Requires Rex 0.1.0-preview.19 or later, for its API revision 14.

### Fixed
- An error in a function of `rexel-block-mode-hook` is shown as a
  message.  It kept the block from being streamed and the other blocks
  of its session from getting their buffers.

## [0.4.0] — 2026-11-14

### Added
- A password prompt in a block is read with `read-passwd`, as in a
  ghostel buffer, when Emacs connects to a server on this machine
  directly.
- A block shows the program status its program reported before the
  block was streamed, such as an agent waiting for input since before
  the attach.  These records update the mode line and the status
  pickers without notifying.
- `consult-rexel` labels a session without a block buffer with the
  program status of its terminals, as ghostel labels a block buffer.

### Changed
- Requires ghostel 0.65.0; consult-rexel requires it too.

### Fixed
- An Emacs input method such as `chinese-py` composes in a block, whose
  buffer was read-only.
- `consult-rexel-project` lists the blocks of the project's session
  alone.  Opened from a block of another session, it listed that block
  too, as did a block of another session whose shell was in the
  project's directory.

## [0.3.0] — 2026-11-11

### Added
- `rexel-destroy-empty-sessions`, `t` by default, destroys an attached
  session once its last block closes, whatever closes it: a killed
  buffer, `rexel-close-block`, a shell that exits, or another client.
  With nil the session stays on the server without a tab.

### Changed
- Requires ghostel 0.64.0, and uses its public functions for terminals
  without a process.
- Size requests follow ghostel in copy mode: a window split there asks
  for no size, and the size is asked for when copy mode is left.  The
  program under the frozen view was resized.  A size another client
  gives the block still applies in copy mode.
- The commands that open a session ask to install ghostel's native
  module before connecting, or signal a `user-error`.  Without the
  module they connected and then failed once per block.
- Attaching a session without a terminal block, from `rexel-attach` or
  consult-rexel, says so.  It showed nothing before.

## [0.2.0] — 2026-11-11

### Added
- Rex servers over the network: a host can be an https or http URL, or a
  bare address reached over https, such as the address Rex's Tailscale
  gives a server.  `rexel-hosts` takes one endpoint or a list, tried in
  order, and an address without a port is also tried on Rex's port 7297.
  Hosts known to Rex with only network endpoints are listed.
- A connection silent for a while is pinged and closed when the server
  does not answer, which redials or resumes it.  Typing while a write is
  unanswered pings at once.
- File uploads: `rexel-upload-file` (`C-c C-r u`) sends a file read from
  the minibuffer or the files marked in Dired to the block's machine, and
  the server types the uploaded path.  Dropped files and `yank-media`
  upload too.  A file on a TRAMP host is uploaded, a local file on this
  machine's server is typed as its path.  `rexel-cancel-upload` stops an
  upload.
- `rexel` opens a terminal of the session `rexel-default-session`
  ("emacs") on this machine's server, as `M-x ghostel` does: a prefix
  argument opens a tab with a shell in `default-directory`, a numeric
  one shows that tab.  `rexel-default-session-function` names the
  session per buffer; `rexel-project-session-label` picks the project's.
- `rexel-project`, `rexel-project-new` and `rexel-project-kill`, in
  `rexel-project.el`: one session per project, labelled with the
  project's name, its shells starting in the project's root.
  `rexel-project-kill` kills the project's buffers and destroys its
  session.
- In a TRAMP directory, `rexel`, `rexel-project` and the consult-rexel
  project picker use the Rex server of that machine, found through
  `rexel-tramp-hosts`, a host labelled with its name, or an address
  containing it.  A block's directory is under the TRAMP prefix.
- `rexel-attach-display` chooses what `rexel-attach` shows: a block or
  tab layout picked from a list (`ask`, the default), the focused block,
  or the active tab's layout.  `C-u rexel-attach` always asks.
- consult-rexel, a package of its own: `consult-rexel` and
  `consult-rexel-project` list block buffers by session, sessions
  without buffers and new tabs and sessions, with previews, and include
  consult-ghostel's sources when it is installed.  `consult-rexel-tab`
  rebuilds the windows from a tab.  `consult-rexel-mode` previews the
  block and tab prompts of rexel and adds the blocks to
  `consult-ghostel` and `consult-buffer`.  With Embark it adds actions
  on sessions and block buffers.
- `rexel-kill-buffer-action`: killing a block buffer closes the block,
  asking first when it runs a command.  `keep` leaves it running and
  `ask` asks.  The block kept running and its buffer came back with the
  next view change.
- Emacs takes back the block in the selected window of a focused frame,
  when the window is selected, the frame gets the focus or the window
  changes size.  While another client sizes a block,
  `mode-line-misc-info` shows "[Sized by another client WxH]", and
  `mouse-1` on it takes the block.
- `a` and `n` in `rexel-prefix-map` run `rexel-attach` and
  `rexel-new-session`, which work in any buffer, so the map can be bound
  globally.
- The Emacs colors are sent to the server, which answers programs' color
  queries with them.
- Block buffers show "connecting" or "disconnected" in the buffer
  pickers while their stream is not live.

### Changed
- Requires ghostel 0.63.0 and a Rex server with control API revision 11.
- The Lisp files are in `lisp/`; a `package-vc` recipe before Emacs 31.1
  names it with `:lisp-dir "lisp"`.
- Block buffers are named `*rex:SESSION:TAB*` after the block's tab,
  with `TAB.2` and so on for further blocks of a tab.  They were named
  after the end of the block ID.
- New shells start in the current directory: a session's in
  `default-directory`, a split's or tab's in the directory of the current
  block's shell.  They started in the home directory.
- `3` and `2` behind the prefix split right and below; `%` and `"` are
  gone.
- Exiting Emacs leaves the servers at once.  Other clients saw Emacs as
  lost for 60 seconds.

### Fixed
- A write to a connection that stopped taking data hung Emacs, and `C-g`
  did not help.  Such a write is given up and its connection redialled
  or resumed.
- `rexel-prefix-key` set through Customize stopped rexel from loading.
- A block whose `data.connect` answer was lost with the control
  connection, or whose first HELLO was refused, stayed blank.
- After a redial the server does not resume, keys typed before the
  session was attached again were lost and resizes failed.
- Typing or resizing during a large write could stop typing or sizing
  until the next reconnect, or send a second write ahead of the first.
- A resumed stream kept the size it had before, though its window changed
  meanwhile.
- A key typed while a dropped connection had a write in flight was
  dropped silently; rexel says the keys may be lost.
- The answer to a view request sent before a detach brought the
  session's buffers back, as did a redial's attach answered after a
  detach.
- The login wrapper, or `rex` before it execs login, was taken for a
  block's shell and counted as a running command.
- The preview of a buffer picker took every block it passed over from
  the other clients.
- `C-g` out of a prompt opened by a server answer dropped the messages
  after it.
- `rexel-sync-layout` found no tab for a block in a floating layer, and
  reported an error for a tab with an empty tiled layout.

## [0.1.0] — 2026-11-06

### Added
- First release.  `rexel-attach` opens a session of a Rex server as one
  ghostel buffer per terminal block: the server's snapshot and PTY output
  feed ghostel's terminal, and typing goes back over Rex's control API.
- Several servers: this machine's, the hosts Rex knows with a Unix
  socket, and `rexel-hosts`.  `rexel-start-server` starts this machine's,
  and `rexel-autostart-server` decides whether attaching offers to.
- `rexel-new-session`, with `rexel-session-label-function` to rewrite the
  label; `rexel-detach`.
- The prefix map on `C-c C-r` in block buffers: splits to every side,
  `rexel-new-tab`, `rexel-rename-session`, `rexel-close-block` and
  `rexel-sync-layout`, which rebuilds the frame's windows from a tab.
- A split shows the new block beside its window, on the side of the Rex
  split, and selecting a block's window focuses it on the server.
- A dropped stream resumes where it stopped, and a lost control
  connection is redialled with backoff while sessions are attached.
- The shell's directory and running command follow Rex's process
  events, until the shell's own OSC 133 marks take over.
- Session label changes rename the block buffers.
