# ![eTodo](priv/www/docs/graphics/eTodo.png)
eTodo is a P2P task manager written in Erlang. 

In the desktop View menu, **Show task details on right** moves the task editor
beside the list; turn it off to place the editor below the list. Use
Command-Shift-E on macOS (Ctrl-Shift-E elsewhere) to toggle it. The position and
visibility are remembered independently, including when using the separate
task-details window.

To run the desktop layout regression test on a machine with a graphical
display, use `ETODO_GUI_TESTS=1 rebar3 eunit --module=eTaskDetailsLayout_tests`.

The wxFormBuilder project is [priv/eTodo.fbp](priv/eTodo.fbp); it generates the
runtime resource [priv/eTodo.xrc](priv/eTodo.xrc). The root `eTodo.xrc` is a
separate, older resource. wxFormBuilder also omits the preview-placeholder
tooltip entries currently present in the runtime resource.

Key functionality include:

* Tasks that can be shared between peers
* Communication between peers using encrypted chat
* Task progress that can be shown to non eTodo users using “link view” functionality
* A To-Do list in eTodo has a default order
* It is easy to move tasks up and down within a list
* A task can be in more than one list
* A task can have one or more sub tasks, and so can sub tasks.
* Non intrusive reminders
* Local storage (no central server)

## Protected lists and task secrets

Create a custom list normally, then select **File > Protected lists...** in the
desktop client to protect it with a separate secret password. Selecting a locked
list asks for that password. In the web GUI, open **Messages → Protected lists**
in the section navigation (the padlock on phones). Choose **Tasks** in the
same navigation to return. The normal web login alone does not unlock a list.
Following **Unlock list** from a locked list focuses its **Secret password**
field; after unlocking or saving a task secret, **Open tasks / add task** receives focus.
Opening an unlocked protected list's task view focuses **Filter todos** for quick lookup.

Protection converts existing tasks and all their subtasks in one transaction.
New tasks and subtasks created in that list are encrypted automatically.
Protection follows a task even when it also appears in another ordinary list;
a task cannot belong to two different protected lists. Remove protection
explicitly before moving a task out of its vault or deleting/renaming the list.

Tasks optionally have a secret/password, independently of their description and
notes. Existing tasks do not need a new field or a changed peer record format.
Select **File > Task secret/password...**, or the key icon beside the task title
on the web, to edit it. The web editor shows only the selected task's
description and secret. The secret is masked by default, with reveal and copy
controls. The cog beside the web editor's secret field generates a 15-character
password with uppercase and lowercase letters, digits, and keyboard symbols.
Look-alike characters such as `0` and `O` or `1`, `I` and `l` are left out.
The cog is disabled while the field contains a password. Clear the field to
enable generation immediately, then select **Save secret** to keep the new password.
In the web task view, an unlocked list shows its remaining unlock time
and keeps the quick-add field. Type a description and press Enter to add a task,
then use its key icon to add a secret without reopening the protected list.
Or open **More options / add a secret** to enter a password at creation.
After creating a task, **Add a todo** scrolls into view below the header and
receives focus for the next task.
New web tasks go to the top of the selected list's manual order, including after reload.
The edit field starts blank; leaving it blank keeps the existing secret. Use the separate
**Secret / password** editor to reveal, copy or remove a saved value.
An empty value in that separate editor removes it. Secret fields are only allowed on protected
tasks and are never included in the normal task list, search or reports.

Unlocking is specific to the desktop process or web login session, and expires
after **ten minutes**, even if you remain active. Lock manually from the
protected-list controls. Logout and restart also lock access. Protection changes
clear the desktop task views and notify connected web views. Locking/unlocking
clears undo history; protected edits are not added to undo history.

Saving a web edit and its list assignments is atomic. If a move into a
protected list is refused, the old text, time estimates and assignments remain
unchanged and the attempted edit is not sent to peers.

Protected tasks cannot be shared or sent to peers, exposed through task links,
used by task plugin menus, or included in printed/exported reports. Remove
sharing, active reminders, and linked file/image references before conversion;
adding these to protected tasks is rejected. Reminders are not supported for
protected tasks. Descriptions/notes in protected views are displayed as escaped
text, not active Markdown. Installed plugins and other code running inside the
same Erlang VM must still be trusted.

The desktop attempts to clear a copied secret after 30 seconds, only if the
clipboard still contains that value. Browser clipboard access requires HTTPS
and permission; browser clipboard clearing is not guaranteed. Other programs
and clipboard-history managers can retain copies.

### Encryption and limitations

Task records, optional secrets, work descriptions and time records are encrypted
in Mnesia using AES-256-GCM, with a fresh random nonce for each write and
authenticated record identities. A random 256-bit vault key is wrapped using a
key derived from the secret password with PBKDF2-HMAC-SHA256 (600,000 iterations,
independent random 128-bit salt per list). Only the salt, derivation parameters,
wrapped key and encrypted records are persisted, not the password or its
derived key. Decrypted keys are held temporarily in memory. New Mnesia backups
retain the encryption.

List names, task IDs, membership/order and approximate data sizes are not
hidden. Existing database logs, old backups, linked files and previously shared
copies are **not retroactively erased** by protection. Use full-disk encryption
and manage those copies separately. When logged out, **File > Restore database**
can replace the current records with a compatible full eTodo backup. Restore
preserves the current table schema and requires the backup to retain every
existing vault and protected task binding, including deleted-task bindings.
It rejects mixed plaintext/encrypted task data. A failed check leaves the
database unchanged; a successful restore locks all vaults and clears undo
history. Use a separate, fresh database for recovery if an older snapshot
predates those protections. Only restore trusted backups: these checks are
not a signature, and ciphertext authentication still requires unlocking.

The web backend decrypts on the eTodo host over HTTPS: this is protection at
rest, not protection against a compromised running server, malicious
same-origin scripts, memory inspection, swap or crash dumps. Passwords and
plaintext necessarily exist briefly in memory; Erlang cannot guarantee
immediate memory wiping. **A forgotten secret password cannot be recovered.**
Have an independent security review before relying on this as a password
manager for important credentials.

Run the storage and HTTPS workflow regression tests with
`rebar3 eunit --module=eTodoVault_tests` after `make gleam-backend`.
To include the desktop secret-editor checks, use
`ETODO_GUI_TESTS=1 xvfb-run -a rebar3 eunit --module=eTodoVault_tests`
on Linux with Xvfb installed.

For interactive web checks, run `make gleam-backend` followed by
`rebar3 ct --dir test --suite etodo_browser_SUITE`. This reuses rmCMG's test-only
browser helpers to run headless Firefox over Marionette, with a loopback-only
test server and external browser requests blocked. Set `ETODO_TEST_BROWSER=chrome`
to select Chrome/Chromium over CDP. The suite is explicitly skipped if the
selected browser is unavailable. It checks that clearing a secret immediately
enables generation and entering any value disables it again, and that wide
windows show the selected task in the details pane while narrow ones keep the
details in each card.

## Installation

eTodo require an Erlang installation with a working wxErlang environment. 

### Download, build and run eTodo

Feel free to ignore steps already taken ;-)

* Install Erlang
* Install [rebar3](https://github.com/erlang/rebar3)
* Install [Gleam](https://gleam.run/getting-started/installing/) for the Mist/Lustre web backend
* Install [GIT](https://git-scm.com/downloads)
* Download code using GIT, use the command:

        $ git clone https://github.com/miby00/eTodo.git
        
**Before you run eTodo**: copy `config/etodo.toml.example` to
`config/etodo.toml` and set `database_dir` and `log_dir` in `[storage]` (see
[Configuration](#configuration)).

  Do one of the following (in the root folder of the project):
  * Build a release using the command (Gleam dependencies are locked in `web/backend/manifest.toml`):
  
        $ make release
  * Run a rebar shell using the command:
   
        $ make gleam-backend && rebar3 shell
        
If you made a release the release can be found in the folder:

    ./_build/default/rel/eTodo
    
To run the release enter the bin folder of the release and use the command:

    ./eTodo console

This starts the node with the wx desktop GUI. To run it without a GUI
(for example on a server), use `./eTodo foreground`, or `./eTodo start` to run
it in the background and `./eTodo stop` to stop it.

Have patience: The first startup needs to create an empty TODO database.

### Peer reconnection

On circle login, saved peers are contacted immediately. After a connection
is lost, that peer is retried after 5 seconds. Failed retries use exponential
backoff: 10, 20, 40, 80, 160 seconds, then 5 minutes between further retries.
These delays start after an attempt fails; connection setup takes additional
time. Each peer has its own backoff, reset after a successful connection.
Available proxy routes are still tried as a fallback to direct connections.
Logout cancels pending retries.

Stale-peer cleanup remains on a separate five-minute schedule and does not
reset retry backoff.

### Peer Certificate Trust

Outgoing peer connections verify certificates using the system CA store.
For a self-signed or private certificate, the desktop GUI displays the host,
port and SHA-256 certificate fingerprint. Verify the fingerprint with the
peer's owner through another trusted channel before choosing Yes. No is the
default. No task or login data is sent during certificate inspection.

On the peer, display the fingerprint of its configured TLS certificate with:

    openssl x509 -in server_cert.pem -noout -fingerprint -sha256

Approved certificates are pinned to their host and port in `peer_known_hosts`
in the configured Mnesia database directory. A pinned certificate identifies
the peer even when its certificate does not list its LAN address. Expired
certificates remain rejected. Headless nodes never approve unknown
certificates automatically.

If an approved certificate changes, the connection is blocked and the GUI
shows both fingerprints. Verify legitimate replacements independently, then
stop the client and remove that host/port entry from `peer_known_hosts` to
approve the replacement on restart. Rejections are remembered until restart
to avoid repeated prompts. Public CA-trusted peers do not need approval.

### Mist/Lustre web backend

The Mist/Lustre backend is a separate Gleam project in `web/backend`. `make release`
builds it for the Erlang target and lets relx resolve its OTP applications from
the Gleam build output. Mist and its transitive Gleam dependencies are resolved
by Gleam and pinned in `web/backend/manifest.toml`.
The task-secret field is an interactive Lustre component in `web/frontend`, with
dependencies pinned in its own manifest. `make gleam-backend` also builds its
JavaScript modules and copies them into the release's web assets; no Node.js
is required.

The new web interface is opt-in and binds to `127.0.0.1` on port `9003` by
default. It serves HTTPS only. To enable it, add the following entries to the
`[web]` table of `etodo.toml` (see [Configuration](#configuration)):

    [web]
    enabled     = true
    port        = 9003
    bind        = "127.0.0.1"
    certificate = "server_cert.pem.fullchain.pem"
    key         = "server_key.pem"

When enabled, eTodo adds a system message with the web address each time you connect to the circle. It uses the host from your own connection entry, and also the relay link when `link_host` is set under `[web]`.

If neither `server_cert.pem` nor `server_key.pem` exists in `priv`, eTodo
creates a self-signed certificate (valid for 10 years) on first start, so a
fresh install works without setup. Browsers will warn about it; replace the
files with a real certificate to avoid that. Existing files are never
overwritten.

Certificate and key filenames are resolved relative to the application's
`priv` directory; absolute paths are also accepted. The certificate file must
contain the complete chain for browsers to trust it. Use `"0.0.0.0"` as
`bind` to listen on all interfaces, and expose the port only through a
trusted firewall or reverse proxy.

### Reaching the web UI through another peer

Behind a firewall, another peer in the circle can relay the connection. The
relay only copies the bytes of the browser's TLS connection to the web UI of
the owner through the existing peer connection, so it cannot read or change
anything. The browser checks the certificate of the owner. A desktop client
knows its account once logged in; a headless node needs `user` under `[node]`.

A typical setup is a headless server as the relay for a desktop client at work:
the server gets `[relay]` `port` and `target` (the account of the work
client), and the work client enables the web UI (`[web]` `enabled`), lists the
server's account in `[tunnel]` `peers` and sets `[web]` `link_host` to the server's
address. "Make proxy link" in the desktop client then copies the link.

On the relay peer (the browser connects to this port):

    [relay]
    port   = 9005
    target = "OwnerUser"

On the owner (only the listed relay peers may open tunnels):

    [tunnel]
    peers = ["RelayUser"]

The certificate of the owner must also list the relay's hostname, otherwise
the browser warns about a name mismatch. Optionally set
`link_host = "relayhost:9005"` under `[web]` on the owner so that "Link to file" and
"Link to view" use the relay address. Each node allows 50 tunnels, and idle
tunnels close after ten minutes.

The login uses eTodo's existing credentials: the local account's web password,
or the circle password for a peer account that already shares todos with the
local account. Successful logins receive an eight-hour `Secure`, `HttpOnly`,
`SameSite=Strict` session cookie. The authenticated page shows the todo list
using eTodo's existing per-user list membership and ordering. Each task is one
compact row; its ▾ icon expands all task details. In windows at least 1200 px
wide, the list fills the left side and the selected task's details stay in a
pane on the right instead; click a row (or press Enter/Space on it) to select
it, or move between tasks with the up and down arrows (Home/End jump to the
first and last task). The local account (and only
that account) can tick a task as done, or untick it to set it to Planning; peer
logins are read-only, and writes require a CSRF token. The local account can
also edit a task's status, priority, due date, progress, time estimates,
description and comment, choose which lists it belongs to (a task can be in
several lists, and is always in "All tasks"), or delete it. Estimate and Remaining
are non-negative whole hours, saved in the same time log used by the desktop
client, both when creating a task and when saving edits.
The edit form also sets a task's reminder like the desktop client's reminder
dialog: date, optional time, repeat (every 15 minutes up to every year) and an
optional end date.
Without a GUI, a reminder that nobody reads is mailed with the unread
messages (see below). The desktop dialog's "run a command" and "send email"
options are not offered on the web; values set in the desktop client are
kept. Task-list selectors and the edit form list choices are ordered
alphabetically without regard to case, with "All tasks" always first. The "+"
button next to the list selector adds a new list, and the "−" button deletes the selected list after ticking a confirmation box (its tasks stay in "All tasks"). The last viewed todo list is remembered
in a cookie. The Status page (`/status`) is a full screen display of your
status, status message and countdown timer, green when Available, red when
Busy, which can be left open on a screen so others can see when you can answer
questions. The local account can also change its status (Available, Busy,
Away) and status message there; the desktop client, if running, follows and
peers are told. Open Settings with the ⚙ in the task header.
The task header stays visible while scrolling long todo lists.
The Settings page offers a filter (status,
priority) and primary/secondary sort settings,
stored per user in `webSettings`. Task ordering updates live between the desktop
and web clients, including undo/redo, without discarding open task edits or the
text filter. Other task changes still require a refresh. Manual reordering uses
drag handles or Top/Up/Down/Bottom buttons in a specific list with both sort
settings set to Default; "Sort A–Z" next to the list name saves the list's
manual order alphabetically (case-insensitive, with å, ä and ö after z); like a
drag, it can be undone in the desktop client. The status page also updates live. Its responsive interface uses locally served Bootstrap components,
eTodo styling and a tiny same-origin script that updates the checkbox in place
(without it, the form falls back to a normal page reload); it does not depend on
a CDN.

### Sign in with Google

The web login page can offer "Sign in with Google" (OpenID Connect). Google
accounts are mapped to eTodo users in `etodo.toml`; only the listed
addresses can sign in, and they must be verified Google accounts:

    [google]
    client_id     = "1234.apps.googleusercontent.com"
    client_secret = "%GOOGLE_CLIENT_SECRET%"
    redirect_uri  = "https://etodo.example.org:9003/auth/google/callback"

    [google.users]
    "someone@gmail.com" = "Ann"

Create the client ID in the Google Cloud console (APIs & Services >
Credentials > OAuth client ID, type "Web application") and add the redirect
URI above as an authorized redirect URI. The address must be reachable from
your browser over HTTPS. The button only appears when all four settings are
present. The user name must be the local account or one of its peers (peers
are read-only, as with password login). The node needs outbound HTTPS access
to Google. Keep the client secret out of git (use `"%NAME%"`, see
[Configuration](#configuration)).

Behind a corporate proxy, the token exchange uses `https_proxy` (or
`HTTPS_PROXY`) from the node's environment. The proxy URL must use the HTTP
scheme, for example `http://proxy.example.org:8080`; HTTPS to Google is
tunnelled through it and certificate verification stays enabled. This does
not change the proxy settings used by other eTodo features.

For launches that do not inherit these environment variables, configure the
Google login proxy explicitly:

    [google]
    proxy = "proxy.example.org:8080"

Set `proxy` to `false` to force a direct connection regardless of
the environment. Proxy authentication and automatic PAC evaluation are not
supported. Restart the node after changing its configuration or environment.

### Configuration

The settings are read from a [TOML](https://toml.io) file, `etodo.toml`. Start
from the commented `config/etodo.toml.example`; every setting is described
there. The first file found is used:

1. the file named by the environment variable `ETODO_CONFIG`
2. `/etc/etodo/etodo.toml`
3. `~/.eTodo/etodo.toml` (`%APPDATA%/eTodo/etodo.toml` on Windows)
4. `etc/etodo.toml` in the release, copied from `config/etodo.toml` by
   `make release` (`config/etodo.toml` is not checked in)

Settings in the file take priority over `config/sys.config`; settings left out
keep their `sys.config` value, so an existing `sys.config` keeps working. The
TOML settings map to these `sys.config` names, for example `port = 9003` under
`[web]` is `{mistWebPort, 9003}`:

| TOML | sys.config |
|---|---|
| `[storage]` `database_dir`, `log_dir` | `mnesia` `dir`, `eLog` `logDir` |
| `[node]` `mode`, `user`, `password`, `circle_password`, `circle`, `status`, `status_message` | `mode`, `user`, `pwd`, `circlePwd`, `circle`, `status`, `statusMsg` |
| `[web]` `enabled`, `port`, `bind`, `certificate`, `key`, `link_host` | `mistWebEnabled`, `mistWebPort`, `mistWebBind`, `mistWebCert`, `mistWebKey`, `mistWebLinkHost` |
| `[relay]` `port`, `target`; `[tunnel]` `peers` | `webRelayPort`, `webRelayTarget`; `webTunnelPeers` |
| `[google]` `client_id`, `client_secret`, `redirect_uri`, `proxy`; `[google.users]` | `mistGoogleClientId`, `mistGoogleClientSecret`, `mistGoogleRedirectUri`, `mistGoogleProxy`; `mistGoogleUsers` |
| `[smtp]` `enabled`, `server`, `port`, `auth`, `user`, `password` | `smtpEnabled`, `smtpServer`, `smtpPort`, `smtpAuth`, `smtpUser`, `smtpPwd` |
| `[notification]` `email`, `time` | `notificationEmail`, `notificationTime` |
| `[slack]`, `[jira]` | `slack*`, `jira*` |

#### Moving from sys.config

An existing installation with its settings in `config/sys.config` moves to
`etodo.toml` like this:

1. Update the code (`git pull`) and build it once with `make release`; the
   converter uses the compiled settings table.
2. Convert the settings:

        escript priv/sys_config_to_toml.escript config/sys.config > config/etodo.toml

   Add `--env` to write passwords, client secrets and tokens as `"%NAME%"`
   placeholders (for example `"%ETODO_PASSWORD%"`) instead of copying them.
   Settings without a TOML name are listed on stderr; they keep working if
   left in `sys.config`.
3. Review `config/etodo.toml` against `config/etodo.toml.example`. Every
   setting must be below its `[table]` header; a commented-out header puts the
   lines below it in the previous table and the start fails.
4. With `--env`, give the node the variables it names: on Linux in
   `/etc/default/etodo` (sourced by `priv/etodo`), on Windows as user
   environment variables (`setx ETODO_PASSWORD ...`, then log in again), on
   macOS for example with `launchctl setenv`.
5. Restore the generic `sys.config` from git (`git checkout config/sys.config`),
   keeping the old file outside the repository if you want a backup, as it may
   contain secrets.
6. Run `make release` again (it copies `config/etodo.toml` into the release),
   start eTodo and check the log for `eTodo: using settings from ...`.
   Without a `make` (for example on Windows) put the file in one of the other
   places listed above, for example `%APPDATA%/eTodo/etodo.toml`.

A file with a syntax error or a value of the wrong type stops the start with a
message naming the setting; unknown settings are logged and ignored.

A text written as `"%NAME%"` is replaced at start-up by the value of the
environment variable `NAME`, so secrets need not be stored in the file (this
also works in `sys.config`):

    [google]
    client_secret = "%GOOGLE_CLIENT_SECRET%"

A variable that is not set is logged as a warning and the text is left as
written. The init script `priv/etodo` sources `/etc/default/etodo` (make it
readable by the `etodo` user only) before starting the node:

    ETODO_PASSWORD=...
    GOOGLE_CLIENT_SECRET=...
    SMTP_PASSWORD=...

#### Passwords of a headless node

A node with `mode = "noGui"` joins its circle with `[node] password`. Set
`[node] circle_password` to use a different circle password; `password` is
then the web login password of `user` and can be stronger than the circle
password. Peers that log in to the node's web GUI use the circle password.

    [node]
    password        = "%ETODO_PASSWORD%"
    circle_password = "%ETODO_CIRCLE_PASSWORD%"

All peers in a circle must use the same circle password.

The web password is stored in the database as a salted PBKDF2-SHA256 hash.
A password stored in plain text by an older version is hashed when eTodo
starts. The password field in the Settings dialog is therefore empty; leave it
empty to keep the current password.

### Email notifications without a GUI

A headless node (`mode = "noGui"`) mails unread chat messages and reminders
(sender or "Reminder", and a short preview; system messages are not mailed)
when they stay unread for `time` seconds (`[notification]`).
Opening the messages in the web GUI cancels the mail. The `[smtp]` settings
and the `[notification]` `email` override the ones saved by the desktop GUI.
`email` can also be a list, `["me@example.com", "you@example.com"]`, to
send one mail to several people sharing the account.
See `config/etodo.toml.example`.

Notification emails include links to the web Messages or Reminders view as
appropriate; a combined email includes both links. Desktop unread-message
notifications and task-reminder emails include the corresponding links too.
Task-reminder emails also retain a direct link to the task.
These links are included when the web UI is enabled, use `[web]` `link_host`
when configured (otherwise your connection host and web port), and still
require sign-in. Signing in returns you to the linked view.

### Contributors

I would like to give special thanks to:

* [Anders Ramsell](https://github.com/andersramsell)
* [Gunnar Sverredal](https://github.com/donGunnar)

For contributing to the project.
