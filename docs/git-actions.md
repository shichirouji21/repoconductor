# Running Git in many repositories

Choose an action, check what it can change and see how to recover when a job fails or is interrupted.

## Actions

Press `a` and check the selected count. The keys below are lowercase. Actions apply to the [full filtered selection](status.md#controls), even if some rows don’t fit on screen. Check that you [trust the paths](status.md#choosing-a-root) and their Git settings. Git can run configured programs during actions, previews and the [refresh that follows an action](status.md#what-runs-when).

| Key | Action |
|---|---|
| `f` | Run `git fetch`. |
| `p` | Run `git pull`. |
| `s` | Prompt for a branch and run `git switch -- <branch>`. |
| `c` | Prompt for a commit message, show what would be committed and pushed, and do it after you press `y`. See [Commit & Push](#commit--push). |
| `l` | Open `lazygit` for each filtered repository, one at a time. |
| `m` | Prompt for a manual shell command and run it in each filtered repository. |

Fetch, Pull and Switch work only on the selected directory's own repository. Pull and Switch also need the directory to be its working tree, so they are refused where `core.worktree` names another place. See [Which repository Git works on](status.md#which-repository-git-works-on).

Manual passes your whole line to the shell, including quotes, pipes, redirections and operators. Even commands named `update` or `lazygit` use the shell in Manual. An empty line cancels. Commands run concurrently within the job limit with EOF on stdin and without a controlling terminal. Use a shell outside RepoConductor for password prompts or editors, or choose the explicit lazygit action for its interactive UI. A background process can outlive the command that started it. It cannot rely on its output pipes staying open or a later status refresh.

The dashboard shows a summary and any problems. Press `j` for the [Manual Journal](manual.md). Only the Journal shows successful Manual output, even with `--debug`. Details (`d`) retains failure diagnostics and capture warnings separately. Commands, output and scrollback can contain secrets.

If lazygit is missing, fails to start or exits unsuccessfully, the report names the affected repository.

## Commit & Push

Press `a` then `c` and enter a message. The preview covers the entire selection.

- For each repository to publish, check the branch and upstream, every path and kind of change in the new commit, and the number of existing local commits that will go out with it.
- Read the reason beside any repository left out.
- Check whether untracked files are included.

RepoConductor waits for a fresh `y` at the question before it stages, commits or pushes. Earlier keys do not count. Press `u` to include untracked files or leave them out again and see a new preview. Any other key cancels. An empty message also cancels.

If you cancel or the required terminal acknowledgement fails on Linux, RepoConductor does not stage, commit or push. Git can run a clean filter or another configured helper while preparing the preview. Cancelling leaves the dashboard readings alone and does not undo any files a helper wrote. After confirmation the dashboard refreshes the preview candidates on return.

```text
Commit message: Fix the parser
Includes: all staged and unstaged changes to tracked files. Untracked files are NOT included.

Excluded from publication (1):
  notes
      skipped: its branch has no upstream

Will be changed (1):
  api
      main -> origin/main
      new commit, 2 paths:
        modified      src/Main.hs
        deleted       src/Old.hs
      1 untracked file, not included

Publish 1 repository, tracked files only? y = yes, u = include untracked files, any other key = cancel:
```

The report for each repository stays visible when you return from another view or page. The next ordinary menu key dismisses the notice. The per-repository results remain.

**What is committed.** Every change to a tracked file, staged or not, as `git commit -a` does. If you staged only part of your changes, that distinction is gone after a successful commit. With `u`, the untracked files named in the preview are added as well. Git-ignored untracked files stay out. A [discovery exclusion](discovery.md) does not prevent Git from committing tracked files in that subtree. The preview lists some untracked files as left out. These include a Git repository inside the repository, a file whose removal from the index is staged, and a file that has the name of a tracked path that is gone from disk.

**What is pushed.** Exactly one branch, to its upstream, never by force. Even if your Git configuration requests more, RepoConductor pushes no tags (`push.followTags`), no other branches (`push.default=matching`), and no submodules. With `push.recurseSubmodules` set to `on-demand` or `only`, or with `submodule.recurse`, Git only checks that the submodule commits are published already, and the push stops if they are not. If the push goes to another address than the fetch, or to several, the preview names them all, with passwords masked. During a confirmed publication, RepoConductor masks credentials from that repository’s confirmed addresses in Git diagnostics before retaining the output.

### Which repositories are left out

| Repository | Result |
|---|---|
| Unresolved conflicts, or an unfinished merge, rebase, cherry-pick, revert, `git am` or bisect, also after you resolved the conflicts | refused; finish or abort it yourself |
| State cannot be read, or the directory is not a repository of its own | refused |
| Detached `HEAD`, no commit yet, no upstream, or an upstream that is local or gone | skipped |
| Behind its upstream, as last fetched | skipped; pull first |
| Git would push the branch somewhere other than its upstream, or the remote is a mirror | skipped |
| In sync, with no changes | nothing to do |

RepoConductor never sets an upstream or picks a remote for you.

### Before you confirm

- Each repository is checked again when its turn comes. If it no longer matches the preview, it is refused. The check compares paths and kinds of change. If you edit a listed file after the preview, the newer content is committed. An edit to another tracked file after this check can still get into the commit. In that case this run does not push the commit.
- Existing local commits are counted, not listed.
- Before the push, the new commit is compared with the preview. If a hook added a file, or another program committed in between, the commit stays local and the report says why. The next Commit & Push offers it as an existing commit.
- Git does not mark a `git merge --squash`, `git cherry-pick --no-commit` or `git stash pop` as an operation in progress. Once their conflicts are resolved, they are changes like any other.
- "Upstream" means its state at the last fetch. If the branch was deleted on the remote since then, the push creates it again.
- If a push fails, the commit is kept. The remote, or some of several push addresses, may have been updated anyway, even if the report says 0 commits ahead. [Check before you repeat it](#when-an-action-fails).
- If a commit fails, for example because a hook rejects it, RepoConductor tries to take the untracked files that it had added out of the index again. The report names those that are still staged or may be. Whatever your own hooks changed is not undone.
- Hooks and signing programs started by Commit & Push have no terminal, and RepoConductor does not pass on `GPG_TTY`, which would name yours. A signing key with a passphrase needs an agent. An agent that remembers your terminal from earlier can still ask there. See [Signing commits](#signing-commits).
- If Git fails and something it started may still be running two seconds later, RepoConductor reports what it knows about each repository and ends. A hook that leaves a job in the background can cause that. See [RepoConductor stops here](#repoconductor-stops-here).
- If something else moves `HEAD` while a commit fails, nothing is taken back. The report names untracked files that RepoConductor had added and that may still be staged.
- If you interrupt RepoConductor during the run, there is no report, and whatever Git had finished stays. Untracked files you had included may remain staged. The next preview lists them as added. RepoConductor gives Git time to release its locks before escalating. Git may leave a lock if it has to be stopped forcibly.
- On Linux in a locale without UTF-8, a repository whose branch or remote name is not plain ASCII is refused.
- On Linux, `y` and `u` count only after the terminal has replied that it received the question. If no reply comes within 10 seconds, or the size of the terminal is unknown or tiny, Commit & Push refuses to publish. So it cannot be used in a terminal that does not answer cursor position requests, or from a script that only sends keys. The reply does not mean that you have read the question. After a refusal or Ctrl-C, a late reply can appear as text such as `^[[12;40R` at the next prompt.

## Signing in

RepoConductor runs Git without a terminal for Fetch, Pull, Switch, Commit & Push and every status, even with `--jobs 1`. Git therefore cannot ask you for a password or a passphrase, or whether to trust a new SSH host. Set up the answer beforehand:

- For HTTPS, use a Git credential helper that already has the credentials or can get them by itself.
- For SSH, load the key into an agent and connect to the host once in a shell, so that its key is known.
- For signed commits, see [Signing commits](#signing-commits).

Git keeps using your settings, including `core.sshCommand`, `GIT_SSH_COMMAND`, `GIT_SSH` and your credential helpers. Where Git would run the default SSH client, RepoConductor adds `BatchMode=yes`, so that it fails instead of asking. It leaves your own SSH command or variant alone. Helpers and agents are programs of their own and can still open a window.

Try fetching from a shell with prompts disabled. Omit the SSH override if you use a command of your own.

```bash
GIT_TERMINAL_PROMPT=0 GIT_ASKPASS= GIT_SSH_COMMAND='ssh -oBatchMode=yes' git fetch
```

A hook or helper can still use your shell’s terminal during this check. Fetching updates your local copies of the remote branches.

If you need to type a response, run Git in a shell or use the lazygit action.

### HTTPS in the archive

The [archive’s Git](installation.md#git-in-the-archive) uses Apple’s system libcurl on macOS and a private libcurl with GnuTLS on Linux. Available TLS backends, ciphers and certificate stores can differ from those of Git in your shell.

- On macOS, the system library determines the choices. On the Mac used for development, libcurl accepted `openssl` and `secure-transport` and reported `/etc/ssl/cert.pem` as its default CA file. The active backend can also use Apple’s trust services.
- The Linux archive build targets `gnutls` and the system CA bundle at `/etc/ssl/certs/ca-certificates.crt`. A distribution that stores its certificates elsewhere may require an explicit CA file.

If Git reports `Unsupported SSL backend`, check [`http.sslBackend`](https://git-scm.com/docs/git-config), including settings for the remote’s URL. An explicit `openssl` choice cannot select GnuTLS. RepoConductor leaves the setting in place. The separate [`CURL_SSL_BACKEND` environment preference](https://curl.se/libcurl/c/libcurl-env.html) only chooses among backends in a multi-backend build. An unavailable preference can leave libcurl using its default.

To supply a trusted CA file, use `http.sslCAInfo` or `GIT_SSL_CAINFO`. For a certificate directory, use `http.sslCAPath` or `GIT_SSL_CAPATH` where the backend supports it. The environment values override the corresponding Git settings. Keep certificate verification enabled.

On Linux, the archive supports PKCS#11 through p11-kit. Supply the module and credentials your site requires. The archive omits GnuTLS’s TPM and TPM2 integrations for HTTPS.

### SSH in the archive

The [v2 archive](installation.md#git-in-the-archive) uses portable OpenSSH by default. Vendor-specific settings such as Apple’s `UseKeychain` can cause it to reject your SSH configuration. RepoConductor leaves your settings alone and won’t switch clients automatically.

To select Apple’s client for one session on macOS, run

```bash
GIT_SSH_COMMAND='/usr/bin/ssh -oBatchMode=yes' repoconductor
```

This requires Apple’s client at that path. The command applies to every repository in the session, including submodules, and takes precedence over `core.sshCommand`. For a choice specific to a repository, use its `core.sshCommand` setting instead.

The archive client uses its **internal** FIDO security key provider by default. Setting `SSH_SK_PROVIDER` alone doesn’t select a different one. To use the provider named by that variable, set `SecurityKeyProvider $SSH_SK_PROVIDER` in the relevant host section of your SSH configuration. You can also name an installed provider directly. Your token or agent still needs to be available.

GSSAPI authentication and credential delegation are off unless configured. GSSAPI needs a working ticket service and credentials. Host-based authentication needs an administrator-configured host identity and a compatible system `ssh-keysign`. Configuration checks alone cannot establish that a server will accept your credentials.

### Kerberos in the Linux archives

The Linux builds support GSSAPI, SPNEGO, native Kerberos SPAKE and the FILE, DIR, MEMORY, KCM and KEYRING credential caches. You still need access to your ticket service and a usable cache.

If your site reaches its Kerberos key distribution center only through an HTTPS proxy, Git may fail to get a service ticket even after you’ve signed in. The archive omits the Kerberos HTTPS proxy module (`k5tls`). This affects ticket requests independently of HTTPS connections to Git remotes. The Linux archives also omit PKINIT and the extra SPAKE groups that require OpenSSL. Source and Nix builds use their own Git installation’s capabilities.

### Submodules and hooks

A Fetch or Pull can go on to submodules, even without a setting that says so. That includes submodules inside others and those you have deinitialized. They inherit the same environment. An SSH command set there would override their own commands. RepoConductor therefore looks at the settings of every submodule that Git can contact. If one of them has an SSH command or variant of its own, nothing is added for the whole job. The other repositories in it then use `ssh` without `BatchMode`, but still without a terminal. With `submodule.recurse=true` the same applies if the working tree contains a repository that is not a submodule yet, because a new commit could make it one.

Hooks get this environment too. If RepoConductor has added `BatchMode=yes`, `GIT_SSH_COMMAND` is set, and a hook that runs Git in another repository uses it there instead of that repository's own command. A hook that needs something else can unset the variable.

### Signing commits

If you have set up Git to sign commits, Commit & Push signs them too, but `gpg` cannot count on asking you. Unlock the key in your agent beforehand, or use a `pinentry` that opens a window of its own. If the key cannot be used, there is no commit and the report shows what the signing program said.

`gpg` learns from `GPG_TTY` which terminal to ask on. RepoConductor does not pass on `GPG_TTY`, `SSH_TTY` and `TTY`, nor another variable whose whole value is a numbered terminal device such as `/dev/ttys001` or `/dev/pts/3`. It does not recognize other names for a terminal, such as a link or a name inside a longer value. Variables that start with `GIT_` are not part of this rule. Those for prompts, for tracing and for choosing a repository have rules of their own.

RepoConductor has no say in what an agent already knows. `gpg-agent` can remember a terminal from earlier and ask there, even if you are now using it for the dashboard. A program can also look for a terminal by itself. If a question for a passphrase appears on the dashboard, do not answer it there. Leave RepoConductor and make the commit in a shell.

Manual and lazygit still get these variables.

### Settings that are refused

Some settings tell Git to prompt. In that case the built-in Git action does not start. The report says which kind of setting it is and does not show its value.

| Reported as | What to look for |
|---|---|
| `GIT_TERMINAL_PROMPT` | It is set to `1` or another value that turns it on. |
| `Git askpass` | `GIT_ASKPASS` or `core.askPass` names a program. |
| `SSH askpass` | `SSH_ASKPASS_REQUIRE` is `force` or `prefer`. `SSH_ASKPASS` alone is fine. It is not used. |
| `The credential helper configuration` | `GCM_INTERACTIVE` or `credential.interactive` turns prompts on. |
| `The SSH command` | It contains `BatchMode=no`, `-t` or `RequestTTY=yes`. |

If the report says `A submodule:` first, the setting belongs to a submodule that Git could contact. RepoConductor cannot tell before a Fetch whether Git will do so. These settings of the selected repository keep Git away:

- `fetch.recurseSubmodules=false` for all submodules. With `submodule.recurse=true` a Pull updates them anyway.
- `submodule.<name>.fetchRecurseSubmodules=false` for one of them, if neither of the other two is set. In `.gitmodules` it does not help, because Git goes by the file in the commit that it fetches.

If Git cannot read a submodule’s settings, that stops the job only if Git could contact it. An [excluded store](discovery.md#why-an-allowed-action-can-stop) can also affect the safety checks. If RepoConductor needs to enter that store to check for overlapping writes, the action stops even when the submodule is inactive.

Some editors set `GIT_ASKPASS` in their terminals. An empty value switches it off for one run, and `core.askPass` with it:

```bash
GIT_ASKPASS= repoconductor
```

Built-in Git actions are also refused while Git tracing is on, for example through `GIT_TRACE`, `GIT_CURL_VERBOSE` or `trace2.eventTarget`, because a trace can contain credentials. The report then says that tracing is on, but not which setting does it. Settings that only shape a trace, such as `GIT_TRACE2_BRIEF`, do not count. A status still runs, with tracing off.

In Git's output RepoConductor hides the passwords, queries and fragments of addresses. It cannot recognize every secret that a hook or another program writes, so read a report before you share it.

### Cannot isolate inherited terminal descriptors

A program hands its open files on to the programs that it starts, and one of them can be another copy of your terminal. RepoConductor closes these copies for Git and for Manual, but only up to the limit for open files that `ulimit -Sn` shows. If there is no limit, or one above 2147483647, it does not count on that. As long as there is no such copy, everything works as usual. If there is one that Git or Manual could get, nothing is started and the report shows this message. Close the copy in the shell from which you start RepoConductor, or give that shell a finite soft limit above the number of the copy.

A high limit takes time, because the numbers below it are closed one by one whenever Git is started. On one Mac a refresh needed about 50 ms for each Git command with a limit of 1024 or 65536, about 150 ms with 1048576 and about 430 ms with 4194304. Higher limits have not been measured.

## What runs at the same time

`--jobs` limits how many repositories can run at once. Within a built-in Git action, jobs that could write to the same local Git data take turns. This includes

- worktrees of one repository
- a repository and the submodules whose data it can update
- a repository that publishes into another selected repository on the same machine

A row marked `wait` doesn’t use a slot. Other jobs can start while it waits. Worktrees of one repository keep the order of the list. A job that needs two repositories waits until both are free, so a later row can start first. Two clones of the same project are independent, even if they have the same name and remote.

If RepoConductor cannot tell what a job could write to, it does not start that job. A link or an unfinished submodule directory in `.git/modules` is such a case. Ordinary files that other programs leave there, such as `.DS_Store`, are not.

This holds within one action in one window. A second RepoConductor, an editor, Git in a shell and other people who push to the same server are not taken into account. A repository that receives a push can also continue its own maintenance in the background.

`--jobs` limits repositories, not connections. RepoConductor sets no time limit for a server that stops answering. Press Ctrl-C to end such a run.

## When something changes meanwhile

A built-in Git action keeps to the directories that were selected when it began. Before it writes, RepoConductor compares what Git's answers were based on:

- Each built-in Git action checks the directory, its `.git`, which branch is checked out, operations in progress, the Git settings and the files in which Git packs branches and tags. Fetch, Pull and Switch also check again which submodules they could write to, and the settings of those that Git can contact.
- Commit & Push also checks where the branch and its upstream point and which addresses the push goes to. Before it adds files or commits, it checks the index as well. The push itself does not depend on the index.

With discovery exclusions active, a required check in an excluded repository or store stops the job. RepoConductor checks the selection again after waiting for a slot and before launching each command. A changed link can also prevent it from checking an included settings file, a local receiver or a file it must read or stage.

If something has changed, that job stops and the report says why. Start the action again to look afresh. Even an unrelated edit to a file included by Git, or to your user or system settings, can stop a job at this point.

RepoConductor does not see a change after its last check, or one that is undone between two checks. It compares the identity, size and times of these files, as an ordinary local file system reports them. If a file is changed in place within one tick of the file system's clock and keeps its size, it can look unchanged.

For the files in your working tree, Git's comparison is the last question before Commit & Push writes. An edit to a tracked file after that look, even just before Git starts to commit, can still get into the commit. If it adds a path or a kind of change that you did not confirm, this run does not push the commit, and the report names the path. A later Commit & Push offers it as an existing commit.

## When an action fails

RepoConductor never retries or forces a push. It leaves completed work in place with one exception. If a commit fails and `HEAD` hasn’t moved, it tries to unstage the untracked files it added. If `HEAD` has moved, it leaves the index alone. It doesn’t undo a hook’s changes.

The report says how far each repository got:

| Report | What you know |
|---|---|
| `Publication not started`, `Not started`, `Could not start` | The requested operation did not start. Other jobs or configured programs may have run. |
| `commit not created` | This job made no commit. Files it had added and that are still staged are listed. |
| `committed …, but NOT pushed` | The commit is in your local repository, and this run did not push it. |
| `push failed, remote state unknown` | The remote may have been updated, or some of several addresses. |
| `may still be staged`, `unclear`, `unknown` | RepoConductor could not find out. Look at the repository yourself. |

Being 0 commits ahead does not prove that every address was updated. After a failed push, first make sure that nothing is still writing to the repository. Then check before you repeat it:

```bash
git fetch
git status
```

`git fetch` changes your local copies of the remote branches, and `git status` compares with those.

If you push to several addresses, look at each one. **Outside RepoConductor nothing is hidden.** The first command below prints your push addresses with any password or token in them, so run it only where nobody else can read or record the output. `origin` and `main` stand for your remote and branch:

```bash
git remote get-url --push --all origin
git ls-remote origin refs/heads/main
```

Compare the second answer with the commit you meant to push. `git ls-remote origin` asks the address that `origin` fetches from, which need not be one of the push addresses. For another destination, use the name of a remote that points to it, or an address without credentials. Do not type an address with a password, because the shell keeps it in its history.

### RepoConductor stops here

When RepoConductor reports `RepoConductor stops here`, it prints what it knows about each repository to stderr and exits with status 1. This can happen if it loses track of a child process or encounters a terminal problem. The Journal ends with the session.

- Git failed, and something it had started was still running two seconds later, or RepoConductor could not find out whether anything was. Such a process may still be writing, so RepoConductor starts no other job and interrupts the running ones. It leaves the process alone. A hook that starts a job in the background can cause this. In a test, so did a push that had just started the `credential-cache` daemon and was then rejected. The daemon kept working, and with the daemon already running a rejected push was an ordinary failure.
- RepoConductor could no longer draw on the terminal or restore its settings.

Before you do anything else, make sure that nothing is still writing to the repositories that the report names. Then check their state and start RepoConductor again.

### After Ctrl-C

During a Git job, RepoConductor gives Git two seconds to clean up before escalating. An interrupted session can end without a report. Whatever Git had finished stays, and files that Commit & Push had added can still be staged. Run `git status` in the repositories that were at work. If Git complains about `index.lock`, make sure that no Git is running there before you remove the file.

See [terminal recovery](../README.md#if-the-terminal-stops-echoing) if an external signal left echo or line input off.

## What has not been tested

The tests use local repositories, made-up credentials and stand-ins for a helper, an agent and a signing program. The real `gpg` and its agent, real HTTPS and SSH servers, their limits on connections, and connections that hang have not been tested with this version. The checks described here assume an ordinary local file system.
