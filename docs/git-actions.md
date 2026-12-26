# Running Git in many repositories

This page covers how the built-in actions sign in, which of them wait for each other, and what to check when one fails or is interrupted. The keys are in the [README](../README.md#actions).

## Signing in

RepoConductor runs Git without a terminal for Fetch, Pull, Switch, Commit & Push and every status, even with `--jobs 1`. Git therefore cannot ask you for a password or a passphrase, or whether to trust a new SSH host. Set up the answer beforehand:

- For HTTPS, use a Git credential helper that already has the credentials or can get them by itself.
- For SSH, load the key into an agent and connect to the host once in a shell, so that its key is known.
- For signed commits, see [Signing commits](#signing-commits).

Git keeps using your settings, including `core.sshCommand`, `GIT_SSH_COMMAND` and your credential helpers. Where Git would run the plain `ssh`, RepoConductor adds `BatchMode=yes`, so that it fails instead of asking. It leaves an SSH command or variant of your own as it is. Helpers and agents are programs of their own and can still open a window.

A shell can give you a hint whether a repository works without prompts. Leave out the SSH part if you use a command of your own:

```bash
GIT_TERMINAL_PROMPT=0 GIT_ASKPASS= GIT_SSH_COMMAND='ssh -oBatchMode=yes' git fetch
```

This is not the same test, because a helper or a hook still has a terminal in your shell. The command also fetches, which updates your local copies of the remote branches.

Where you do have to type something, run Git in a shell or use the lazygit action.

### Submodules and hooks

A Fetch or Pull can go on to submodules, even without a setting that says so. That includes submodules inside others and those you have deinitialized. Git gives them the same environment, so an SSH command in it would replace their own. RepoConductor therefore looks at the settings of every submodule that Git can contact. If one of them has an SSH command or variant of its own, nothing is added for the whole job. The other repositories in it then use `ssh` without `BatchMode`, but still without a terminal. With `submodule.recurse=true` the same applies if the working tree contains a repository that is not a submodule yet, because a new commit could make it one.

Hooks get this environment too. If RepoConductor has added `BatchMode=yes`, `GIT_SSH_COMMAND` is set, and a hook that runs Git in another repository uses it there instead of that repository's own command. A hook that needs something else can unset the variable.

### Signing commits

If you have set up Git to sign commits, Commit & Push signs them too, but `gpg` cannot count on asking you. Unlock the key in your agent beforehand, or use a `pinentry` that opens a window of its own. If the key cannot be used, there is no commit and the report shows what the signing program said.

`gpg` learns from `GPG_TTY` which terminal to ask on. RepoConductor does not pass on `GPG_TTY`, `SSH_TTY` and `TTY`, nor another variable whose whole value is a numbered terminal device such as `/dev/ttys001` or `/dev/pts/3`. It does not recognize other names for a terminal, such as a link or a name inside a longer value. Variables that start with `GIT_` are not part of this rule. Those for prompts, for tracing and for choosing a repository have rules of their own.

RepoConductor has no say in what an agent already knows. `gpg-agent` can remember a terminal from earlier and ask there, even if you are now using it for the dashboard. A program can also look for a terminal by itself. If a question for a passphrase appears on the dashboard, do not answer it there. Leave RepoConductor and make the commit in a shell.

Manual and lazygit still get these variables.

### Settings that are refused

Some settings tell Git to ask. An action then does not start. The report says which kind of setting it is and does not show its value.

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

The same goes for a submodule whose settings Git cannot read. It stops the job only if Git could go there.

Some editors set `GIT_ASKPASS` in their terminals. An empty value switches it off for one run, and `core.askPass` with it:

```bash
GIT_ASKPASS= repoconductor
```

Actions are also refused while Git tracing is on, for example through `GIT_TRACE`, `GIT_CURL_VERBOSE` or `trace2.eventTarget`, because a trace can contain credentials. The report then says that tracing is on, but not which setting does it. Settings that only shape a trace, such as `GIT_TRACE2_BRIEF`, do not count. A status still runs, with tracing off.

In Git's output RepoConductor hides the passwords, queries and fragments of addresses. It cannot recognize every secret that a hook or another program writes, so read a report before you share it.

### Cannot isolate inherited terminal descriptors

A program hands its open files on to the programs that it starts, and one of them can be another copy of your terminal. RepoConductor closes these copies for Git and for Manual, but only up to the limit for open files that `ulimit -Sn` shows. If there is no limit, or one above 2147483647, it does not count on that. As long as there is no such copy, everything works as usual. If there is one that Git or Manual could get, nothing is started and the report shows this message. Close the copy in the shell from which you start RepoConductor, or give that shell a finite soft limit above the number of the copy.

A high limit takes time, because the numbers below it are closed one by one whenever Git is started. On one Mac a refresh needed about 50 ms for each Git command with a limit of 1024 or 65536, about 150 ms with 1048576 and about 430 ms with 4194304. Higher limits have not been measured.

## What runs at the same time

`--jobs` sets how many repositories are worked on at once. Jobs that could write to the same local Git data never run together:

- worktrees of one repository
- a repository and the submodules whose data it can update
- a repository that publishes into another selected repository on the same machine

A row that has to wait shows `wait` and does not count as one of the jobs, so other repositories go on. Worktrees of one repository keep the order of the list. Otherwise a later row can start first: a job that needs two repositories waits until both are free. Two clones of the same project are independent, even if they have the same name and remote.

If RepoConductor cannot tell what a job could write to, it does not start that job. A link or an unfinished submodule directory in `.git/modules` is such a case. Ordinary files that other programs leave there, such as `.DS_Store`, are not.

This holds within one action in one window. A second RepoConductor, an editor, Git in a shell and other people who push to the same server are not taken into account. A repository that receives a push can also continue its own maintenance in the background.

`--jobs` limits repositories, not connections. RepoConductor sets no time limit for a server that stops answering. Press Ctrl-C to end such a run.

## When something changes meanwhile

An action keeps to the directories that were selected when it began. Before it writes, RepoConductor compares what Git's answers were based on:

- Every action checks the directory, its `.git`, which branch is checked out, operations in progress, the Git settings and the files in which Git packs branches and tags. Fetch, Pull and Switch also check again which submodules they could write to, and the settings of those that Git can contact.
- Commit & Push also checks where the branch and its upstream point and which addresses the push goes to. Before it adds files or commits, it checks the index as well. The push itself does not depend on the index.

If something has changed, that job stops and the report says why. Start the action again to look afresh. The settings include files that your Git configuration includes and those of your account and system, so an unrelated edit of one of them at that moment can stop a job too.

RepoConductor does not see a change after its last check, or one that is undone between two checks. It compares the identity, size and times of these files, as an ordinary local file system reports them. If a file is changed in place within one tick of the file system's clock and keeps its size, it can look unchanged.

For the files in your working tree, Git's comparison is the last question before Commit & Push writes. An edit to a tracked file after that look, even just before Git starts to commit, can still get into the commit. If it adds a path or a kind of change that you did not confirm, this run does not push the commit, and the report names the path. A later Commit & Push offers it as an existing commit.

## When an action fails

RepoConductor does not roll back, try again or force a push. There is one step it does take back if it can: if a commit fails and `HEAD` has not moved, it tries to take the untracked files that it had added itself out of the index. If `HEAD` has moved, it leaves them. What a hook changed stays.

The report says how far each repository got:

| Report | What you know |
|---|---|
| `Not started`, `Could not start` | This job changed nothing. Another job or program may have. |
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

RepoConductor can end by itself, with exit status 1. It then prints what it knows about each repository to stderr. This has one of two causes:

- Git failed, and something it had started was still running two seconds later, or RepoConductor could not find out whether anything was. Such a process may still be writing, so RepoConductor starts no other job and interrupts the running ones. It leaves the process alone. A hook that starts a job in the background can cause this. In a test, so did a push that had just started the `credential-cache` daemon and was then rejected. The daemon kept working, and with the daemon already running a rejected push was an ordinary failure.
- RepoConductor could no longer draw on the terminal or restore its settings.

Before you do anything else, make sure that nothing is still writing to the repositories that the report names. Then check their state and start RepoConductor again.

### After Ctrl-C

RepoConductor gives Git two seconds to clean up, then stops it. There is no report. Whatever Git had finished stays, and files that Commit & Push had added can still be staged. Run `git status` in the repositories that were at work. If Git complains about `index.lock`, make sure that no Git is running there before you remove the file.

## What has not been tested

The tests use local repositories, made-up credentials and stand-ins for a helper, an agent and a signing program. The real `gpg` and its agent, real HTTPS and SSH servers, their limits on connections, and connections that hang have not been tested with this version. The checks described here assume an ordinary local file system.
