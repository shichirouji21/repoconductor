# Running Git in many repositories

This page covers how the built-in actions sign in, which of them wait for each other, and what to check when one fails or is interrupted. The keys are in the [README](../README.md#actions).

## Signing in

RepoConductor runs Git without a terminal for Fetch, Pull, Switch, Commit & Push and every status, even with `--jobs 1`. Git therefore cannot ask you for a password or a passphrase, or whether to trust a new SSH host. Set up the answer beforehand:

- For HTTPS, use a Git credential helper that already has the credentials or can get them by itself.
- For SSH, load the key into an agent and connect to the host once in a shell, so that its key is known.
- For signed commits, let the signing program use its own agent.

Git keeps using your settings, including `core.sshCommand`, `GIT_SSH_COMMAND` and your credential helpers. If you have not chosen an SSH command, it uses `ssh -oBatchMode=yes`, which fails instead of asking. A helper can still open a window of its own.

You can try in a shell whether a repository works without prompts. Leave out the SSH part if you use a command of your own:

```bash
GIT_TERMINAL_PROMPT=0 GIT_ASKPASS= GIT_SSH_COMMAND='ssh -oBatchMode=yes' git fetch
```

Where you do have to type something, run Git in a shell or use the lazygit action.

### Settings that are refused

Some settings tell Git to ask. An action then does not start, and the report names the setting but not its value.

| Reported as | What to look for |
|---|---|
| `GIT_TERMINAL_PROMPT` | It is set to `1` or another value that turns it on. |
| `Git askpass` | `GIT_ASKPASS` or `core.askPass` names a program. |
| `SSH askpass` | `SSH_ASKPASS_REQUIRE` is `force` or `prefer`. `SSH_ASKPASS` alone is fine. It is not used. |
| `The credential helper configuration` | `GCM_INTERACTIVE` or `credential.interactive` turns prompts on. |
| `The SSH command` | It contains `BatchMode=no`, `-t` or `RequestTTY=yes`. |

Some editors set `GIT_ASKPASS` in their terminals. An empty value switches it off for one run, and `core.askPass` with it:

```bash
GIT_ASKPASS= repoconductor
```

Actions are also refused while Git tracing is on, for example through `GIT_TRACE`, `GIT_CURL_VERBOSE` or `trace2.eventTarget`, because a trace can contain credentials. A status still runs, with tracing off.

In Git's output RepoConductor hides the passwords, queries and fragments of addresses. It cannot recognize every secret that a hook or another program writes, so read a report before you share it.

## What runs at the same time

`--jobs` sets how many repositories are worked on at once. Jobs that could write to the same local Git data take turns, in the order of the list:

- worktrees of one repository
- a repository and the submodules whose data it can update
- a repository that publishes into another selected repository on the same machine

A row that has to wait shows `wait` and does not count as one of the jobs, so other repositories go on. Two clones of the same project are independent, even if they have the same name and remote.

If RepoConductor cannot tell what a job could write to, it does not start that job.

Taking turns works within one action in one window. A second RepoConductor, an editor, Git in a shell and other people who push to the same server are not taken into account. A repository that receives a push can also continue its own maintenance in the background.

`--jobs` limits repositories, not connections. RepoConductor sets no time limit for a server that stops answering. Press Ctrl-C to end such a run.

## When something changes meanwhile

An action keeps to the directories that were selected when it began. Before each write RepoConductor checks that the directory, its `.git`, the branch and its upstream, the settings and the push addresses are still what they were when Git was asked. For a commit this includes the index. If one of them has changed, that repository is refused and the report says why. Start the action again to look afresh.

The settings include files that your Git configuration includes and those of your account and system. An unrelated edit of one of them at that moment can therefore also stop a job.

RepoConductor does not see a change after its last check, or one that is undone between two checks.

Commit & Push compares the files right before the commit, but then Git collects the changes to tracked files itself. An edit at that moment can still get into the commit. If it adds a path or a kind of change that you did not confirm, the commit stays on your machine and the report names the path. A later Commit & Push offers it as an existing commit.

## When an action fails

RepoConductor never undoes a step, tries again or forces a push. The report says how far each repository got:

| Report | What you know |
|---|---|
| `Not started` | Nothing was changed. |
| `commit not created` | There is no new commit. Added files that are still staged are listed. |
| `committed …, but NOT pushed` | The commit is only on your machine. |
| `push failed, remote state unknown` | The remote may have been updated, or some of several addresses. |
| `may still be staged`, `unclear`, `unknown` | The state could not be read. Look at the repository yourself. |

Being 0 commits ahead does not prove that every address was updated. After a failed push, check before you repeat it:

```bash
git fetch
git status
```

If you push to several addresses, list them and ask each one. Compare the answer with `git rev-parse HEAD`:

```bash
git remote get-url --push --all origin
git ls-remote origin refs/heads/main
```

With `origin`, `git ls-remote` asks the address that Git fetches from. Write another address in its place to ask that one.

### RepoConductor stops here

RepoConductor can end by itself, with exit status 1. It then prints what it knows about each repository to stderr. This has one of two causes:

- Git failed, and something it had started was still running two seconds later. That process may still be writing, so RepoConductor starts no other job and interrupts the running ones. It leaves the process alone. A hook that starts a job in the background can cause this. So can a push that starts the `credential-cache` daemon and is then rejected. The daemon keeps working, and from then on a rejected push is an ordinary failure.
- RepoConductor could no longer draw on the terminal or restore its settings.

Check the repositories that the report names, then start RepoConductor again.

### After Ctrl-C

RepoConductor gives Git two seconds to clean up, then stops it. There is no report. Whatever Git had finished stays, and files that Commit & Push had added can still be staged. Run `git status` in the repositories that were at work. If Git complains about `index.lock`, make sure that no Git is running there before you remove the file.

## What has not been tested

The tests use local repositories, made-up credentials and stand-ins for a helper and an agent. Real HTTPS and SSH servers, their limits on connections, and connections that hang have not been tested with this version. The checks described here assume an ordinary local file system.
