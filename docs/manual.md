# Manual commands and the Journal

Run one shell command in each selected repository and read the results with `j`.

## Run a command

1. Filter the [dashboard](status.md#filters) and press `a`. Check the selected count. It includes rows beyond the screen.
2. Press `m` and wait for `Command:`. Enter one line, for example `pwd`. An empty line cancels. If no repositories are selected, nothing runs. Neither case adds a Journal entry.
3. Check the summary, the Job column and any failure reports. Press `j` for the latest invocation, `n` and `p` for pages, and `j` again to return. Press `d` to switch directly to Details.

RepoConductor sends the exact line to the shell, including spaces, quotes, pipelines and redirects. A command named `update` or `lazygit` still goes through the shell. Jobs can run concurrently up to the job limit. Each receives EOF on standard input and has no controlling terminal. For an editor or a prompt, use a separate shell or the interactive lazygit action.

The selected paths stay fixed. After a wait, [exclusions](discovery.md) or a tag ownership check can still prevent a command from starting. A background process can outlive its shell and lose its output pipes. Refresh doesn’t wait for background work.

## Read the results

The newest invocation comes first. Repositories appear in scan order regardless of when each command finished. Look for the dashboard reference `[#N]`, the selected path and the outcome. When available, elapsed time runs from worker start through capture, in milliseconds. That interval can include a wait to launch.

Standard output and standard error appear separately in their own order. Terminal controls and undecodable bytes are escaped.

Read the marker after the stream name. A `|` introduces command output and a `!` introduces a Journal note. For example, `stdout | (empty)` means the command printed `(empty)`. With `stdout ! (empty)`, the command wrote nothing to that stream. The same markers apply to `stderr`.

A `+` immediately after either marker means the previous line continues here. At widths of 5 to 12 columns, `o` and `e` stand for standard output and standard error. Widen the terminal if there’s no room for the results.

A nonzero exit, a signal, a refusal before launch and a failure to start mean different things. If the batch has to stop, a job can be interrupted, left unstarted or have an unknown outcome. RepoConductor doesn’t fill in missing output or run the command again.

- **Output truncated** means some bytes fell outside the capture limit. The Journal marks the gap and identifies sampled lines, which can overlap fragments at the edges. A `[line middle omitted]` note marks a gap inside a sample.
- **Capture incomplete** means a pipe remained open after the command ended or the reader failed. An exit status of zero still counts as a successful exit. Check the warning before relying on the output.
- **Output omitted by Journal limit** means the invocation filled its shared budget. Every target still appears.

Successful output appears only in the Journal, even with `--debug`. Details retains bounded failure diagnostics and capture warnings for each path. A later action on that path replaces its result. A filter change, a successful status refresh or eviction from the Journal won’t clear the failure. A failed refresh can coexist with a successful Manual command.

## Limits and privacy

The Journal keeps the last **three** invocations in memory. The fourth replaces the first, including its results. Each entry displays up to **4 KiB** of command text. Shortening the display doesn’t change what the shell runs.

Each stream can retain up to 15,360 bytes from the beginning, end and sampled lines. All streams in one invocation share **4 MiB** before escaping. When necessary, they share the space equally, with unused space going to longer streams. Ties follow scan order, standard output first. Identities, outcomes and separately retained problems use additional memory.

**Commands, output, the screen and terminal scrollback can contain secrets.** Manual passes your environment through and doesn’t apply the built-in Git masking rules to your output. RepoConductor writes no Journal file. Your shell command can still write files, and closing the dashboard won’t erase scrollback. Ctrl-C or process exit can end the session without a report. [Check interrupted work](git-actions.md#after-ctrl-c) before repeating it.
