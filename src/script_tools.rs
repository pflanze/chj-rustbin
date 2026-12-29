use std::{
    borrow::Cow,
    ffi::OsStr,
    fmt::{Arguments, Debug},
    fs::{DirEntry, File},
    io::{Read, StderrLock, Write, stderr},
    ops::{Deref, DerefMut},
    os::unix::process::ExitStatusExt,
    path::{Path, PathBuf},
    process::{Child, Command, Output, Stdio},
    sync::{Arc, MutexGuard},
};

use anyhow::{Context, Result, anyhow, bail};

use bstr::BString;
use cj_path_util::{
    path_util::AppendToPath,
    temp_file::{Permissions, unbuffered_temp_file_for},
};
pub use glob::Pattern;
use maybe_expand_tilde::{MaybeExpandTilde, let_path_expand_tilde};
use nix::sys::signal::Signal::SIGPIPE;

use crate::{
    io::unix::{file_with_debug::FileWithDebug, sync_fs::SyncFs},
    io_utils::{broken_pipe_to_exit::DEFAULT_EXIT_CODE, copy_file::copy_file},
    util::{
        display_vec::DisplayItems,
        into_iterator_with_bottom::IntoIteratorWithBottom,
    },
    utillib::into_arc_path::IntoArcPath,
};

#[derive(Debug, Clone, Default)]
pub struct ScriptContext {
    /// Whether to show a trace in the style of `set -x` in bash, and
    /// the number of `+` characters shown (which is incremented by
    /// `set_cwd`). Initialize with 1 if you set it.
    pub x: Option<u8>,
    /// The current directory to use when resolving paths, instead of
    /// the actual current directoy of the running process; if this is
    /// a relative path, it is relative to the current directory of
    /// the process at the time of use!
    pub cwd: Option<Arc<Path>>,
    /// Redirection of output, if any; used as stdout and stderr for
    /// running commands, and returned by the `out` method.
    pub output: Option<FileWithDebug>,
}

pub enum OutLock<'t> {
    Stderr(StderrLock<'t>),
    File(MutexGuard<'t, File>),
}

impl<'t> Write for OutLock<'t> {
    fn write(&mut self, buf: &[u8]) -> std::io::Result<usize> {
        match self {
            OutLock::Stderr(stderr_lock) => stderr_lock.write(buf),
            OutLock::File(mutex_guard) => mutex_guard.write(buf),
        }
    }

    fn flush(&mut self) -> std::io::Result<()> {
        match self {
            OutLock::Stderr(stderr_lock) => stderr_lock.flush(),
            OutLock::File(mutex_guard) => mutex_guard.flush(),
        }
    }
}

impl ScriptContext {
    fn pluses(&self) -> Option<&'static str> {
        const PLUSES: &str = "+++++++++++++++++++++++++++++++++++++++++++++++++++++++++\
                              +++++++++++++++++++++++++++++++++++++++++++++++++++++++++\
                              +++++++++++++++++++++++++++++++++++++++++++++++++++++++++\
                              +++++++++++++++++++++++++++++++++++++++++++++++++++++++++\
                              +++++++++++++++++++++++++++";
        const {
            assert!(PLUSES.len() == 255);
        }
        self.x.map(|n: u8| &PLUSES[0..(n as usize)])
    }

    /// Return a locked output filehandle to either self.output, or if
    /// unset, stderr. Note that this filehandle is unbuffered.
    pub fn out(&self) -> OutLock<'_> {
        if let Some(o) = self.output.as_ref() {
            OutLock::File(o.lock())
        } else {
            OutLock::Stderr(stderr().lock())
        }
    }

    /// Write a log message to `self.out()`
    ///
    /// Use as in `ctx.log(format_args!("..."))?` [XX? or
    /// `script_log!(ctx, "...")?`].
    ///
    /// Writes a timestamp.
    pub fn log(&self, args: Arguments) -> Result<(), std::io::Error> {
        let now = chrono::Utc::now();
        // self.out() isn't buffered, thus build a full message to
        // reduce writes:
        let message = format!("{now}\t{args}\n");
        let mut o = self.out();
        o.write_all(message.as_bytes())
    }

    /// Base `path` on `self.cwd` if defined
    ///
    /// If `self.cwd` is set and `path` is relative, add it to the
    /// former, otherwise leave unchanged
    pub fn resolve_path<'path>(&self, path: &'path Path) -> Cow<'path, Path> {
        if path.is_absolute() {
            path.into()
        } else if let Some(cwd) = &self.cwd {
            cwd.append(path).into()
        } else {
            path.into()
        }
    }

    /// Return a new instance with cwd changed to the given value
    pub fn set_cwd<P: IntoArcPath>(&self, cwd: P) -> Self {
        let this = Self {
            x: self.x.map(|x| x.saturating_add(1)),
            cwd: Some(cwd.into_arc_path()),
            output: self.output.clone(),
        };
        // Command invocations show the dir anyway, thus do not here, OK?
        // if let Some(pluses) = this.pluses() {
        //     eprintln!(
        //         "{pluses} cd {:?}",
        //         this.cwd.as_ref().expect("set above")
        //     );
        // }
        this
    }

    /// Return a new instance with cwd unset, meaning the process cwd
    /// is used as base instead.
    pub fn unset_cwd(&self) -> Self {
        Self {
            x: self.x,
            cwd: None,
            output: self.output.clone(),
        }
    }

    /// Mutating, and unlike for `set_cwd`, `path` is relative to the
    /// local cwd, not the process cwd, i.e. previous `cd` calls are
    /// effecting this one.
    pub fn cd<'t>(&mut self, path: impl MaybeExpandTilde<'t>) {
        let_path_expand_tilde!(path);
        if let Some(pluses) = self.pluses() {
            eprintln!("{pluses} cd {path:?}");
        }
        self.cwd = Some(self.resolve_path(&path).into());
    }

    /// Return a new instance with output changed to the given
    /// value. This leads to `out()` to return this and hence
    /// subsequent redirects and `log()` calls to go to this `out`
    /// instead of the previous one or the process `stderr()`
    /// filehandle.
    pub fn set_output<W>(&self, out: W) -> Self
    where
        FileWithDebug: From<W>,
    {
        Self {
            // Remain in same level, OK? More like `{ }` in bash, not
            // `( )`?
            x: self.x,
            cwd: self.cwd.clone(),
            output: Some(out.into()),
        }
    }

    /// Return a new instance with output unset, meaning the process
    /// `stderr()` filehandle is returned by `out()` and used for
    /// redirections and logging instead.
    pub fn unset_output(&self) -> Self {
        Self {
            x: self.x,
            cwd: self.cwd.clone(),
            output: None,
        }
    }

    pub fn cmd_redirs_acceptable<A>(
        &self,
        prog: &str,
        args: A,
        stdin: Option<File>,
        stdout: Option<File>,
        stderr: Option<File>,
        acceptable_exit_codes: &[i32],
    ) -> Result<i32>
    where
        for<'t> &'t A: IntoIteratorWithBottom<&'t OsStr>,
    {
        let mut cmd = Command::new(prog);
        cmd.args(args.into_iter_with_bottom());
        if let Some(path) = &self.cwd {
            cmd.current_dir(path);
        }
        if let Some(f) = stdin {
            cmd.stdin(f);
        }
        if let Some(f) = stdout {
            cmd.stdout(f);
        } else if let Some(o) = self.output.as_ref() {
            cmd.stdout(o.nonblocking_dup()?);
        }
        if let Some(f) = stderr {
            cmd.stderr(f);
        } else if let Some(o) = self.output.as_ref() {
            // Sadly it seems *impossible* to use the same fd for both
            // stdout and stderr! A strict limitation of the Command
            // API which requires owned `File` instances, and those
            // cannot share the same `fd`, but can only be
            // `dup`s. Dunno if that is a sane API.
            cmd.stderr(o.nonblocking_dup()?);
        }

        if let Some(pluses) = self.pluses() {
            eprintln!("{pluses} {cmd:?}");
        }

        let status = cmd
            .status()
            .with_context(|| anyhow!("running external command {prog:?}"))?;
        if status.success() {
            Ok(0)
        } else {
            if let Some(code) = status.code() {
                if acceptable_exit_codes.contains(&code) {
                    Ok(code)
                } else {
                    bail!("{prog:?} exited with code {code}")
                }
            } else {
                let signal = status.signal();
                bail!("{prog:?} exited via signal {signal:?}")
            }
        }
    }

    pub fn cmd_acceptable<A>(
        &self,
        prog: &str,
        args: A,
        acceptable_exit_codes: &[i32],
    ) -> Result<i32>
    where
        for<'t> &'t A: IntoIteratorWithBottom<&'t OsStr>,
    {
        self.cmd_redirs_acceptable(
            prog,
            args,
            None,
            None,
            None,
            acceptable_exit_codes,
        )
    }

    pub fn cmd<A>(&self, prog: &str, args: A) -> Result<()>
    where
        for<'t> &'t A: IntoIteratorWithBottom<&'t OsStr>,
    {
        self.cmd_acceptable(prog, args, &[])?;
        Ok(())
    }

    pub fn cmd01<A>(&self, prog: &str, args: A) -> Result<i32>
    where
        for<'t> &'t A: IntoIteratorWithBottom<&'t OsStr>,
    {
        self.cmd_acceptable(prog, args, &[1])
    }

    /// Run prog with args, capturing its stdout, but letting it inherit
    /// stderr. Unlike shell's backtick (subcommand capture), does not
    /// remove a trailing newline.
    pub fn cmd_capturing_stdout<A>(
        &self,
        prog: &str,
        args: A,
        stdin: Option<File>,
        stderr: Option<File>,
        acceptable_exit_codes: &[i32],
    ) -> Result<BString>
    where
        for<'t> &'t A: IntoIteratorWithBottom<&'t OsStr>,
    {
        let mut cmd = Command::new(prog);
        cmd.args(args.into_iter_with_bottom());
        if let Some(path) = &self.cwd {
            cmd.current_dir(path);
        }
        if let Some(f) = stdin {
            cmd.stdin(f);
        }
        cmd.stdout(Stdio::piped());
        if let Some(f) = stderr {
            cmd.stderr(f);
        } else if let Some(o) = self.output.as_ref() {
            cmd.stderr(o.nonblocking_dup()?);
        }

        if let Some(pluses) = self.pluses() {
            eprintln!("{pluses} `{cmd:?}`");
        }

        let mut child = cmd.spawn()?;
        let stdout = child.stdout.as_mut().expect("asked for it above");
        let mut output = Vec::new();
        stdout.read_to_end(&mut output)?;
        let status = child.wait()?;

        if status.success() {
            Ok(output.into())
        } else {
            if let Some(code) = status.code() {
                if acceptable_exit_codes.contains(&code) {
                    Ok(output.into())
                } else {
                    bail!("{prog:?} exited with code {code}")
                }
            } else {
                let signal = status.signal();
                bail!("{prog:?} exited via signal {signal:?}")
            }
        }
    }

    /// Run prog with args, capturing its stdout, but letting it inherit
    /// stderr. Unlike shell's backtick (subcommand capture), does not
    /// remove a trailing newline.
    pub fn cmd_backtick<A>(
        &self,
        prog: &str,
        args: A,
        acceptable_exit_codes: &[i32],
    ) -> Result<BString>
    where
        for<'t> &'t A: IntoIteratorWithBottom<&'t OsStr>,
    {
        self.cmd_capturing_stdout(prog, args, None, None, acceptable_exit_codes)
    }

    /// Run prog with args, capturing its stderr, but letting it inherit
    /// stdout.
    pub fn cmd_capturing_stderr<A>(
        &self,
        prog: &str,
        args: A,
        stdin: Option<File>,
        stdout: Option<File>,
        acceptable_exit_codes: &[i32],
    ) -> Result<BString>
    where
        for<'t> &'t A: IntoIteratorWithBottom<&'t OsStr>,
    {
        let mut cmd = Command::new(prog);
        cmd.args(args.into_iter_with_bottom());
        if let Some(path) = &self.cwd {
            cmd.current_dir(path);
        }
        if let Some(f) = stdin {
            cmd.stdin(f);
        }
        if let Some(f) = stdout {
            cmd.stdout(f);
        } else if let Some(o) = self.output.as_ref() {
            cmd.stdout(o.nonblocking_dup()?);
        }
        cmd.stderr(Stdio::piped());

        if let Some(pluses) = self.pluses() {
            eprintln!("{pluses} `{cmd:?}`2");
        }

        let mut child = cmd.spawn()?;
        let out = child.stderr.as_mut().expect("asked for it above");
        let mut output = Vec::new();
        out.read_to_end(&mut output)?;
        let output = output.into();
        let status = child.wait()?;

        if status.success() {
            Ok(output)
        } else {
            if let Some(code) = status.code() {
                if acceptable_exit_codes.contains(&code) {
                    Ok(output)
                } else {
                    bail!(
                        "{prog:?} exited with code {code} after printing:\n{output}"
                    )
                }
            } else {
                let signal = status.signal();
                bail!(
                    "{prog:?} exited via signal {signal:?} after printing:\n{output}"
                )
            }
        }
    }

    /// Run prog with args, capturing both its stdout and stderr,
    /// returning them in that order.
    pub fn cmd_capturing_both<A>(
        &self,
        prog: &str,
        args: A,
        stdin: Option<File>,
        acceptable_exit_codes: &[i32],
    ) -> Result<(BString, BString)>
    where
        for<'t> &'t A: IntoIteratorWithBottom<&'t OsStr>,
    {
        let mut cmd = Command::new(prog);
        cmd.args(args.into_iter_with_bottom());
        if let Some(path) = &self.cwd {
            cmd.current_dir(path);
        }
        if let Some(f) = stdin {
            cmd.stdin(f);
        }
        cmd.stdout(Stdio::piped());
        cmd.stderr(Stdio::piped());

        if let Some(pluses) = self.pluses() {
            eprintln!("{pluses} `{cmd:?} 2>&1`");
        }

        let mut child = cmd.spawn()?;

        let child_stdout = child.stdout.as_mut().expect("asked for it above");
        let child_stderr = child.stderr.as_mut().expect("asked for it above");
        let mut stdout = Vec::new();
        let mut stderr = Vec::new();

        let (r1, r2) = rayon::join(
            || child_stdout.read_to_end(&mut stdout),
            || child_stderr.read_to_end(&mut stderr),
        );
        r1?;
        r2?;

        let status = child.wait()?;

        let stdout = stdout.into();
        let stderr = stderr.into();

        if status.success() {
            Ok((stdout, stderr))
        } else {
            if let Some(code) = status.code() {
                if acceptable_exit_codes.contains(&code) {
                    Ok((stdout, stderr))
                } else {
                    bail!(
                        "{prog:?} exited with code {code} after printing {stderr:?}"
                    )
                }
            } else {
                let signal = status.signal();
                bail!(
                    "{prog:?} exited via signal {signal:?} after printing {stderr:?}"
                )
            }
        }
    }

    /// Run prog with args, writing its stdout to `output`, but letting it
    /// inherit stderr.
    pub fn cmd_with_stdout_to<A>(
        &self,
        prog: &str,
        args: A,
        output: File,
        acceptable_exit_codes: &[i32],
    ) -> Result<i32>
    where
        for<'t> &'t A: IntoIteratorWithBottom<&'t OsStr>,
    {
        self.cmd_redirs_acceptable(
            prog,
            args,
            None,
            Some(output),
            None,
            acceptable_exit_codes,
        )
    }

    pub fn cmd_with_stdin_from<A>(
        &self,
        input: File,
        prog: &str,
        args: A,
        acceptable_exit_codes: &[i32],
    ) -> Result<i32>
    where
        for<'t> &'t A: IntoIteratorWithBottom<&'t OsStr>,
    {
        self.cmd_redirs_acceptable(
            prog,
            args,
            Some(input),
            None,
            None,
            acceptable_exit_codes,
        )
    }

    /// Get the contents of the file at `path` (relative to the local
    /// cwd)
    pub fn catfile<'t>(
        &self,
        path: impl MaybeExpandTilde<'t>,
    ) -> Result<String> {
        let_path_expand_tilde!(path);
        let path = self.resolve_path(&path);
        std::fs::read_to_string(&path)
            .with_context(|| anyhow!("reading file {path:?}"))
    }

    /// Get a list of the paths to all items in `dir`, relative to
    /// `self.cwd` if any, sorted by path.
    ///
    /// If `pattern` is provided, only returns those items whose file
    /// names match the pattern, and drops all names which are not
    /// UTF-8! `Pattern` is from the `glob` crate and re-exported.
    pub fn ls_paths(
        &self,
        dir: &Path,
        pattern: Option<&Pattern>,
    ) -> Result<Vec<PathBuf>> {
        let mut items = self
            .resolve_path(dir)
            .read_dir()
            .with_context(|| anyhow!("opening directory {dir:?}"))?
            .filter_map(
                |item: Result<DirEntry, _>| -> Option<Result<PathBuf>> {
                    (|| -> Result<Option<PathBuf>> {
                        let item: DirEntry = item.with_context(|| {
                            anyhow!("getting item in directory {dir:?}")
                        })?;
                        let path = item.path();
                        if let Some(p) = pattern {
                            let file_name = path
                                .file_name()
                                .expect("item path must contain a file name");
                            // ^ item.file_name() is not an option, too (but
                            // allocates, hence take it from path)
                            if let Some(file_name) = file_name.to_str() {
                                if p.matches(file_name) {
                                    return Ok(Some(path));
                                }
                            }
                            Ok(None)
                        } else {
                            Ok(Some(path))
                        }
                    })()
                    .transpose()
                },
            )
            .collect::<Result<Vec<PathBuf>>>()?;
        items.sort();
        Ok(items)
    }

    /// Create the file at `path` (relative to `self.cwd` if any) or
    /// update its modification time if it exists.
    ///
    /// It does that by create then rename (which is necessary for the
    /// sync approach described in the next sentence).
    ///
    /// Does a filesystem sync for the filesystem onto which the touch
    /// file is written, to guarantee that the files which this is
    /// making a stamp for are synchronized before the stamp is
    /// written. This is currently (and currently makes this whole
    /// module) Linux only.
    ///
    /// Careful: gives an error for directories. Follows symlinks. Currently only
    /// manually tested, only on Linux.
    pub fn touch<'t>(&self, path: impl MaybeExpandTilde<'t>) -> Result<()> {
        let_path_expand_tilde!(path);
        let path = self.resolve_path(&path);
        let (tmp, file) = unbuffered_temp_file_for(path.clone(), None)
            .context("creating touch stamp file")?
            .into_constituents();
        file.sync_fs().with_context(|| {
            anyhow!(
                "synchronizing to disk while creating \
                 touch stamp file {path:?}"
            )
        })?;
        tmp.persist().context("creating touch stamp file")?;
        Ok(())
    }

    /// Copy a file, with paths resolved relative to the local cwd (if
    /// you don't want that, `unset_cwd` first or use the
    /// free-standing `copy_file` function directly). Uses a temp file
    /// and rename approach for writing to `target`.
    pub fn cp<'t>(
        &self,
        source: impl MaybeExpandTilde<'t>,
        target: impl MaybeExpandTilde<'t>,
        perms: Option<Permissions>,
    ) -> Result<()> {
        let_path_expand_tilde!(source);
        let_path_expand_tilde!(target);
        if let Some(pluses) = self.pluses() {
            // Does this mis-represent as running an external command?
            // No, if string quoting is taken as the indication: no
            // quoting here, hence not an external command. OK?
            eprintln!("{pluses} cp {source:?} {target:?}");
        }
        let source = self.resolve_path(&source);
        let target = self.resolve_path(&target);
        copy_file(&source, &target, perms)
    }
}

/// A command and the acceptable exit codes for which no error is
/// reported
#[derive(Debug)]
pub struct CommandAcceptable {
    pub command: Command,
    /// Whether command's stderr has been set
    /// (`ScriptContext::pipeline` will not redirect it to a log in
    /// this case). This is necessary due to a shortcoming in
    /// `Command` not allowint to query the setting.
    pub stderr_is_set: bool,
    /// `ScriptContext::pipeline` accepts `DEFAULT_EXIT_CODE` for
    /// non-terminal commands anyway, no need to specify here. Also, 0
    /// is always accepted.
    pub acceptable_exit_codes: Vec<i32>,
}

impl CommandAcceptable {
    pub fn new<S: AsRef<OsStr>>(program: S) -> Self {
        Self {
            command: Command::new(program),
            stderr_is_set: false,
            acceptable_exit_codes: vec![],
        }
    }

    pub fn with_current_dir<P: AsRef<Path>>(mut self, path: P) -> Self {
        self.command.current_dir(path);
        self
    }

    /// Overrides the underlying `Command::stderr` method to set
    /// `self.stderr_is_set` to true
    pub fn stderr<T: Into<Stdio>>(&mut self, cfg: T) -> &mut Self {
        self.command.stderr(cfg);
        self
    }
}

impl Deref for CommandAcceptable {
    type Target = Command;

    fn deref(&self) -> &Self::Target {
        &self.command
    }
}

impl DerefMut for CommandAcceptable {
    fn deref_mut(&mut self) -> &mut Self::Target {
        &mut self.command
    }
}

// impl From<Command> for CommandAcceptable {
//     fn from(command: Command) -> Self {
//         CommandAcceptable {
//             command,
//             // XX uh, can't know!
//             stderr_is_set: false,
//             acceptable_exit_codes: vec![],
//         }
//     }
// }

/// The result of spawning a CommandAcceptable
#[derive(Debug)]
struct ChildAcceptable {
    /// For displaying errors, as Child does not format with the
    /// command information
    pub cmd_str: String,
    pub child: Child,
    pub acceptable_exit_codes: Vec<i32>,
}

#[derive(Debug, thiserror::Error)]
pub enum PipelineError {
    #[error("{0:#}")]
    Anyhow(#[from] anyhow::Error),
    #[error("{}", DisplayItems(.errors))]
    Status {
        errors: Vec<String>,
        outputs: Vec<Output>,
    },
}

impl ScriptContext {
    /// Run a pipe line of commands connected to each other
    ///
    /// Run multiple commands with stdout of the first connected to
    /// stdin of the second, and so on. `input` is used as stdin of
    /// the first, and `output` as the stdout of the last, if not
    /// provided. If those are not provided, the settings of the
    /// command are left as is. Note that the last command's stdout
    /// setting is *overridden* by the `output` argument if given (and
    /// the stdout settings of the other commands are overwritten by
    /// the connection to the next command in the pipeline).
    ///
    /// Cwd and stderr are set if self has them set and the command
    /// doesn't already have a setting for those (for stderr: as per
    /// `CommandAcceptable::stderr_is_set`).
    ///
    /// `commands` must have at least one item.
    pub fn pipeline(
        &self,
        mut input: Option<File>,
        commands: impl IntoIterator<Item = CommandAcceptable>,
        mut output: Option<File>,
    ) -> Result<Vec<Output>, PipelineError> {
        // For pluses display
        let pluses = self.pluses();
        let mut command_strings = Vec::new();

        let mut children: Vec<ChildAcceptable> = Vec::new();
        let mut previous_out = None;
        let mut commands = commands.into_iter();
        let mut outstanding_command = commands.next();

        let res = (|| -> Result<(), PipelineError> {
            while let Some(CommandAcceptable {
                mut command,
                stderr_is_set,
                acceptable_exit_codes,
            }) = outstanding_command
            {
                outstanding_command = commands.next();

                if pluses.is_some() {
                    // Should this be done after all redirs are set on
                    // command? Ah, `{command:?}` doesn't show those
                    // anyway
                    let redir_stderr =
                        if stderr_is_set { " 2>..." } else { "" };
                    let s = format!("{command:?}{redir_stderr}");
                    let s = if s.starts_with("cd ") {
                        format!("({s})")
                    } else {
                        s
                    };
                    command_strings.push(s);
                }

                if let Some(inp) = input.take() {
                    command.stdin(inp);
                } else if let Some(previous_out) = previous_out.take() {
                    command.stdin(previous_out);
                }

                // Carry over context where applicable
                {
                    if let Some(cwd) = &self.cwd {
                        if command.get_current_dir().is_none() {
                            command.current_dir(cwd);
                        }
                    }

                    if let Some(o) = self.output.as_ref() {
                        let stdout_is_set =
                            // As per the logic further below
                            outstanding_command.is_some()
                            || output.is_some();
                        if !stdout_is_set {
                            command.stdout(
                                o.nonblocking_dup()
                                    .context("dup of log filehandle")?,
                            );
                        }
                        if !stderr_is_set {
                            command.stderr(
                                o.nonblocking_dup()
                                    .context("dup of log filehandle")?,
                            );
                        }
                    }
                }

                let cmd_str = format!("{command:?}");
                let mut child;
                if outstanding_command.is_some() {
                    command.stdout(Stdio::piped());
                    child = command.spawn().with_context(|| {
                        anyhow!("starting command {command:?}")
                    })?;
                    previous_out =
                        Some(child.stdout.take().expect("requested above"));
                    children.push(ChildAcceptable {
                        cmd_str,
                        child,
                        acceptable_exit_codes,
                    });
                } else {
                    if let Some(out) = output.take() {
                        command.stdout(out);
                    }
                    child = command.spawn().with_context(|| {
                        anyhow!("starting command {command:?}")
                    })?;
                    children.push(ChildAcceptable {
                        cmd_str,
                        child,
                        acceptable_exit_codes,
                    });
                    break;
                }
            }
            Ok(())
        })();

        if let Some(pluses) = pluses {
            let unfinished = if res.is_ok() { "" } else { " | ...(error)" };
            eprintln!("{pluses} {}{unfinished}", command_strings.join(" | "));
        }

        let mut errors = Vec::new();
        let mut outputs = Vec::new();
        for ChildAcceptable {
            cmd_str,
            child,
            acceptable_exit_codes,
        } in children
        {
            // Do not use `wait_with_output()` since it closes stdin
            // of the process, OK? Ah, `wait()` does the same? Only
            // relevant for filehandles held by the local process?
            // XX why would this call ever fail, use expect?
            let output = child
                .wait_with_output()
                .with_context(|| anyhow!("waiting for command {cmd_str}"))?;
            if !output.status.success() {
                if let Some(code) = output.status.code() {
                    if (!(code == DEFAULT_EXIT_CODE))
                        && !acceptable_exit_codes.contains(&code)
                    {
                        errors.push(format!(
                            "child ({cmd_str}) exited with code {code}"
                        ));
                    }
                } else if let Some(sig) = output.status.signal() {
                    if sig != SIGPIPE as i32 {
                        errors.push(format!(
                            "child ({cmd_str}) exited via signal {sig}"
                        ));
                    }
                }
            }
            outputs.push(output);
        }
        if errors.is_empty() {
            Ok(outputs)
        } else {
            Err(PipelineError::Status { errors, outputs })
        }
    }
}

pub fn command_acceptable<C, A, AI, I>(
    program: C,
    args: A,
    acceptable_exit_codes: I,
) -> CommandAcceptable
where
    C: AsRef<OsStr>,
    A: IntoIterator<Item = AI>,
    AI: AsRef<OsStr>,
    I: Into<Vec<i32>>,
{
    let mut command = Command::new(program);
    command.args(args);
    CommandAcceptable {
        command,
        stderr_is_set: false,
        acceptable_exit_codes: acceptable_exit_codes.into(),
    }
}

pub fn command0<C, A, AI>(program: C, args: A) -> CommandAcceptable
where
    C: AsRef<OsStr>,
    A: IntoIterator<Item = AI>,
    AI: AsRef<OsStr>,
{
    command_acceptable(program, args, [])
}

pub fn command01<C, A, AI>(program: C, args: A) -> CommandAcceptable
where
    C: AsRef<OsStr>,
    A: IntoIterator<Item = AI>,
    AI: AsRef<OsStr>,
{
    command_acceptable(program, args, [1])
}

#[test]
fn t_touch() -> Result<()> {
    // touch("fun".as_ref())?;
    // touch("fun".as_ref())?;
    // touch("/bar".as_ref())?;
    // touch("/usr".as_ref())?;
    // touch("/lib".as_ref())?;
    // touch("/opt/chj/bin/concentrate".as_ref())?;
    Ok(())
}
