# kernel-upgrade: automatic and secure Linux kernel upgrades from source

In situations where the kernels provided by the Linux distribution
don't suffice (e.g. because of the requirement for bleeding edge
kernels, unusual configurations, or maybe custom patches), building
the Linux kernel by getting the upstream source from
[kernel.org](https://kernel.org/) and building it manually has always
been an option--but keeping up with new releases (important for
security) makes this time consuming. Also, getting the patches is more
bandwidth efficient than `git pull` from the upstream repository, but
verifying the signatures makes it rather complicated and error prone,
shell scripts don't automatically cache, and the process is convoluted
enough that bugs when using makefiles could easily arise. Downloading
`tar.xz` files instead of incremental patches needs to apply the diff
between the previously unpacked tar and the new tar to the existing
build dir if object files should be reused for build speed...

The [`kernel-upgrade`](../src/bin/kernel-upgrade.rs) program
implements that process in Rust, with somewhat extensive use of the
type system to help prevent bugs.

The main functionality is implemented and I have been running it in
production since October 2026:

- The `update` subcommand: 

    - Retrieves an initial kernel as via `tar.xz`, verifies the
      upstream signature, unpacks it and copies a provided kernel
      config file to it, optionally runs `make oldconfig` and if
      needed the full build.

    - After the initial version, fetches and applies updates, in one
      of two specified retrieval modes:
    
        - `incr-patch`: retrieves the incremental patch file, checks
          its SHA256 sum in the upstream `sha256sums.asc` file after
          signature-checking that, applies it, until reaching the
          newest file. Advantage: this is the most bandwidth efficient
          approach.
          
        - `tar`: instead retrieves the full `tar.xz` file for the
          newest version. Advantage: while the incremental patch files
          are signed automatically, the tar files are signed by Greg
          Kroah-Hartman manually, which may be preferable at the cost
          of much larger downloads.

    - Currently, updates always remain on the same kernel track,
      i.e. the `x` in `7.3.x` is updated to the newest available
      version, but no jump to `7.4` is done. But the
      [kernel.org releases atom feed](https://www.kernel.org/feeds/kdist.xml) 
      is checked for the stable versions, and an error is
      returned if the currently followed track is not present, to
      signal the need to manually switch (I'll be looking into making
      this automatic, I welcome tips for e.g. how to deal with config
      updates automatically in a better way than letting it choose the
      defaults).

    - Optionally, release cooling can be requested: with
      e.g. `--cool-down 1d`, new upstream signature files or hashes
      are only used once the requested duration has passed between
      retrieving them the first time and then a second time after the
      duration has passed, and they are still available and match. The
      idea here is that if the supply chain has been hacked, the
      `kernel.org` maintainers will remove concerning files within the
      cooling period and they will thus not be used, instead an error
      is reported to lead to manual resolution.

    - A small structured report file can be written to allow for
      polling by other tools, be it an automatic job running the
      `install` subcommand as root, or notification requesting a human
      to carry out the install at a convenient time.
    
- The `install` subcommand checks that the updated kernel files were
  actually built (complains if not since a non-root user is meant to
  run the build), if so runs the install, and optionally automatically
  deletes kernels of the same level and more than 2 point releases
  back to free up space.

As written in the main [README](../README.md) of this repository, this
code is manually written, with bug-free behaviour and security as
primary objectives. The external Rust dependencies (including
recursive dependencies) as provided in [`Cargo.lock`](../Cargo.lock)
have been vetted (verified to match their git repository and having
lots of downloads or cursory look through the sources) and are also
older, as a cooling measure and generally because I've been reusing
the same versions across projects for a long time.

## Installation

### Install Rust

This program can be compiled with the Rust packages from Debian stable
(rustc 1.85.1), and probably most distributions as well:

    apt install rustc pkg-config cargo

Of course you don't have to, you could also install the compiler via
rustup or other means.

Also, install either curl or wget:

    apt install curl

### Build and install

First, from the `chj-rustbin` clone, run (possibly as normal user):

    $ make

Then, to install it, from the same location run as root:

    # make /usr/local/bin/kernel-upgrade

See the "Install" section in the main [README](../README.md) of this
repository for some more details.

## Usage

The tool takes three required parameters: the base directory holding
everything (including the download directory, signature, log, stamp
and lock files, and the kernel build directory), a download mode
(currently `incr-patch` or `tar`), and then a subcommand which is
either `update` or `install`. You can get the global-level help via
`kernel-upgrade --help`, or for each subcommands, either give the
two required arguments and then the subcommand,

    kernel-upgrade ~/KERNEL-7.3 incr-patch update --help

or if you're not misspelling it, you can give just the subcommand:

    kernel-upgrade update --help

(Note that `-h` also shows the help, but in an abbreviated form!)

The two commands are meant to be used from a non-root user for
downloads and building, and then from root for installation and
reboot.

A full example:

    $ mkdir ~/KERNEL-7.3
    $ nice nice kernel-upgrade --cool-down 1d ~/KERNEL-7.3 incr-patch \
        update 7.3.1 /boot/config-6.12.118+deb13-amd64 --build --report-to report.txt

This uses a cool-down period of one day, meaning, files will not be
unpacked and built unless `kernel-upgrade` sees previously downloaded
(but so far unused) signature or patch files that have reached at
least the specified age, and a second download matches the previous
content (in addition to successful verification of the signatures
against the hard-coded accepted PGP keys).

If there are no downloaded files yet, it will download the `tar.xz`
for version `7.3.1` and then update that to the newest version on the
`7.3` track via incremental patches.

Instead of `incr-patch`, specify `tar` if you prefer downloading the
full `tar.xz` archives for each new point release--that is much more
to download (for `7.3.x` around 160 MB instead of a few hundred KB),
but you do get checks of Greg Kroah-Hartman's signatures instead of
the automatic signatures from the `kernel.org` infrastructure, if
you're worried about that. This mode will skip over multiple point
releases directly to the current published version in one go (but
currently still starts with the initial `7.3.1`, i.e. downloads that,
too--skipping that could be a todo).

The older config file (`/boot/config-6.12.118+deb13-amd64` here) will
be copied into the build directory when that is first created;
subsequently, `make oldconfig` (part of `--build`) updates it for the
new kernel; this may ask questions (at least across patchlevels,
e.g. from `7.2` to `7.3`, even more so from `6.12`), which are written
to the log (in `~/KERNEL-7.3/logs`) thus you don't see them unless
when looking at the log file with `tail -f`, and it will block unless
stdin is redirected to `/dev/null`, in which case the defaults are
taken as answers, which may be fine. (I welcome ideas for better
handling of that situation.)

The above command can be run from crontab (e.g. twice a day,
preferably at some random time to avoid downloading at the same time
as other users). It caches downloads, and only re-downloads the
signature or hash files (i.e. small files) for cooling checks.

You could add the `update` argument `--skip-if-offline` to avoid an
error if the machine is offline (e.g. laptop).

The report is designed to be read by other tools. If `grep
^need-reboot report.txt` returns a match, you know (either via
automatic execution or some kind of notification) that the install and
reboot needs to run:

    # kernel-upgrade /home/yourbuilduser/KERNEL-7.3 incr-patch install --reboot

The `incr-patch` or `tar` argument needs to be provided again so that
`kernel-upgrade` can check whether the build stamp actually reflects
an up-to-date build according to the other files; it will not download
anything new, nor unpack anything, but report an error if it finds
that things are not up to date.

A lock is taken to prevent this command from running while an `update`
process is still ongoing; unless `--skip-if-locked` is given, it will
wait until that has finished.

### Automation

Hopefully, `kernel-upgrade` is easy to integrate into automatic
processes; if something is missing to make it easier, let me
know. 

Here is one way to do it: by running a cron job as a non-root user to
run `kernel-upgrade` with the `update` subcommand, a notifier to tell
when the need for an install/reboot arises, and manually running
`kernel-upgrade` with the `install` subcommand.

1. Run `kernel-upgrade` as a cron job

Here is a wrapper script to run from cron.
[`log-timestamp`](https://github.com/pflanze/chj-bin/blob/master/log-timestamp)
is from my [chj-bin](https://github.com/pflanze/chj-bin) repository to
add time stamps to the logs; replace with whatever you prefer (could
also add a timestamp feature in `kernel-upgrade` itself if really
desired).

Use a dedicated user (named e.g. `kernelupgrade`); `mkdir ~/log/`, and
put the script in a location in its path.

    #!/bin/bash
    set -euo pipefail
    IFS=

    log_base_path=~/log/kernel-upgrade/

    base_name=`dat`
    log_path="$log_base_path/$base_name.log"
    report_path="$log_base_path/report/$base_name.report"

    {
        set +e
        # - Machine has 32 hw threads hence -j32 is the default; leave some on the table.
        # - Cooling one day except a bit shorter so it likely catches it timely on cron.
        # - Redirecting stdin to ensure the executed `make oldconfig` will not wait for 
        #   answers to questions and make it use the defaults instead.
        nice nice kernel-upgrade --cool-down 21h -j12 ~/KERNEL-7.3 incr-patch \
             update --skip-if-offline --build --report-to "$report_path"  \
             7.3.1 /boot/config-7.3.6 < /dev/null
        echo "exit code: $?"
    } 2>&1 | log-timestamp > "$log_path"

Then, add something like this to the crontab of that user, to poll for
a new release twice a day:

    0 22  * * * sleep-better --random --quiet 1h; upgrade-kernel
    0 10  * * * sleep-better --random --quiet 1h; upgrade-kernel
    @reboot sleep 30; upgrade-kernel

[`sleep-better`](https://github.com/pflanze/chj-bin/blob/master/sleep-better),
also a script from my [chj-bin](https://github.com/pflanze/chj-bin)
repository, randomizes the point in time within the specified one hour
period when `upgrade-kernel` is executed, to avoid always downloading
the files at the same time as other users.

The `@reboot` line makes it run again after an install-and-reboot, to
update the report file at `$report_path`, to avoid that polling for
the need to install is triggering again (this is a bit hacky, should
`kernel-upgrade install` do that already?).

2. Notification

To get to know that the install needs to happen, you could use a
script like the following, to be run on your local laptop/desktop, to
poll the report file written above and open a message if time has come
to install the update:

    #!/bin/bash
    set -euo pipefail
    IFS=
    
    # Which user/host to check
    user_host=kernelupgrade@the_server

    # How long to keep a notification message open until auto-closing
    message_timeout_seconds=18000
    # How often to check, and after closing a message, until it comes up again
    sleep_time=1h

    tmp=$(mktemp)

    while true; do
        if ssh -o ConnectTimeout=5 "$user_host" \
              'lastfile -f log/kernel-upgrade/report/|xargs cat' > "$tmp"
        then
            if msg=$(grep need-reboot "$tmp"); then
                if xmessage -timeout "$message_timeout_seconds" "$user_host: $msg"; then
                    # If OK'ed, keep quiet for that work day
                    sleep-better --random 8h
                fi
            fi
        fi
        sleep-better --random "$sleep_time"
    done

`lastfile` is also part of the
[chj-rustbin](https://github.com/pflanze/chj-rustbin)
repository. `xmessage` is a standard tool on Linux.

3. Run the installation command

Running that command manually when notified allows you to adjust to
the current usage of the server in question. If rebooting at fixed
times is fine, you could of course also run the command automatically,
after checking that the report file requires it (or accepting an error
if the kernel is not ready). In that case use the `--autoremove-yes`
option to avoid it asking for confirmation.

    kernel-upgrade /home/kernelupgrade/KERNEL-7.3 incr-patch \
        install --autoremove --reboot

## Program design

One of the design goals is to allow the program to be interrupted at
any time and allow it to resume during the next invocation. This
should have been achieved--it will not resume partial downloads (could
still be implemented if desired), but it will re-use and finished
downloads and mark all relevant partial steps as completed to avoid
redoing work. It also renames the build directory while applying
changes, to avoid the possibility for a directory with half-applied
changes to be used if interrupted half way (it such a case,
`kernel-upgrade` will unpack a new build directory and start from
scratch on the next invocation if the initial kernel version argument
(and config file) were provided, otherwise report an error). The
program should also be requesting file system sync in all places to
ensure consistency of the saved state.

### Make-like system

To carry out caching and conditional execution systematically, an
abstraction very similar to the `make` tool is used, but implemented
internally in [`file_make.rs`](../src/file_make.rs). It has a few
benefits over `make` / make files:

- It being an abstraction in Rust provides additional type safety; in
  particular, the file-kind tagged path types carry over from results
  of one production rule to the passing in as dependency in another
  rule (and, thanks to the possibility for using tuples to specify
  multiple dependencies, allowing for a different type for each
  dependency, also into the target generation function).

- It offers a "minimum age" feature for dependencies: if a dependency
  (as per the mtime of the dependency path) is not at least as old as
  requested, a typed error is returned (with a trait to help
  distinguish between this and other errors). This is used for the
  cooling down feature of `kernel-upgrade`.

- It offers a "maximum age" feature for targets: targets that are
  older than specified are built even if they already exist. This is
  used for the handling of PGP keys, if they are too old, they are
  re-imported from the key server to ensure that revocations are
  picked up.

- It offers a check-only mode: this allows the root mode of
  `kernel-upgrade` to detect when the kernel that is to be installed
  is not actually the version that upstream (after cooling) requires,
  without actually building it (to avoid running the build as root);
  i.e. whenever a build action would be triggered, an error is
  returned instead.

Currently, dependencies of this built-in system are not generated in
parallel (i.e. there is no `-j` like mode)--note that this is
independent of the `-j` flag passed to the *Linux* `make` calls, which
*is* done. This probably won't matter practically, but could be added
if desired.

### Retrieving files

Instead of building an HTTP client like `reqwest` into
`kernel-upgrade` (with the SSL library necessary for HTTPS), the
`external-webget` crate (also in this repository), a thin abstraction
to download files via `curl` or `wget` (whichever command is found
first), is used instead.

The assumption here is that it is preferable to use those commands as
they are more likely to get security upgrades than the
`kernel-upgrade` command itself, in addition to saving on dependencies
to be vetted and compiled. If it turns out to be preferable to use
`reqwest` instead, this could be added as an optional feature as
implementation of the same abstraction (optionally run time
switchable).

### Locking

`kernel-upgrade` uses `flock` on a persisting lock file (at
`<base_dir>/.kernel-upgrade.flock`) to avoid multiple instances by the
same user or root running at the same time.
