# lst: get file listings that ls can't do

This is a command line tool like `ls` to display lists of files, but
unlike `ls` has various features that I've been missing. It is not
(currently) a stand-in, though, since it doesn't stay compatible with
the command line interface of `ls`. It is (currently) mostly meant to
be used via wrapper scripts, not directly.

## Features over `ls`

* Read paths from stdin:

    This was the primary motivation for starting it. E.g. say you want
    a listing of all files in a Git repository, sorted by their
    modification time, in a "long" style file listing:
    
        $ git ls-files -z | lst -zlrt
    
    To get `ls` to do it, all paths have to be passed as arguments to
    a single invocation via `xargs` or similar tool, but that fails if
    there are more paths than the maximum size of the arguments list.

* It is faster:

    * Both for recursive listing (`ls -R` or `lst --find .`) and
      shallow listing (`ls -l` or `lst -l --ls .`). That is probably
      mostly because `lst` is multi-threaded. That also makes `lst
      --find .` faster on a machine with many cores than `find .` even
      though `lst` does build a tree of all paths and sorts them,
      whereas find prints them as it recurses. Example on a 16 core
      CPU (if really only the count is needed, this could be optimized
      further by implementing a `count` command in `lst`):
      
              $ time lst --find . --include-top | wc -l
            2947002

            real    0m0.494s
            user    0m4.251s
            sys     0m6.732s

              $ time find . | wc -l
            2947002

            real    0m2.141s
            user    0m0.584s
            sys     0m1.766s

    * It is additionally more efficient when combined with
      filtering. E.g. `ls -lrt | tail -20` needs to print the whole
      listing, whereas `lst --ls . -lrt tail 20`, while still needing
      to retrieve, stat and sort all paths, only needs to format the
      20 newest ones.
      
      `lst` also has enough features to make more things built-in/fast
      and easy. For example, getting the newest file (this could be
      optimized further by implementing filtering commands like
      `max`):
      
            $ time lst --find . -rt tail 1
            ./tmp/OUTPUT_DIR/.done

            real    0m0.377s
            user    0m3.434s
            sys     0m6.514s

        Approaches with standard tools:

            $ time find -type f -print0 | perl -0wne '
                BEGIN{ $newest = [0, ""] }
                chomp; @s = stat $_ or next; $mtime = $s[9]; 
                if ($mtime > $$newest[0]) { $newest = [$mtime, $_] }
                END{ print $$newest[1], "\n" }'
            ./tmp/OUTPUT_DIR/.done

            real    0m3.429s
            user    0m1.262s
            sys     0m3.891s

            $ time python3 -c '
            import os
            files = (
                os.path.join(dp, f)
                for dp, _, fs in os.walk(".")
                for f in fs
                if os.path.isfile(os.path.join(dp, f))
            )
            newest = max(files, key=os.path.getmtime, default=None)
            print(newest if newest else "No files found")
            '
            ./tmp/OUTPUT_DIR/.done

            real    0m10.345s
            user    0m5.270s
            sys     0m5.054s

            $ time find -type f -printf '%T@ %p\0' | sort -znr | head -zn 1 | cut -zd' ' -f2-
            ./tmp/OUTPUT_DIR/.done
            real    0m15.340s
            user    0m11.469s
            sys     0m4.237s

*   It has content regexp search (like grep, but with the regexp
    syntax of the Rust `regex` crate) built in, including multi-line
    searches, and can print clickable links (if configured in the
    terminal). E.g. via my
    [`fn`](https://github.com/pflanze/chj-bin/blob/master/fn) wrapper
    script (which is a symlink to a multi-call script):

        chj-rustbin$ fn -m '\w*open\w*'
        src/io/readwithcontext.rs:20:5
        # fn open_file

        src/io/readwithcontext.rs:51:9
        # fn open_path

        src/io/unix/sync_fs.rs:35:5
        # fn open

        src/io/unix/sync_fs.rs:96:9
        # fn open

## Missing features or differences from `ls`

`lst` is not (currently, anyway) a superset of `ls`: it doesn't
implement all formatting options and features of the latter. Also, it
makes its own choices for options--that's mostly because I just wanted
to integrate the features that I wanted in the most straightforward or
nice way for my purposes and didn't bother to plan out whether those
could be implemented as add-ons that don't conflict with `ls`'s
options. It even assumes reading paths from stdin as the default
operating mode. 

I use various shell wrappers around `lst` to use it productively, like
[`l`](https://github.com/pflanze/chj-bin/blob/master/l) which is `ls
-lrt` but using `lst` for performance as long as the options stay
compatible,
[`ltree`](https://github.com/pflanze/chj-bin/blob/master/ltree) to
list the whole directory tree,
[`search`](https://github.com/pflanze/chj-bin/blob/master/search) to
search for contents of git repositories (or e.g. the
[`impl`](https://github.com/pflanze/chj-bin/blob/master/impl) wrapper
around *that* to search for `impl` blocks in Rust code), and various
others.

If you feel it's worth implementing a new call interface that builds
on top of the `ls` options (perhaps while keeping the home-grown
options as a separate mode or multi-call binary name) I'm fine with
helping that effort. I'm not really interested building in *all* `ls`
features, though, unless there is financial support.

Some of the limitations are:

* It currently only offers one long formatting style that matches
  `--quoting-style=literal` `--time-style=long-iso`; e.g.

        lst --ls . -lrt --include-top

    matches

        ls -lrta --quoting-style=literal --time-style=long-iso --color=auto -I '*~'

    except `ls` shows a "total" line at the top that `lst` doesn't.

* There are still some small differences in alphabetic sorting.

* There is no mode equivalent to `ls -R` (I never found that useful).

## Internals

`lst` gains its speed by way of concurrency, but also data structures
and approaches that support concurrency:

- A segmented path implementation, for memory savings (only the file
  name is newly allocated for all files in a directory) and efficient
  path comparison. (Unlike for `ls -R`, `lst` has to maintain full
  path context because its sorting (e.g. by mtime) can mix up files
  from different directories into the resulting file list.)

- A region allocator with support for multi-threading and freeing
  unused parts of unsized objects after their construction. Freeing
  frees gap that would otherwise remain in memory during allocation of
  path segments. (There might be other allocators that satisfy all
  features, I mostly wrote this as a learning exercise.)

- Collecting results from parallel jobs via a `Bag` type that
  represents an ordered tree of items and then a parallel conversion
  to a `Vec` at the end, rather than using `Vec` with incremental
  appending.

- Printing files in parallel into separate buffers per thread, that
  are then output in order at the end.

- Use (sub)string matching and custom functions instead of regex
  matching for strings that don't need regex features.

- An optimizer for the filtering commands (e.g. `reverse head 10
  reverse` will be optimized to `tail 10`)

- User and group name lookup caching.

- Reduce item information to the minimally required parts (`MiniItem`)
  before sorting and filtering rather than working with references to
  the original full information, to avoid memory indirection.

- For multi-line grep, maintainance of a lazy `TerminatorIndex` to
  determine line and column values for finds.

- Probably some more I forgot.

