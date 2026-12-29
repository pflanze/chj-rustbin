use std::{
    num::NonZeroUsize,
    ops::Add,
    thread::JoinHandle,
    time::{Duration, Instant},
};

use anyhow::{Context, Result, anyhow};
use chj_rustbin::util::thread::{Joint, spawnt};
use clap::Parser;

fn time<R>(mut proc: impl FnMut() -> R) -> (Duration, R) {
    let start = Instant::now();
    let r = proc();
    let end = Instant::now();
    (end.duration_since(start), r)
}

/// Yet another memory bandwidth testing tool
#[derive(clap::Parser, Debug)]
#[clap(name = "mem-bandwidth from chj-rustbin")]
struct Opts {
    #[clap(long)]
    verbose: bool,

    /// Number of threads in parallel
    #[clap(short, long)]
    threads: NonZeroUsize,

    /// Number of u64 values to process in each batch
    #[clap(short, long)]
    values: NonZeroUsize,

    /// How many times to run the job in each thread
    #[clap(short, long)]
    num_runs: NonZeroUsize,
}

type Sum = u128;

#[derive(Debug, derive_more::Add)]
struct WorkReport {
    sum: Sum,
    duration_vec: Duration,
    tot_duration_sum: Duration,
    tot_duration_copy: Duration,
}

fn run_job(mem1: &mut [u64], mem2: &mut [u64]) -> (Duration, Duration, Sum) {
    let mut sum: Sum = 0;

    let (duration_sum, ()) = time(|| {
        // Trying to help auto-vectorization:

        // let (chunks, rest) = mem1.as_chunks::<8>();
        // for [a, b, c, d, e, f, g, h] in chunks {
        //     sum += Sum::from(*a)
        //         + Sum::from(*b)
        //         + Sum::from(*c)
        //         + Sum::from(*d)
        //         + Sum::from(*e)
        //         + Sum::from(*f)
        //         + Sum::from(*g)
        //         + Sum::from(*h)
        // }
        // for v in rest {
        //     sum += Sum::from(*v);
        // }

        // Faster:

        for v in &mut *mem1 {
            sum += Sum::from(*v);
        }
    });

    let (duration_copy, ()) = time(|| {
        mem2.copy_from_slice(mem1);
    });

    (duration_sum, duration_copy, sum)
}

fn worker(
    i: usize,
    values: NonZeroUsize,
    num_runs: NonZeroUsize,
) -> WorkReport {
    let (duration_vec, (mut mem1, mut mem2)) =
        time(|| (vec![i as u64; values.into()], vec![i as u64; values.into()]));
    let mut sum = 666;
    let (mut tot_duration_sum, mut tot_duration_copy) = Default::default();
    for _ in 0..usize::from(num_runs) {
        let (duration_sum, duration_copy);
        (duration_sum, duration_copy, sum) = run_job(&mut mem1, &mut mem2);
        tot_duration_sum += duration_sum;
        tot_duration_copy += duration_copy;
    }
    WorkReport {
        sum,
        tot_duration_sum,
        tot_duration_copy,
        duration_vec,
    }
}

fn main() -> Result<()> {
    let Opts {
        verbose,
        threads,
        values,
        num_runs,
    } = Opts::from_args();

    if verbose {
        unsafe {
            std::env::set_var("RUST_LOG", "info");
        }
    }
    env_logger::init();

    let threads: Vec<JoinHandle<WorkReport>> = (0..usize::from(threads))
        .map(|i| {
            spawnt(&format!("worker-{i}"), move || worker(i, values, num_runs))
                .with_context(|| anyhow!("forking worker {i}"))
        })
        .collect::<Result<_>>()?;
    let results: Vec<WorkReport> = threads
        .into_iter()
        .map(|t| t.joint())
        .collect::<Result<_>>()?;

    if verbose {
        dbg!(&results);
    }

    let total: WorkReport = results
        .into_iter()
        .reduce(Add::add)
        .expect("at least 1 thread");
    dbg!(total);

    Ok(())
}
