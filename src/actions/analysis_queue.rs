//  © 2024 Intel Corporation
//  SPDX-License-Identifier: Apache-2.0 and MIT
//! Queue of analysis to perform

#![allow(missing_docs)]

use std::collections::hash_map::DefaultHasher;
use std::collections::{HashMap, HashSet};
use std::hash::{Hash, Hasher};
use std::panic::RefUnwindSafe;
use std::path::PathBuf;
use std::sync::{Arc, Mutex};
use std::sync::atomic::AtomicBool;
use std::thread::{self, Thread};
use std::time::SystemTime;

use crate::actions::DeviceAnalysisJobOptions;
use crate::lint::LintCfg;
use crate::lint::LinterAnalysis;

use itertools::{Either, Itertools};

use crate::actions::analysis_storage::{AnalysisStorage, ResultChannel,
                                       TimestampedStorage, timestamp_is_newer};
use crate::analysis::{AnalysisError, DeviceAnalysis, IsolatedAnalysis};
use crate::analysis::structure::objects::Import;

use crate::concurrency::JobToken;
use crate::file_management::CanonPath;
use crate::vfs::{TextFile, Vfs};
use crate::server::{AnalysisOutcome, ServerToHandle};

use crate::logging::{info, debug, trace, error};
use crossbeam::channel;

// In-flight jobs are keyed by a per-dispatch id rather than by job hash, since
// several jobs with the same hash can be in flight at once (a cancelled job
// keeps running until it notices) and each must only remove its own entry.
pub type InFlightJobId = u64;

#[derive(Debug)]
enum DispatchedJob {
    Device { hash: u64, root: CanonPath, bases: HashMap<CanonPath, SystemTime> },
    Isolated(CanonPath),
    Linter,
}

#[derive(Default)]
struct QueueState {
    queued: Vec<QueuedJob>,
    dispatched: HashMap<InFlightJobId, DispatchedJob>,
}
// Queue up analysis tasks and execute them on the same thread (this is slower
// than executing in parallel, but allows us to skip indexing tasks).
pub struct AnalysisQueue {
    state: Arc<Mutex<QueueState>>,
    // Handle to the worker thread where we handle analysis tasks.
    worker_thread: Thread,
}

impl AnalysisQueue {
    // Create a new queue and start the worker thread.
    pub fn init(no_more_work: Arc<AtomicBool>, server_notify: channel::Sender<ServerToHandle>) -> AnalysisQueue {
        let state = Arc::default();
        let worker_thread = thread::spawn({
            let state = Arc::clone(&state);
            move || AnalysisQueue::run_worker_thread(no_more_work, state, server_notify)
        })
        .thread()
        .clone();

        AnalysisQueue { state, worker_thread }
    }

    pub fn enqueue_linter_job(&self,
                              storage: &mut AnalysisStorage,
                              cfg: LintCfg,
                              vfs: &Vfs,
                              file: CanonPath,
                              tracking_token: JobToken) -> bool {
        match LinterJob::new(tracking_token, storage, cfg, vfs, file) {
            Ok(newjob) => {
                self.enqueue(newjob.into());
                true
            },
            Err(desc) => {
                error!("Failed to enqueue Linter job: {}", desc);
                false
            }
        }
    }

    pub fn enqueue_isolated_job(&self,
                                storage: &mut AnalysisStorage,
                                vfs: &Vfs,
                                context: Option<CanonPath>,
                                path: CanonPath,
                                client_path: PathBuf,
                                tracking_token: JobToken) -> bool {
        match IsolatedAnalysisJob::new(tracking_token,
                                       storage,
                                       context,
                                       vfs,
                                       path,
                                       client_path) {
            // NOTE: An enqueued isolated job is always considered newer
            // than an ongoing one, so we always queue
            Ok(newjob) => {
                debug!("Enqueued isolated analysis job of {}",
                       newjob.path.as_str());
                self.enqueue(newjob.into());
                true
            },
            Err(desc) => {
                error!("Failed to enqueue isolated job: {}", desc);
                false
            }
        }
    }

    // Returns true if job actually queued
    pub fn enqueue_device_job(&self,
                              storage: &mut AnalysisStorage,
                              device: &CanonPath,
                              bases: HashSet<CanonPath>,
                              tracking_token: JobToken,
                              device_analysis_options: DeviceAnalysisJobOptions) -> bool {
        match DeviceAnalysisJob::new(tracking_token, storage, bases, device, device_analysis_options) {
            Ok(newjob) => {
                // Skip if an in-flight job already covers these bases,
                // i.e. no base is missing from it or newer than in it
                let covered = self.state.lock().unwrap().dispatched.values()
                    .filter_map(|job| match job {
                        DispatchedJob::Device { hash, bases, .. } if *hash == newjob.hash => Some(bases),
                        _ => None,
                    })
                    .any(|previous_bases| newjob.bases.iter().all(
                        |base| previous_bases.get(&base.stored.path)
                            .is_some_and(|old_base_timestamp|
                                         !timestamp_is_newer(
                                             base.timestamp,
                                             *old_base_timestamp))));
                if covered {
                    debug!("Skipped enqueueing device analysis job of \
                            {:?}, no new dependencies", device);
                    return false;
                }
                debug!("Enqueued device analysis job of {:?}", device);
                self.enqueue(newjob.into());
                true
            },
            Err(desc) => {
                error!("Failed to create device analysis job; {}", desc);
                false
            }
        }
    }

    fn enqueue(&self, queuedjob: QueuedJob) {
        trace!("enqueue job");

        {
            let mut state = self.state.lock().unwrap();
            let queue = &mut state.queued;
            // Remove any analysis jobs which this job obsoletes.
            trace!("Pre-prune queue len: {}", queue.len());
            queue.retain(|j|j.hash() != queuedjob.hash());
            trace!("Post-prune queue len: {}", queue.len());
            queue.push(queuedjob);
        }

        self.worker_thread.unpark();
    }

    fn run_worker_thread(no_more_work: Arc<AtomicBool>,
                         state: Arc<Mutex<QueueState>>,
                         server_notify: channel::Sender<ServerToHandle>) {
        let mut next_job_id: InFlightJobId = 0;
        loop {
            if no_more_work.load(std::sync::atomic::Ordering::SeqCst) {
                thread::park();
                continue;
            }
            let job = {
                let mut state = state.lock().unwrap();
                if state.queued.is_empty() {
                    drop(state);
                    thread::park();
                    continue;
                }
                let job = state.queued.remove(0);
                let dispatched = match &job {
                    QueuedJob::DeviceAnalysisJob(job) => DispatchedJob::Device {
                        hash: job.hash,
                        root: job.root.path.clone(),
                        bases: job.bases.iter().map(|base| (base.stored.path.clone(), base.timestamp)).collect(),
                    },
                    QueuedJob::IsolatedAnalysisJob(job) => DispatchedJob::Isolated(job.path.clone()),
                    QueuedJob::FileLinterJob(_) => DispatchedJob::Linter,
                    QueuedJob::Terminate => return,
                };
                state.dispatched.insert(next_job_id, dispatched);
                job
            };
            let job_id = next_job_id;
            next_job_id += 1;
            let synchronous = matches!(job, QueuedJob::FileLinterJob(_));
            let notify = server_notify.clone();
            let run = move || {
                let outcome = match job {
                    QueuedJob::IsolatedAnalysisJob(job) => job.process(),
                    QueuedJob::DeviceAnalysisJob(job) => job.process(),
                    QueuedJob::FileLinterJob(job) => job.process(),
                    QueuedJob::Terminate => unreachable!(),
                };
                notify.send(ServerToHandle::JobFinished(job_id, outcome)).ok();
            };
            if synchronous {
                run();
            } else {
                thread::spawn(run);
            }
        }
    }

    pub(crate) fn retire(&self, job_id: InFlightJobId) {
        let removed = self.state.lock().unwrap().dispatched.remove(&job_id);
        assert!(removed.is_some());
    }

    pub fn has_work(&self) -> bool {
        let state = self.state.lock().unwrap();
        !state.queued.is_empty() || !state.dispatched.is_empty()
    }

    pub fn has_isolated_work(&self) -> bool {
        let state = self.state.lock().unwrap();
        state.queued.iter().any(|job| matches!(job, QueuedJob::IsolatedAnalysisJob(_)))
            || state.dispatched.values().any(|job| matches!(job, DispatchedJob::Isolated(_)))
    }

    pub fn has_device_work(&self) -> bool {
        let state = self.state.lock().unwrap();
        state.queued.iter().any(|job| matches!(job, QueuedJob::DeviceAnalysisJob(_)))
            || state.dispatched.values().any(|job| matches!(job, DispatchedJob::Device { .. }))
    }

    pub fn working_on_isolated_for_paths(&self, paths: &HashSet<CanonPath>)
                                         -> bool {
        let state = self.state.lock().unwrap();
        state.queued.iter().any(|job| matches!(job, QueuedJob::IsolatedAnalysisJob(job) if paths.contains(&job.path)))
            || state.dispatched.values().any(|job| matches!(job, DispatchedJob::Isolated(path) if paths.contains(path)))
    }
    // NOTE: it is caller responsibility to check for device dependencies
    pub fn working_on_device_for_paths(&self, paths: &HashSet<CanonPath>)
                                       -> bool {
        let state = self.state.lock().unwrap();
        state.queued.iter().any(|job| matches!(job, QueuedJob::DeviceAnalysisJob(job) if paths.contains(&job.root.path)))
            || state.dispatched.values().any(|job| matches!(job, DispatchedJob::Device { root, .. } if paths.contains(root)))
    }
}

impl RefUnwindSafe for AnalysisQueue {}

impl Drop for AnalysisQueue {
    fn drop(&mut self) {
        if let Ok(mut state) = self.state.lock() {
            state.queued.push(QueuedJob::Terminate);
            self.worker_thread.unpark();
        }
    }
}

#[derive(Debug)]
enum QueuedJob {
    IsolatedAnalysisJob(Box<IsolatedAnalysisJob>),
    FileLinterJob(Box<LinterJob>),
    DeviceAnalysisJob(Box<DeviceAnalysisJob>),
    Terminate,
}

impl From<IsolatedAnalysisJob> for QueuedJob {
    fn from(job: IsolatedAnalysisJob) -> Self {
        QueuedJob::IsolatedAnalysisJob(Box::new(job))
    }
}

impl From<LinterJob> for QueuedJob {
    fn from(job: LinterJob) -> Self {
        QueuedJob::FileLinterJob(Box::new(job))
    }
}

impl From<DeviceAnalysisJob> for QueuedJob {
    fn from(job: DeviceAnalysisJob) -> Self {
        QueuedJob::DeviceAnalysisJob(Box::new(job))
    }
}

impl QueuedJob {
    fn hash(&self) -> Option<u64> {
        match self {
            QueuedJob::IsolatedAnalysisJob(job) => Some(job.hash),
            QueuedJob::DeviceAnalysisJob(job) => Some(job.hash),
            QueuedJob::FileLinterJob(job) => { Some(job.hash) },
            QueuedJob::Terminate => None,
        }
    }
}

// An analysis task to be queued and executed by `AnalysisQueue`.
#[derive(Debug)]
pub struct IsolatedAnalysisJob {
    path: CanonPath,
    client_path: PathBuf,
    timestamp: SystemTime,
    report: ResultChannel,
    content: TextFile,
    context: Option<CanonPath>,
    hash: u64,
    token: JobToken,
}

impl IsolatedAnalysisJob {
    fn new(token: JobToken,
           analysis: &mut AnalysisStorage,
           context: Option<CanonPath>,
           vfs: &Vfs,
           path: CanonPath,
           client_path: PathBuf)
           -> Result<IsolatedAnalysisJob, String> {

        // TODO: Use some sort of timestamp from VFS instead of systemtime
        let timestamp = SystemTime::now();
        // We make a hash from the device path
        let mut hasher = DefaultHasher::new();
        Hash::hash(&path, &mut hasher);
        let hash = hasher.finish();
        // TODO: error handling
        let content = vfs.snapshot_file(&path)?;
        Ok(IsolatedAnalysisJob {
            path,
            client_path,
            timestamp,
            report: analysis.report.clone(),
            hash,
            context,
            content,
            token,
        })
    }

    fn process(self) -> AnalysisOutcome {
        info!("Started work on isolated analysis of {}", self.path.as_str());
        match IsolatedAnalysis::new(&self.path,
                                    &self.client_path,
                                    self.content,
                                    self.token.status) {
            Ok(analysis) => {
                let new_context = if analysis.is_device_file() {
                    Some(self.path.clone())
                } else {
                    self.context.clone()
                };
                let import_paths = analysis.get_import_names();
                self.report.send(TimestampedStorage::make_timestamped(
                    self.timestamp,
                    analysis)).ok();
                return AnalysisOutcome::IsolatedAnalysisDone(
                    self.path.clone(),
                    new_context,
                    import_paths
                );
            },
            Err(AnalysisError::VFSError(e)) => {
                error!("Failed to create isolated analysis: {}", e);
                // TODO: perhaps collect this for reporting to server
            },
            Err(AnalysisError::Cancelled) => {
                debug!("Isolated analysis of {} was cancelled", self.path.as_str());
            }
        }
        AnalysisOutcome::AnalysisJobExited
    }
}

// An analysis task to be queued and executed by `AnalysisQueue`.
#[derive(Debug)]
pub struct DeviceAnalysisJob {
    bases: Vec<TimestampedStorage<IsolatedAnalysis>>,
    root: IsolatedAnalysis,
    import_sources: HashMap<Import, CanonPath>,
    timestamp: SystemTime,
    report: ResultChannel,
    hash: u64,
    token: JobToken,
    device_analysis_options: DeviceAnalysisJobOptions,
}

impl DeviceAnalysisJob {
    fn new(token: JobToken,
           analysis: &mut AnalysisStorage,
           bases: HashSet<CanonPath>,
           root: &CanonPath,
           device_analysis_options: DeviceAnalysisJobOptions)
           -> Result<DeviceAnalysisJob, String> {
        info!("Creating a device analysis job of {:?}", root);
        // TODO: Use some sort of timestamp from VFS instead of systemtime
        let timestamp = SystemTime::now();
        // We make a hash from the sorted paths of the bases
        // NOTE/TODO: Might be a need to consider compiler options too, when
        // they are properly supported
        let mut hasher = DefaultHasher::new();

        let mut sorted_paths: Vec<_> = bases.iter().collect();
        sorted_paths.sort();
        for path in &sorted_paths {
            Hash::hash(path, &mut hasher);
        }
        let hash = hasher.finish();

        trace!("Bases are {:?}", bases.iter().collect::<Vec<&CanonPath>>());
        let root_analysis = analysis.get_isolated_analysis(root)
            .map_err(
                // NOTE/TODO: Could sanity that we fail in an expected way here
                |_|"Failed to get root isolated analysis".to_string())?.clone();
        let (bases, missing) : (Vec<TimestampedStorage<IsolatedAnalysis>>,
                                HashSet<CanonPath>) =
            bases.iter().map(|p|(p, analysis.isolated_analysis.get(p).cloned()))
            .partition_map(|(p, a)|
                           match a {
                               Some(ia) => Either::Left(ia),
                               None => Either::Right((*p).clone()),
                           });
        trace!("Missing bases are {:?}", missing.iter()
               .map(|a|a.as_str()).collect::<Vec<&str>>());
        let mut import_sources: HashMap<Import, CanonPath> = HashMap::default();
        trace!("Dependency map is {:?}", analysis.dependencies);
        trace!("Root is {:?}", root);
        for base in &bases {
            trace!("wants dependencies of {:?}", base.stored.path);
            let import_maps_of_path_at_context =
                analysis.import_map
                .get(&base.stored.path).unwrap()
                .get(&Some(root.clone())).unwrap();
            import_sources.extend(import_maps_of_path_at_context.clone());
        }

        Ok(DeviceAnalysisJob {
            bases,
            root: root_analysis,
            timestamp,
            import_sources,
            report: analysis.report.clone(),
            hash,
            token,
            device_analysis_options,
        })
    }

    fn process(self) -> AnalysisOutcome {
        let root_path = self.root.path.clone();
        info!("Started work on deviceanalysis of {:?}, depending on {:?}",
              self.root.path,
              self.bases.iter().map(|i|&i.stored.path)
              .collect::<Vec<&CanonPath>>());
        match DeviceAnalysis::new(self.root,
                                  self.bases,
                                  self.import_sources,
                                  self.device_analysis_options,
                                  self.token.status) {
            Ok(analysis) => {
                info!("Finished device analysis of {:?}", analysis.name);
                let path = analysis.path.clone();
                self.report.send(TimestampedStorage::make_timestamped(
                    self.timestamp,
                    analysis)).ok();
                return AnalysisOutcome::DeviceAnalysisDone(path);
            },
            // In general, an analysis shouldn't fail to be created
            Err(AnalysisError::VFSError(e)) => {
                error!("Failed to create device analysis: {}", e);
                // TODO: perhaps collect this for reporting to server
            },
            Err(AnalysisError::Cancelled) => {
                debug!("Device analysis of {} was cancelled", root_path.as_str());
            }
        }
        AnalysisOutcome::AnalysisJobExited
    }
}

#[derive(Debug)]
pub struct LinterJob {
    file: CanonPath,
    timestamp: SystemTime,
    report: ResultChannel,
    content: TextFile,
    hash: u64,
    ast: IsolatedAnalysis,
    cfg: LintCfg,
    token: JobToken,
}

impl LinterJob {
    fn new(token: JobToken,
           analysis: &mut AnalysisStorage,
           cfg: LintCfg,
           vfs: &Vfs,
           file: CanonPath)
           -> Result<LinterJob, String> {

        // TODO: Use some sort of timestamp from VFS instead of systemtime
        let timestamp = SystemTime::now();
        let mut hasher = DefaultHasher::new();
        Hash::hash(&file, &mut hasher);
        let hash = hasher.finish();
        if let Ok(isolated_analysis) = analysis.get_isolated_analysis(&file) {
            Ok(LinterJob {
                file: file.to_owned(),
                timestamp,
                report: analysis.report.clone(),
                hash,
                ast: isolated_analysis.to_owned(),
                cfg,
                token,
                content: vfs.snapshot_file(&file)?,
            })
        } else {
            Err("Failed to get isolated analysis to trigger LinterJob".to_string())
        }
    }

    fn process(self) -> AnalysisOutcome {
        debug!("Started work on isolated linting of {:?}", self.file);
        match LinterAnalysis::new(&self.file,
                                  self.content,
                                  self.cfg,
                                  self.ast,
                                  self.token.status) {
            Ok(analysis) => {
                self.report.send(TimestampedStorage::make_timestamped(
                    self.timestamp,
                    analysis)).ok();
                return AnalysisOutcome::LinterDone(self.file.clone());
            },
            Err(AnalysisError::VFSError(e)) => {
                error!("Failed to create isolated linter analysis: {}", e);
            },
            Err(AnalysisError::Cancelled) => {
                debug!("Linter analysis of {} was cancelled", self.file.as_str());
            }
        }
        AnalysisOutcome::AnalysisJobExited
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::time::{Duration, Instant};
    use crate::concurrency::ConcurrentJob;

    const TIMEOUT: Duration = Duration::from_secs(10);

    fn wait_until(what: &str, cond: impl Fn() -> bool) {
        let start = Instant::now();
        while !cond() {
            assert!(start.elapsed() < TIMEOUT,
                    "timed out waiting until {}", what);
            thread::sleep(Duration::from_millis(1));
        }
    }

    fn no_isolated_job_queued(queue: &AnalysisQueue) -> bool {
        !queue.state.lock().unwrap().queued.iter()
            .any(|job| matches!(job, QueuedJob::IsolatedAnalysisJob(_)))
    }

    // We just need some file for the canonpath, content is irrelevant
    fn existing_file() -> PathBuf {
        PathBuf::from(env!("CARGO_MANIFEST_DIR"))
            .join("src")
            .join("actions")
            .join("analysis_queue.rs")
    }

    fn expect_completion(rx: &channel::Receiver<ServerToHandle>, what: &str,
                         pred: impl Fn(&AnalysisOutcome) -> bool) -> InFlightJobId {
        match rx.recv_timeout(TIMEOUT).expect(what) {
            ServerToHandle::JobFinished(id, outcome) if pred(&outcome) => id,
            other => panic!("expected {}, got {:?}", what, other),
        }
    }

    #[test]
    fn linter_counts_as_work_until_completion_is_handled() {
        let file = existing_file();
        let path = CanonPath::from_path_buf(file.clone()).unwrap();
        let vfs = Vfs::new();
        vfs.set_file(&path, "dml 1.4;\ndevice dev;\n");
        let (_job, token) = ConcurrentJob::new();
        let ast = IsolatedAnalysis::new(&path, &file, vfs.snapshot_file(&path).unwrap(),
                                        token.status.clone())
            .unwrap_or_else(|_| panic!("failed to build isolated analysis for linting"));
        let (notify_tx, notify_rx) = channel::unbounded();
        let (report_tx, report_rx) = channel::bounded(0);
        let mut storage = AnalysisStorage::init(notify_tx.clone());
        storage.report = report_tx;
        storage.isolated_analysis.insert(path.clone(), TimestampedStorage::make_timestamped(
            SystemTime::now(), ast));
        let queue = AnalysisQueue::init(Arc::new(AtomicBool::new(false)), notify_tx);
        assert!(queue.enqueue_linter_job(&mut storage, LintCfg::default(), &vfs,
                                         path.clone(), token));

        wait_until("the linter is dispatched", || queue.state.lock().unwrap().queued.is_empty());
        assert!(queue.has_work());
        report_rx.recv_timeout(TIMEOUT).expect("no lint result");
        let id = expect_completion(&notify_rx, "lint completion",
            |msg| matches!(msg, AnalysisOutcome::LinterDone(file) if *file == path));
        assert!(queue.has_work(), "completion has not been handled yet");
        queue.retire(id);
        assert!(!queue.has_work());
    }

    // Two isolated jobs on the same file are in flight at once. Each job
    // reports its result on its own rendezvous channel, so the test decides
    // which job finishes first.
    #[test]
    fn job_stays_in_flight_when_an_older_job_on_its_file_exits() {
        let file = existing_file();
        let path = CanonPath::from_path_buf(file.clone()).unwrap();
        let paths: HashSet<CanonPath> = std::iter::once(path.clone()).collect();

        let (notify_tx, notify_rx) = channel::unbounded();
        let (older_report_tx, older_report_rx) = channel::bounded(0);
        let (newer_report_tx, newer_report_rx) = channel::bounded(0);
        let mut storage = AnalysisStorage::init(notify_tx.clone());
        storage.report = older_report_tx;
        let queue = AnalysisQueue::init(Arc::new(AtomicBool::new(false)),
                                        notify_tx);
        let vfs = Vfs::new();
        vfs.set_file(&path, "dml 1.4;\ndevice dev;\n");

        let (mut older_job, older_token) = ConcurrentJob::new();
        assert!(queue.enqueue_isolated_job(&mut storage, &vfs, None,
                                           path.clone(), file.clone(),
                                           older_token));
        wait_until("the older job is dispatched",
                   || no_isolated_job_queued(&queue));

        storage.report = newer_report_tx;
        let (mut newer_job, newer_token) = ConcurrentJob::new();
        assert!(queue.enqueue_isolated_job(&mut storage, &vfs, None,
                                           path.clone(), file.clone(),
                                           newer_token));
        wait_until("the newer job is dispatched",
                   || no_isolated_job_queued(&queue));

        older_report_rx.recv_timeout(TIMEOUT)
            .expect("no result from the older job");
        let older_id = expect_completion(&notify_rx, "the older job's analysis",
            |msg| matches!(msg, AnalysisOutcome::IsolatedAnalysisDone(..)));
        queue.retire(older_id);
        // The newer job is still blocked reporting its result.
        assert!(queue.has_isolated_work());
        assert!(queue.working_on_isolated_for_paths(&paths));
        assert!(queue.has_work());

        newer_report_rx.recv_timeout(TIMEOUT)
            .expect("no result from the newer job");
        let newer_id = expect_completion(&notify_rx, "the newer job's analysis",
            |msg| matches!(msg, AnalysisOutcome::IsolatedAnalysisDone(..)));
        assert_ne!(older_id, newer_id);
        queue.retire(newer_id);
        assert!(!queue.has_isolated_work());
        assert!(!queue.working_on_isolated_for_paths(&paths));
        wait_until("the queue has no work", || !queue.has_work());

        older_job.kill();
        newer_job.kill();
    }

    #[test]
    fn early_cancelled_isolated_job_exits_and_leaves_no_work() {
        let file = existing_file();
        let path = CanonPath::from_path_buf(file.clone()).unwrap();
        let paths: HashSet<CanonPath> = std::iter::once(path.clone()).collect();

        let (notify_tx, notify_rx) = channel::unbounded();
        let mut storage = AnalysisStorage::init(notify_tx.clone());
        let queue = AnalysisQueue::init(Arc::new(AtomicBool::new(false)),
                                        notify_tx);
        let vfs = Vfs::new();
        vfs.set_file(&path, "dml 1.4;\ndevice dev;\n");

        let (mut job, token) = ConcurrentJob::new();
        job.kill();
        assert!(queue.enqueue_isolated_job(&mut storage, &vfs, None,
                                           path, file, token));

        let id = expect_completion(&notify_rx, "the cancelled job's exit",
            |msg| *msg == AnalysisOutcome::AnalysisJobExited);
        assert!(queue.has_work());
        queue.retire(id);
        assert!(storage.results.try_recv().is_err());
        assert!(!queue.has_isolated_work());
        assert!(!queue.working_on_isolated_for_paths(&paths));
        wait_until("the queue has no work", || !queue.has_work());
    }
}
