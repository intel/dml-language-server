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
use crate::server::ServerToHandle;

use crate::logging::{info, debug, trace, error};
use crossbeam::channel;

// In-flight jobs are keyed by a per-dispatch id rather than by job hash, since
// several jobs with the same hash can be in flight at once (a cancelled job
// keeps running until it notices) and each must only remove its own entry.
type InFlightJobId = u64;
// Maps in-process device jobs to their hash, device, and the timestamps of
// their dependencies
type InFlightDeviceJobTracker = HashMap<InFlightJobId,
                                        (u64, CanonPath,
                                         HashMap<CanonPath, SystemTime>)>;
type InFlightIsolatedJobTracker = HashMap<InFlightJobId, CanonPath>;
// Queue up analysis tasks and execute them on the same thread (this is slower
// than executing in parallel, but allows us to skip indexing tasks).
pub struct AnalysisQueue {
    queue: Arc<Mutex<Vec<QueuedJob>>>,
    // Need this so we do not queue up redundant jobs
    // TODO: Allow us to cancel in-flight jobs if they are going to be
    // made redundant by a later job
    device_tracker: Arc<Mutex<InFlightDeviceJobTracker>>,
    isolated_tracker: Arc<Mutex<InFlightIsolatedJobTracker>>,
    // Handle to the worker thread where we handle analysis tasks.
    worker_thread: Thread,
}

impl AnalysisQueue {
    // Create a new queue and start the worker thread.
    pub fn init(no_more_work: Arc<AtomicBool>, server_notify: channel::Sender<ServerToHandle>) -> AnalysisQueue {
        let queue = Arc::default();
        let device_tracker = Arc::default();
        let isolated_tracker = Arc::default();
        let worker_thread = thread::spawn({
            let queue = Arc::clone(&queue);
            let device_tracker = Arc::clone(&device_tracker);
            let isolated_tracker = Arc::clone(&isolated_tracker);
            || AnalysisQueue::run_worker_thread(no_more_work,
                                                queue,
                                                device_tracker,
                                                isolated_tracker,
                                                server_notify)
        })
        .thread()
        .clone();

        AnalysisQueue { queue, worker_thread, device_tracker, isolated_tracker }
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
                let covered = self.device_tracker.lock().unwrap().values()
                    .filter(|(hash, _, _)| *hash == newjob.hash)
                    .any(|(_, _, previous_bases)| newjob.bases.iter().all(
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
            let mut queue = self.queue.lock().unwrap();
            // Remove any analysis jobs which this job obsoletes.
            trace!("Pre-prune queue len: {}", queue.len());
            queue.retain(|j|j.hash() != queuedjob.hash());
            trace!("Post-prune queue len: {}", queue.len());
            queue.push(queuedjob);
        }

        self.worker_thread.unpark();
    }

    fn run_worker_thread(no_more_work: Arc<AtomicBool>,
                         queue: Arc<Mutex<Vec<QueuedJob>>>,
                         device_tracker: Arc<Mutex<InFlightDeviceJobTracker>>,
                         isolated_tracker: Arc<Mutex<InFlightIsolatedJobTracker>>,
                         server_notify: channel::Sender<ServerToHandle>) {
        let mut next_job_id: InFlightJobId = 0;
        loop {
            if no_more_work.load(std::sync::atomic::Ordering::SeqCst) {
                thread::park();
                continue;
            }
            let job_id = next_job_id;
            next_job_id += 1;
            let job = {
                let mut queue = queue.lock().unwrap();
                if queue.is_empty() {
                    trace!("Worker thread: Queue empty");
                    None
                } else {
                    // We peek first here, so we can make sure the job is always
                    // either in the queue or the flight tracker, and as such
                    // we avoid double job queueing
                    match queue.first() {
                        Some(QueuedJob::DeviceAnalysisJob(job)) => {
                            device_tracker.lock().unwrap().insert(
                                job_id,
                                (job.hash,
                                 job.root.path.clone(),
                                 job.bases.iter().map(
                                     |base|(base.stored.path.clone(),
                                            base.timestamp)).collect()));
                        },
                        Some(QueuedJob::IsolatedAnalysisJob(job)) => {
                            isolated_tracker.lock().unwrap()
                                .insert(job_id, job.path.clone());
                        },
                        _ => (),
                    }

                    let job = queue.remove(0);
                    match &job {
                        QueuedJob::IsolatedAnalysisJob(_) |
                        QueuedJob::DeviceAnalysisJob(_) |
                        QueuedJob::FileLinterJob(_) =>
                            queue.push(QueuedJob::Sentinel),
                        _ => (),
                    }

                    Some(job)
                }
            };

            match job {
                Some(QueuedJob::Terminate) => return,
                Some(QueuedJob::IsolatedAnalysisJob(job)) => {
                    thread::spawn({
                        let iso_tracker = Arc::clone(&isolated_tracker);
                        let notify = server_notify.clone();
                        move ||{
                            let res = job.process();
                            iso_tracker.lock().unwrap().remove(&job_id);
                            notify.send(res).ok();
                        }});
                },
                Some(QueuedJob::FileLinterJob(job)) => {
                    server_notify.send(job.process()).ok();
                },
                Some(QueuedJob::DeviceAnalysisJob(job)) => {
                    thread::spawn({
                        let dev_tracker = Arc::clone(&device_tracker);
                        let notify = server_notify.clone();
                        move ||{
                            let res = job.process();
                            dev_tracker.lock().unwrap().remove(&job_id);
                            notify.send(res).ok();
                        }});
                },
                Some(QueuedJob::Sentinel) => {
                    trace!("Consumed sentinel");
                    // The server may have gone to sleep with only the sentinel left.
                    server_notify.send(ServerToHandle::AnalysisQueueChanged).ok();
                },
                None => thread::park(),
            }
        }
    }

    pub fn has_work(&self) -> bool {
        let queue_lock = self.queue.lock().unwrap();
        let device_lock = self.device_tracker.lock().unwrap();
        let isolated_lock = self.isolated_tracker.lock().unwrap();
        let has_work = !queue_lock.is_empty()
            || !device_lock.is_empty()
            || !isolated_lock.is_empty();
        if has_work {
            trace!("Queue still has work ({:?}, {:?}, {:?})",
                   queue_lock, device_lock, isolated_lock);
        }
        has_work
    }

    pub fn has_isolated_work(&self) -> bool {
        {
            let queue_lock = self.queue.lock().unwrap();
            for job in queue_lock.iter() {
                if matches!(job, QueuedJob::IsolatedAnalysisJob(_)) {
                    return true;
                }
            }
        }
        let isolated_lock = self.isolated_tracker.lock().unwrap();
        !isolated_lock.is_empty()
    }

    pub fn has_device_work(&self) -> bool {
        {
            let queue_lock = self.queue.lock().unwrap();
            for job in queue_lock.iter() {
                if matches!(job, QueuedJob::DeviceAnalysisJob(_)) {
                    return true;
                }
            }
        }
        let device_lock = self.device_tracker.lock().unwrap();
        !device_lock.is_empty()
    }

    pub fn working_on_isolated_for_paths(&self, paths: &HashSet<CanonPath>)
                                         -> bool {
        {
            let queue_lock = self.queue.lock().unwrap();
            for job in queue_lock.iter() {
                if let QueuedJob::IsolatedAnalysisJob(ijob) = job {
                    if paths.contains(&ijob.path) {
                        trace!("Detected there is still isolated \
                                work in queue on {:?}",
                               &ijob.path);
                        return true;
                    }
                }
            }
        }
        {
            let isolated_lock = self.isolated_tracker.lock().unwrap();
            for (_, path) in isolated_lock.iter() {
                if paths.contains(path) {
                    trace!("Detected there is still isolated \
                            work in-flight on {:?}",
                           path);
                    return true;
                }
            }
        }

        false
    }
    // NOTE: it is caller responsibility to check for device dependencies
    pub fn working_on_device_for_paths(&self, paths: &HashSet<CanonPath>)
                                       -> bool {
        {
            let queue_lock = self.queue.lock().unwrap();
            for job in queue_lock.iter() {
                if let QueuedJob::DeviceAnalysisJob(ijob) = job {
                    if paths.contains(&ijob.root.path) {
                        trace!("Detected there is still device \
                                work in queue on {:?}",
                               &ijob.root.path);
                        return true;
                    }
                }
            }
        }
        {
            let device_lock = self.device_tracker.lock().unwrap();
            for (_, path, _) in device_lock.values() {
                if paths.contains(path) {
                    trace!("Detected there is still device \
                            work in-flight on {:?}",
                           path);
                    return true;
                }
            }
        }

        false
    }
}

impl RefUnwindSafe for AnalysisQueue {}

impl Drop for AnalysisQueue {
    fn drop(&mut self) {
        if let Ok(mut queue) = self.queue.lock() {
            queue.push(QueuedJob::Terminate);
        }
    }
}

#[derive(Debug)]
enum QueuedJob {
    IsolatedAnalysisJob(Box<IsolatedAnalysisJob>),
    FileLinterJob(Box<LinterJob>),
    DeviceAnalysisJob(Box<DeviceAnalysisJob>),
    Sentinel,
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
            QueuedJob::Sentinel => Some(0),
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

    fn process(self) -> ServerToHandle {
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
                return ServerToHandle::IsolatedAnalysisDone(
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
        ServerToHandle::AnalysisJobExited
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

    fn process(self) -> ServerToHandle{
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
                return ServerToHandle::DeviceAnalysisDone(path);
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
        ServerToHandle::AnalysisJobExited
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

    fn process(self) -> ServerToHandle{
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
                return ServerToHandle::LinterDone(self.file.clone());
            },
            Err(AnalysisError::VFSError(e)) => {
                error!("Failed to create isolated linter analysis: {}", e);
            },
            Err(AnalysisError::Cancelled) => {
                debug!("Linter analysis of {} was cancelled", self.file.as_str());
            }
        }
        ServerToHandle::AnalysisJobExited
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
        !queue.queue.lock().unwrap().iter()
            .any(|job| matches!(job, QueuedJob::IsolatedAnalysisJob(_)))
    }

    // We just need some file for the canonpath, content is irrelevant
    fn existing_file() -> PathBuf {
        PathBuf::from(env!("CARGO_MANIFEST_DIR"))
            .join("src")
            .join("actions")
            .join("analysis_queue.rs")
    }

    fn expect(rx: &channel::Receiver<ServerToHandle>,
              what: &str,
              pred: impl Fn(&ServerToHandle) -> bool) {
        let deadline = Instant::now() + TIMEOUT;
        loop {
            let message = rx.recv_deadline(deadline)
                .unwrap_or_else(|e| panic!("no message for {}: {}", what, e));
            if pred(&message) {
                return;
            }
            assert_eq!(message, ServerToHandle::AnalysisQueueChanged,
                       "expected {}, got {:?}", what, message);
        }
    }

    #[test]
    fn consuming_the_last_sentinel_wakes_the_server() {
        let (notify_tx, notify_rx) = channel::unbounded();
        let queue = AnalysisQueue::init(Arc::new(AtomicBool::new(false)),
                                        notify_tx);

        queue.enqueue(QueuedJob::Sentinel);

        expect(&notify_rx, "the sentinel removal",
               |m| *m == ServerToHandle::AnalysisQueueChanged);
        assert!(!queue.has_work());
        queue.enqueue(QueuedJob::Terminate);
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
        expect(&notify_rx, "the older job's analysis",
               |m| matches!(m, ServerToHandle::IsolatedAnalysisDone(..)));
        // The newer job is still blocked reporting its result.
        assert!(queue.has_isolated_work());
        assert!(queue.working_on_isolated_for_paths(&paths));
        assert!(queue.has_work());

        newer_report_rx.recv_timeout(TIMEOUT)
            .expect("no result from the newer job");
        expect(&notify_rx, "the newer job's analysis",
               |m| matches!(m, ServerToHandle::IsolatedAnalysisDone(..)));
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

        expect(&notify_rx, "the cancelled job's exit",
               |m| *m == ServerToHandle::AnalysisJobExited);
        assert!(storage.results.try_recv().is_err());
        assert!(!queue.has_isolated_work());
        assert!(!queue.working_on_isolated_for_paths(&paths));
        wait_until("the queue has no work", || !queue.has_work());
    }
}
