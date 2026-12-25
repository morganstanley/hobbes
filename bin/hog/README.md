# Hog - Hobbes-based logging facilities

## Custom transports (authentication / encryption)

hog talks to the network only through the `NetServer` / `NetConnection` interfaces
(`netserver.H`, `netconnection.H`), obtained from injectable factories in
`network.H` (`setNetServerFactory` / `setNetConnectionFactory`). A consumer can
install its own transport -- e.g. Kerberos/GSSAPI or TLS -- without hog depending
on any auth library, and with no change to the default (plaintext) build. See
[doc/en/hog-custom-transport.md](../../doc/en/hog-custom-transport.md) for a worked
Kerberos example.

## Automatic Fault Detection & Recovery

Automatic fault detection and recovery features are available in Hog by default.
At the moment only batchsend mode recovery is supported. These features are
enabled by default, are fully automated, and can be disabled via the 
`--no-recovery` flag. The main goal of the feature is to allow automatic fault
recovery within batch send mode with as little blocking of resumption of normal operations 
as is possible without compromising data ordering guarantees.


NOTE: Recovery will not work if the following conditions aren't present

 * Shared memory regions must still be available (not persistent across system restarts).
 * Hog statistics log (e.g. hogstat.db) must be accessible in the specified directory.

A session that can't be recovered (because its shared memory region is gone,
for example) is logged with the name of its group and skipped. Hog starts
anyway, and tries that session again the next time it starts.

Without the shared memory region, hog does **not** send what the session had
already written to disk. Those segment files stay in the directory that the
message names (`<dir>/<host:port>/segment-*.gz`, after the `init.gz` that
describes them) until they are sent or removed by other means.

A session's queue and group are logged by its reader and its directory by its
sender, and the two are matched by the reader's thread ID and the times of the
records. Thread IDs can be reused within one run of hog. If the stat file
doesn't say for certain which reader a sender had (a record is missing, or the
clock was set back between two uses of an ID), hog does not guess: reading
another group's queue would file its records in the wrong place. It says
`can't recover the log session that was sending from '<dir>'` and leaves the
files there. Nothing marks such a session as dealt with, so the message is
repeated each time hog starts for as long as the stat file has the session,
and the files stay until they are sent or removed by other means.

Hog may have been killed while it was writing a segment file. When it recovers
the session, the complete transactions in that file are sent as a segment of
their own. If the file has none, it is kept in the same directory as
`.current.hstore.transactions.unreadable` (then `.unreadable.2`, and so on).

Segments are sent in the order of their numbers. One that is being given to
several destinations is called `.pending.segment-*.gz` in each directory until
all of them have it. If hog is killed before that, recovery finishes the job.

Each session's directory is named after the process and thread that read it.
These IDs can be reused, so a new session whose directory already exists gets
another one (`tmp_<pid>-<tid>.2`, for example), and the files left in the first
stay with the session that they belong to.

### Abstract Recovery Process

The process works as follows:
 
 * The Hog batchsend application starts.
 * The statistics log file is scanned to see if any shared memory regions &
   destinations didn't have their data sent to an associated receieve Hog
   session before terminating unexpectedly.
 * The information for any such "faulty" sessions is collected.
 * The new Hog instance attempts to (in chronological order) start of these
   sessions. Recovery can only complete for any given shared memory
   region/destination once, and will only be classed as completed when all data
   has been successfully sent to all required destinations.
 * Once recovery has started, blocking on draining shared memory regions as
   necessary, sending logic is left to complete concurrently, and the Hog
   instance continues to run given the options specified on the command line.
 * Operations as normal.

Sending of data happens in parallel to normal operation, but ordering is 
maintained correctly.

Following are some potential failure scenarios that (with this feature) Hog can
handle appropriately:

### Scenario - Send Failure

 * Batch receive, batch send and logging process all start.
 * Send connects to logging process and begins draining shm to disk.
 * Send connects to receive and begins sending data segments over the network.
 * Send terminates unexpectedly.
 * Send is restarted with the same parameters.
 * Recovery kicks in, starts draining the previous shared memory
   region to disk, and also starts concurrently sending data to the receive
   instance. 
 * Once the reading process catches up to the end of log, it terminates, and
   then Hog resumes normal operation, connecting with the logging process again.
 * The sending process continues as normal.

### Scenario - Engine Failure

 * Batch receive, batch send and logging process all start.
 * Send connects to logging process and begins draining shm to disk.
 * Send connects to receive and begins sending data segments over the network.
 * Logging process terminates unexpectedly.
 * Logging process is restarted.
 * Recovery doesn't need to kick in - send appropriately renegotiates a
   connection with the loggin process and reads shared memory and sends that
   information over the network to receive as expected.

### Scenario - Receive Failure

 * Batch receive, batch send and logging process all start.
 * Send connects to logging process and begins draining shared memory to disk.
 * Send connects to receive and begins sending data segments over the network.
 * Send terminates unexpectedly.
 * Send is restarted with the same parameters.
 * Recovery doesn't need to kick in - send appropriately continues reading the
   shared memory region to disk, reconnecting to batch recv where possible.
   If send terminates before doing so, this session will be automatically
   recovered upon future attempts at running Hog in send mode.


### Scenario - Logging Process & Send Failure

 * Batch receive, batch send and logging process all start.
 * Send connects to logging process and begins draining shm to disk.
 * Send connects to receive and begins sending data segments over the network.
 * Send terminates unexpectedly.
 * Logging process terminates unexpectedly.
 * Send is restarted with the same parameters.
 * Logging process is restarted.
 * Recovery kicks in, starts draining the previous shared memory
   region to disk, and also starts concurrently sending data to the receive
   instance. 
 * Once the reading process catches up to the end of log, it terminates, and
   then Hog resumes normal operation, connecting with the logging process again.
 * The sending process continues as normal.

