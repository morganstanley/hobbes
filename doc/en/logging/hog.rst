.. _hog:

Consuming logs with hog
***********************

When our producer code runs and starts logging, it initialises a shared memory region of the appropriate size and with a name which is visible to Hobbes logging consumers.

The producer creates that region for its own account alone (mode ``0600``), so ``hog`` has to run as the same account as the producer, or as root. To let a ``hog`` that runs as another account in the producer's group consume it, start the producer with ``HOBBES_STORE_SHM_ACCESS=group`` in its environment; the region is then created with mode ``0660``, and ``hog`` has to be a member of the group the producer runs as, with a umask (``002``, say) that leaves its group socket writable by the producer's account. This is a breaking change for a ``hog`` that ran as another account and relied on the producer's umask (or, on macOS, on nothing at all) to open the region. The security chapter says what this does and does not keep out.

Over time, as the application logs, the ringbuffer which backs onto the shared memory region will fill up, and depending on the reliability semantics specified in the ``DEFINE_STORAGE_GROUP`` invocation, further writes will either block or fail.

To prevent this from happening, a performant consumer must service the queue and provide further processing for log messages. One such consumer which is pre-written with some solid default behaviour is ``hog``.

hog
---

::

  $ hog
  hog : record structured data locally or to a remote process

    usage: hog [-d <dir>] [-g group+] [-p t s host:port+] [-s port] [-c] [-m <dir>]
  where
    -d <dir>          : decides where structured data (or temporary data) is stored
    -g group+         : decides which data to record from memory on this machine
    -p t s host:port+ : decides to send data to remote process(es) every t time units or every s uncompressed bytes written
    -s port           : decides to receive data on the given port
    -c                : decides to store equally-typed data across processes in a single file
    -m <dir>          : decides where to place the domain socket for producer registration

Hog is reponsible for consuming messages from a particular LogGroup and coordinating their onward flow. Options are:

  #. Write messages to local disk. The default logfile directory is ``./$groupname``, and this can be overridden with ``-d``.
  #. Write messages to a remote hog process, running on a server described with ``-p``

Conversely, Hog is also able to receive log messages from a remote process with ``-s``.

.. _hog_logging_to_disk:

Logging to disk with hog
------------------------

If we take our log message driver application from the :ref:`previous section <hobbes_simple_logging_example>`, start a Hog listener on the same LogGroup and then start the driver, we'll see something like the following:

::
  
  $ hog -g SimpleLogger
  [2018-01-01T09:00:00.867323]: hog running in mode : |local={ dir="./$GROUP/$DATE/data", serverDir="/var/tmp" groups={"SimpleLogger"} }|
  [2018-01-01T09:00:00.867536]: install a monitor for the SimpleLogger group
  [2018-01-01T09:00:01.637614]: new connection for 'SimpleLogger'
  [2018-01-01T09:00:01.733374]: queue registered for group 'SimpleLogger' from 3817:3817, cmd 0
  [2018-01-01T09:00:01.912325]:  ==> FirstEvent :: () (#0)
  [2018-01-01T09:00:01.969274]:  ==> SecondEvent :: [:char|10L:] (#1)
  [2018-01-01T09:00:02.009241]:  ==> log :: <any of the above>
  [2018-01-01T09:00:02.129401]: finished preparing statements, writing data to './SimpleLogger/2018.01.01/data.log'

This output tells us a couple of things:

  #. Firstly, Hog is running in local mode, meaning that it's going to consume messages from the Hobbes ringbuffer in memory and write them out to disk;
  #. When the driver application starts we get some state information about the LogGroup, and the message types;
  #. Hog has been able to determine the message names and, crucially, their types.

When hog can't store what a producer logs
-----------------------------------------

Hog reads each producer thread's queue in a session of its own. If a session ends with an error (hog refuses the type of a statement, say, or can't write to its log file), only that session ends, whether hog is storing to local disk or sending to another host with ``-p``. Every other producer and group carries on. The error is logged with the name of the group:

::

  error in log session for group 'SimpleLogger', this session has ended (queue '/SimpleLogger.3817.3817'): rejected log session: ...
  discarding what is logged for group 'SimpleLogger' to queue '/SimpleLogger.3817.3817' until its producer disconnects

From then on, hog **discards** whatever is logged to that queue, so that a producer with a ``Reliable`` storage group isn't blocked by a queue that nobody reads. The producer isn't told, so watch hog's output for these messages. What was stored before the error stays in the log file, and with ``-p`` what was read before the error is still sent.

With ``-c``, producers of equally-typed data share one log file. If storing one producer's transaction fails, that producer's session ends, and the file is finished, since it may have been left with part of that transaction. The other producers carry on in a new file. A cause that they all share, such as a full disk, ends each of their sessions as it reaches them.

With ``-p``, a session also ends if its data can't be written to disk to be sent (hog used to lose such data without saying so, or exit). If the last of what was read can't be put where it would be sent from, hog logs the name of the directory that still has it, and tries to recover the session the next time it starts.

Hog doesn't retry a session that has failed. Once the cause is fixed, restart the producer (or hog, to which the producer then connects again): each new registration gets a new session.

The one case where a producer can still block is a queue whose shared memory is itself corrupt, because hog can't tell what to take out of it. Hog logs that it can't discard from the queue.

Reading logs from remote processes with hog
-------------------------------------------

You can use two instances of hog to send Hobbes log messages from one host to another. The setup is simple:

On the logging host
~~~~~~~~~~~~~~~~~~~

On the host where the application is logging, invoke ``hog`` with the ``-p`` parameter as follows:

::

  $ hog -g SimpleLogger -p $t $s $h:$p --auth none

Where:

  - ``$t`` is the time in seconds between sent messages
  - ``$s`` is the buffer size in *uncompressed* bytes before which a message is sent
  - ``$h:$p`` is the host and port on which the receiving instance of hog is running.
  - ``--auth`` says how the two instances authenticate each other, and is required on both. ``none`` is the built-in plaintext transport, which authenticates nobody: use it only where every host that can reach the receiver is trusted. A build of hog can add other modes (see ``doc/en/hog-custom-transport.md``), and a build configured with ``HOBBES_REQUIRE_NETREPL_AUTH`` refuses ``none``.

.. note::

  Messages are sent to the receiving host *at least* as often as ``$t``. If ``$s`` bytes are ready to be sent, this will happen regardless of the time since the last message.


For example:

::

  myhost $ hog -g SimpleLogger -p 1 100 anotherhost:10101 --auth none
  [2018-09-26T15:03:12.126732]: hog running in mode : |batchsend={ dir="./$GROUP/$DATE/data", serverDir="/var/folders/pp/g8vs2j610l5fsy8lqlbh_8tm0000gn/T/", clevel=6, batchsendsize=100B, sendto=["anotherhost:10101"], groups={"SimpleLogger"} }|
  [2018-09-26T15:03:12.128300]: install a monitor for the 'SimpleLogger' group

On the receiving host
~~~~~~~~~~~~~~~~~~~~~

On the receiving host, the setup is very similar to the first case, "Logging to disk". The only difference is that rather than reading messages from the in-memory ring buffer, messages are instead received on a local port.

The setup is simple:

::

  $ hog -g SimpleLogger -s $p --auth none

Where:

  - ``$p`` is the port on which messages are to be received.

For example:

::

  anotherhost $ hog -g SimpleLogger -s 10101 --auth none
  [2018-09-26T15:03:52.277627]: hog running in mode : |batchrecv={ dir="./$GROUP/$DATE/data", localport=10101 }|

Execute the logging driver
~~~~~~~~~~~~~~~~~~~~~~~~~~

Finally, on the logging host, execute your log driver application. You'll see both of the hog processes spring to life, and the receiving host will print the type information of the two messages we sent.