package org.bitcoins.node

import org.apache.pekko.actor.{ActorSystem, Cancellable}
import org.apache.pekko.stream.scaladsl.SourceQueue
import org.bitcoins.asyncutil.AsyncUtil
import org.bitcoins.chain.config.ChainAppConfig
import org.bitcoins.core.api.node.{Peer, PeerManagerApi}
import org.bitcoins.core.config.{MainNet, RegTest, SigNet, TestNet3, TestNet4}
import org.bitcoins.core.p2p.{ServiceIdentifier, VersionMessage}
import org.bitcoins.core.util.StartStopAsync
import org.bitcoins.node.config.NodeAppConfig
import org.bitcoins.node.models.{PeerDAO, PeerDb}
import org.bitcoins.node.networking.peer.{
  ControlMessageHandler,
  PeerConnection,
  PeerMessageSender
}
import org.bitcoins.node.util.BitcoinSNodeUtil

import java.net.{InetAddress, UnknownHostException}
import java.time.Instant
import java.util.concurrent.atomic.{AtomicBoolean, AtomicInteger}
import scala.collection.mutable
import scala.concurrent.duration.{DurationInt, FiniteDuration}
import scala.concurrent.{ExecutionContext, Future}
import scala.io.Source
import scala.util.{Failure, Random, Success, Using}

case class PeerFinder(
    peerManagerApi: PeerManagerApi,
    paramPeers: Vector[Peer],
    queue: SourceQueue[NodeStreamMessage]
)(implicit
    ec: ExecutionContext,
    system: ActorSystem,
    nodeAppConfig: NodeAppConfig,
    chainAppConfig: ChainAppConfig
) extends StartStopAsync[PeerFinder]
    with P2PLogger {

  private val isStarted: AtomicBoolean = new AtomicBoolean(false)

  val controlMessageHandler: ControlMessageHandler =
    ControlMessageHandler(this)

  /** Returns peers by querying each dns seed once. These will be IPv4
    * addresses.
    */
  private lazy val getPeersFromDnsSeeds: Future[Vector[Peer]] = {
    val dnsSeeds = nodeAppConfig.network.dnsSeeds
    val addressesF: Future[Vector[String]] = Future
      .traverse(dnsSeeds) { seed =>
        Future {
          try {
            val r = InetAddress
              .getAllByName(seed)
              .toVector
            r
          } catch {
            case _: UnknownHostException =>
              logger.debug(s"DNS seed $seed is unavailable.")
              Vector.empty[InetAddress]
          }
        }
      }
      .map(_.flatten.distinct.map(_.getHostAddress).toVector)
    addressesF.map(BitcoinSNodeUtil.stringsToPeers(_))

  }

  /** Returns peers from hardcoded addresses taken from
    * https://github.com/bitcoin/bitcoin/blob/master/contrib/seeds/nodes_main.txt
    */
  private def getPeersFromResources: Vector[Peer] = {
    nodeAppConfig.network match {
      case MainNet =>
        Using(Source.fromURL(getClass.getResource("/hardcoded-peers.txt"))) {
          source =>
            val addresses = source
              .getLines()
              .toVector
              .filter(PeerFinder
                .isReachable(_, torEnabled = nodeAppConfig.torConf.enabled))
            val peers = BitcoinSNodeUtil.stringsToPeers(addresses)
            Random.shuffle(peers)
        } match {
          case Success(peers) => peers
          case Failure(e) =>
            logger.error("Failed to read hardcoded peers resource", e)
            Vector.empty
        }
      case TestNet3 | RegTest | SigNet | TestNet4 =>
        Vector.empty

    }

  }

  /** Returns tuple (non-filter peer, filter peers) from all peers stored in
    * database
    */
  private def getPeersFromDb: Future[(Vector[PeerDb], Vector[PeerDb])] = {
    val dbF: Future[Vector[PeerDb]] =
      PeerDAO().findAllWithTorFilter(nodeAppConfig.torConf.enabled)

    val partitionF = dbF.map(
      _.partition(b =>
        !ServiceIdentifier.fromBytes(b.serviceBytes).nodeCompactFilters)
    )

    partitionF.map { p =>
      val sorted1 = p._1.sortBy(_.lastSeen).reverse
      val sorted2 = p._2.sortBy(_.lastSeen).reverse
      (sorted1, sorted2)
    }
  }

  /** Gets last seen peers before a given cool down a period so we don't keep
    * automatically reconnecting to peers we just disconnected
    */
  private def getLastSeenBlockFilterPeers(
      dbSlots: Int
  ): Future[Vector[PeerDb]] = {
    if (nodeAppConfig.enablePeerDiscovery) {
      val cooldown = Instant
        .now()
        .minusMillis(nodeAppConfig.connectionAttemptCooldownPeriod.toMillis)
      for {
        potentialPeerDbs <- getPeersFromDb.map(_._2)
        filtered = potentialPeerDbs.filter(_.lastSeen.isBefore(cooldown))
      } yield Random.shuffle(filtered).take(dbSlots)
    } else {
      Future.successful(Vector.empty)
    }

  }

  /** Returns peers from bitcoin-s.config file unless peers are supplied as an
    * argument to [[PeerManager]] in which case it returns those.
    */
  private def getPeersFromConfig: Vector[Peer] = {
    val addresses = nodeAppConfig.peers.filter(p =>
      nodeAppConfig.torConf.enabled || !p.toString.contains(".onion"))
    addresses
  }

  // for the peers we try
  private val _peerData: mutable.Map[Peer, PeerData] = {
    mutable.Map.empty
  }

  private val _peersToTry: PeerStack = PeerStack()

  private val maxPeerSearchCount: Int = 8

  private val maxStackPush: Int = maxPeerSearchCount * maxPeerSearchCount

  private val initialDelay: FiniteDuration = nodeAppConfig.tryPeersStartDelay

  private val isConnectionSchedulerRunning = new AtomicBoolean(false)

  private var peerConnectionCancellableOpt: Option[Cancellable] = None

  /** How many searches in a row we retried because they connected to nobody.
    * Reset when a search connects to a peer.
    */
  private val failedSearchRetryCount: AtomicInteger = new AtomicInteger(0)

  /** The most searches we retry in a row before leaving it to the health check,
    * so we don't loop while the network is down.
    */
  private val maxFailedSearchRetries: Int = 8

  private val failedSearchRetryDelay: FiniteDuration = 1.second

  private def peerConnectionScheduler(): Cancellable = {
    system.scheduler.scheduleWithFixedDelay(
      initialDelay = initialDelay,
      delay = nodeAppConfig.tryNextPeersInterval
    ) { () =>
      {
        queryForPeerConnections(excludePeers = Set.empty)
        ()
      }
    }
  }

  override def start(): Future[PeerFinder] = {
    if (!isStarted.get()) {
      logger.info(
        s"Starting PeerFinder initialDelay=${initialDelay.toSeconds} seconds tryPeersInterval=${nodeAppConfig.tryNextPeersInterval.toMinutes} minutes paramPeers=$paramPeers"
      )
      val start = System.currentTimeMillis()
      isStarted.set(true)
      failedSearchRetryCount.set(0)
      val peersToTry = (paramPeers ++ getPeersFromConfig).distinct
      val candidates = peersToTry.map(PeerCandidate(_, isPersistent = true))
      // higher priority for param peers
      _peersToTry.pushAll(candidates, priority = 2)

      val peerDiscoveryF = if (nodeAppConfig.enablePeerDiscovery) {
        val startedF = for {
          (dbNonCfPeerDb, dbCfPeerDb) <- getPeersFromDb
          dnsF = {
            if (dbNonCfPeerDb.isEmpty && dbCfPeerDb.isEmpty) {
              getPeersFromDnsSeeds
            } else {
              Future.successful(Vector.empty)
            }
          }
          dbNonCf = dbNonCfPeerDb.map(_.peer(nodeAppConfig.socks5ProxyParams))
          dbCf = dbCfPeerDb
            .take(maxStackPush)
            .map(_.peer(nodeAppConfig.socks5ProxyParams))
          dns <- dnsF
          peersDbs = {
            if (dbNonCf.isEmpty) {
              val shuffle = Random.shuffle(
                (dns ++ getPeersFromResources).take(maxStackPush))
              shuffle
            } else {
              (dbNonCf ++ getPeersFromResources).take(maxStackPush)
            }

          }
        } yield {
          val candidates =
            peersDbs.map(PeerCandidate(_, isPersistent = false))
          _peersToTry.pushAll(candidates, priority = 0)
          val dbCandidates = dbCf.map(PeerCandidate(_, isPersistent = false))
          _peersToTry.pushAll(dbCandidates, priority = 1)
          peerConnectionCancellableOpt = Some(peerConnectionScheduler())
          this
        }

        startedF
      } else {
        logger.info("Peer discovery disabled.")
        peerConnectionCancellableOpt = Some(peerConnectionScheduler())
        Future.successful(this)
      }

      for {
        peerFinder <- peerDiscoveryF
        _ = logger.info(
          s"Done starting PeerFinder, it took ${System.currentTimeMillis() - start}ms"
        )
      } yield peerFinder
    } else {
      logger.warn(s"PeerFinder already started")
      Future.successful(this)
    }
  }

  def connect(peer: Peer): Future[Unit] = {
    logger.info(s"Attempting to connect peer=$peer")
    if (isStarted.get()) {
      tryPeer(peer, isPersistent = true)
    } else {
      logger.warn(
        s"Ignoring connect attempt to peer=$peer as PeerFinder is not started"
      )
      Future.unit
    }
  }

  def reconnect(peer: Peer): Future[Unit] = {
    logger.info(s"Attempting to reconnect peer=$peer")
    if (isStarted.get) {
      tryToReconnectPeer(peer)
    } else {
      logger.warn(
        s"Ignoring reconnect attempt to peer=$peer as PeerFinder is not started"
      )
      Future.unit
    }
  }

  override def stop(): Future[PeerFinder] = {
    if (isStarted.get()) {
      logger.info(s"Stopping PeerFinder")
      isStarted.set(false)
      // stop scheduler
      peerConnectionCancellableOpt.map(_.cancel())
      peerConnectionCancellableOpt = None
      // delete try queue
      _peersToTry.clear()

      val stopF = for {
        _ <- Future.traverse(_peerData.map(_._1))(removePeer(_))
        _ <- AsyncUtil
          .retryUntilSatisfied(
            {
              // there seems to be some sort of bug in mutable.Map.isEmpty
              // convert it to an immutable Map with .toMap and then check isEmpty
              _peerData.toMap.isEmpty
            },
            interval = 1.seconds,
            maxTries = 30
          )
      } yield {
        logger.info(s"Done stopping PeerFinder")
        this
      }

      stopF.failed.foreach { e =>
        logger.error(
          s"Failed to stop peer finder. Peers: ${_peerData.toMap}",
          e
        )
      }
      stopF
    } else {
      logger.warn(s"PeerFinder already stopped")
      Future.successful(this)
    }

  }

  /** creates and initialises a new test peer */
  private def tryPeer(peer: Peer, isPersistent: Boolean): Future[Unit] = {
    logger.debug(s"tryPeer=$peer")
    val peerConnection = PeerConnection(peer, queue)
    val peerMessageSender = PeerMessageSender(peerConnection)
    val pd = isPersistent match {
      case true  => PersistentPeerData(peer, peerMessageSender)
      case false => AttemptToConnectPeerData(peer, peerMessageSender)
    }
    _peerData.put(peer, pd)
    peerConnection.connect()
  }

  private def tryToReconnectPeer(peer: Peer): Future[Unit] = {
    val peerConnection = PeerConnection(peer, queue)
    val peerMessageSender = PeerMessageSender(peerConnection)
    _peerData.put(peer, PersistentPeerData(peer, peerMessageSender))
    peerConnection.reconnect()

  }

  def removePeer(peer: Peer): Future[Option[PeerData]] = {
    Future.successful {
      logger.debug(s"Removing peer=$peer")
      _peerData.remove(peer) // peer must be a member of _peerData
    }
  }

  def setVersionMessage(
      peer: Peer,
      versionMessage: VersionMessage
  ): Unit = {
    _peerData(peer).setVersionMessage(versionMessage)
  }

  def popFromCache(peer: Peer): Option[PeerData] = {
    _peerData.remove(peer)
  }

  def hasPeer(peer: Peer): Boolean = {
    _peerData.contains(peer)
  }

  def getPeerData(peer: Peer): Option[PeerData] = {
    _peerData.get(peer)
  }

  /** Adds peers to try connecting to later. No connection state is created for
    * them until they are tried.
    */
  def addToTry(peers: Vector[PeerCandidate], priority: Int): Unit = {
    _peersToTry.pushAll(peers, priority)
  }

  def onVersionMessage(peer: Peer, versionMsg: VersionMessage): Option[Unit] = {
    getPeerData(peer).map(_.setVersionMessage(versionMsg))
  }

  /** Attempts to connect to various peers on the p2p network. Try to get more
    * peers for our node.
    */
  def queryForPeerConnections(excludePeers: Set[Peer]): Option[Unit] = {
    if (
      isConnectionSchedulerRunning.compareAndSet(false, true) && isStarted.get()
    ) {
      logger.debug(
        s"Attempting to find more peers to connect to... stack.size=${_peersToTry.size}"
      )
      val dbSlots = nodeAppConfig.maxConnectedPeers
      val dbPeersDbF =
        getLastSeenBlockFilterPeers(dbSlots)
      val dnsPeersF =
        if (
          _peersToTry.size < maxPeerSearchCount && nodeAppConfig.enablePeerDiscovery
        ) {
          val pdsF = getPeersFromDnsSeeds
            .map { dnsPeers =>
              val shuffled = Random.shuffle(getPeersFromResources ++ dnsPeers)
              _peersToTry.pushAll(
                shuffled.map(PeerCandidate(_, isPersistent = false)),
                priority = 0)
            }
            .map(_ => ())
          pdsF
        } else {
          Future.unit
        }
      val paramPdsF = for {
        _ <- dnsPeersF
        dbPeersDb <- dbPeersDbF
        dbPeers = dbPeersDb.map(_.peer(nodeAppConfig.socks5ProxyParams))
      } yield {
        val candidates = paramPeers.map(PeerCandidate(_, isPersistent = true))
        val dbCandidates = dbPeers.map(PeerCandidate(_, isPersistent = false))
        _peersToTry.pushAll(candidates ++ dbCandidates, priority = 0)
      }

      val peersToTryF = paramPdsF.map { _ =>
        // in case of less _peersToTry.size than maxPeerSearchCount
        val max = Math.min(maxPeerSearchCount, _peersToTry.size)
        val peers = (0
          .until(max)
          .map(_ => _peersToTry.pop()))
          .distinct
          .filterNot(p => excludePeers.exists(_ == p.peer))
        peers
      }
      // whether we opened a connection to each peer we tried
      val connectedF: Future[Vector[Boolean]] = {
        for {
          peers <- peersToTryF
          _ = logger.debug(s"Trying next set of peers ${peers.map(_.peer)}")
          connected <- {
            Future.traverse(peers.toVector) { p =>
              // check if we already have an active connection
              val triedF = for {
                isDisconnected <- peerManagerApi.isDisconnected(p.peer)
                _ <- {
                  if (isDisconnected) {
                    tryPeer(peer = p.peer, isPersistent = p.isPersistent)
                  } else {
                    // do nothing, we are already connected
                    Future.unit
                  }
                }
              } yield ()
              triedF.transform(tried => Success(tried.isSuccess))
            }
          }
        } yield connected
      }
      connectedF.onComplete {
        case Success(connected) =>
          isConnectionSchedulerRunning.set(false)
          if (connected.contains(true)) {
            failedSearchRetryCount.set(0)
          } else if (connected.nonEmpty) {
            retryFailedSearch(triedCount = connected.size)
          }
        case Failure(err) =>
          isConnectionSchedulerRunning.set(false)
          logger.error(s"Failed to search for peers to connect to", err)
      }
      Some(())
    } else {
      logger.warn(
        s"Skipping this search for peers to connect to, the previous search is still running or PeerFinder is not started. The health check searches again every ${nodeAppConfig.healthCheckInterval.toCoarsest} while we have fewer than ${nodeAppConfig.maxConnectedPeers} compact filter peers"
      )
      None
    }
  }

  /** None of the peers in the last search connected. Most likely they are gone:
    * the database keeps peers we saw years ago. Search again shortly instead of
    * waiting for the next health check, as long as we still need peers.
    */
  private def retryFailedSearch(triedCount: Int): Unit = {
    val needPeers =
      peerManagerApi.peers.size < nodeAppConfig.maxConnectedPeers
    if (isStarted.get() && needPeers) {
      val retryCount = failedSearchRetryCount.incrementAndGet()
      if (retryCount <= maxFailedSearchRetries) {
        logger.info(
          s"Could not connect to any of the $triedCount peers we tried, searching again in ${failedSearchRetryDelay.toCoarsest} (retry $retryCount of $maxFailedSearchRetries)"
        )
        system.scheduler.scheduleOnce(failedSearchRetryDelay) {
          queryForPeerConnections(excludePeers = Set.empty)
          ()
        }
        ()
      } else {
        logger.info(
          s"Could not connect to any of the $triedCount peers we tried, the last $maxFailedSearchRetries searches failed. The health check searches again in ${nodeAppConfig.healthCheckInterval.toCoarsest}"
        )
      }
    } else {
      ()
    }
  }

  override def toString: String = {
    s"PeerFinder(paramPeers=$paramPeers)"
  }
}

object PeerFinder {

  /** Whether we can connect to `address`, a line of `hardcoded-peers.txt`. We
    * can't reach I2P or CJDNS (fc00::/8) peers, and onion peers only over Tor.
    */
  def isReachable(address: String, torEnabled: Boolean): Boolean = {
    val host = address.split('#').head.trim.toLowerCase
    if (host.isEmpty) false
    else if (host.contains(".i2p")) false
    else if (host.startsWith("[fc")) false
    else if (host.contains(".onion")) torEnabled
    else true
  }
}

/** A peer we may try to connect to later. Deliberately holds no connection
  * state: a [[PeerConnection]] is only built when the peer is tried, so the
  * thousands of addresses learned from addr gossip cost nothing until then.
  */
case class PeerCandidate(peer: Peer, isPersistent: Boolean)

case class PeerOrdering(candidate: PeerCandidate, priority: Int, id: Int)

case class PeerStack() {

  implicit private def ordering: Ordering[PeerOrdering] =
    (x: PeerOrdering, y: PeerOrdering) => {
      if (x.priority != y.priority) x.priority.compare(y.priority)
      else x.id.compare(y.id)
    }

  private var id: Int = 0

  private val maxSize = 5000

  private val set: mutable.SortedSet[PeerOrdering] =
    mutable.SortedSet[PeerOrdering]().empty

  def push(candidate: PeerCandidate, priority: Int): Unit = {
    if (set.exists(_.candidate.peer == candidate.peer)) {
      // noop, we already have this peer in our stack
      ()
    } else if (set.size == maxSize) {
      if (set.head.priority < priority) {
        set.remove(set.head)
        add(candidate, priority)
      }
    } else {
      add(candidate, priority)
    }
    ()
  }

  def pop(): PeerCandidate = {
    val last = set.last
    set.remove(last)
    last.candidate
  }

  def size: Int = set.size

  def clear(): Unit = set.clear()

  def pushAll(candidates: Vector[PeerCandidate], priority: Int): Unit = {
    candidates.foreach(push(_, priority))
  }

  private def add(candidate: PeerCandidate, priority: Int): Unit = {
    set.add(PeerOrdering(candidate, priority, id))
    id += 1
  }
}
