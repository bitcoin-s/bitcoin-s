package org.bitcoins.server.util

import org.bitcoins.testkit.util.BitcoinSAsyncTest

import java.util.concurrent.atomic.AtomicBoolean
import scala.concurrent.{Future, Promise}

class InFlightWorkTest extends BitcoinSAsyncTest {

  behavior of "InFlightWork"

  it must "wait for running work, including work that fails" in {
    val inFlight = new InFlightWork
    val first = Promise[Unit]()
    val second = Promise[Unit]()
    val trackedF = inFlight.track(first.future)
    val failedF = inFlight.track(second.future)

    val awaitF = inFlight.awaitRunning()
    assert(!awaitF.isCompleted)
    first.success(())
    second.failure(new RuntimeException("boom"))

    for {
      _ <- awaitF
      _ <- trackedF
      failed <- failedF.failed
    } yield assert(failed.getMessage == "boom")
  }

  it must "not wait for work started after awaitRunning" in {
    val inFlight = new InFlightWork
    val awaitF = inFlight.awaitRunning()
    val later = Promise[Unit]()
    inFlight.track(later.future)
    awaitF.map { _ =>
      assert(!later.isCompleted)
      later.success(())
      succeed
    }
  }

  it must "wait for work whose body is still running" in {
    val inFlight = new InFlightWork
    val gate = Promise[Unit]()
    val evaluated = new AtomicBoolean(false)
    // the work is still running when awaitRunning snapshots, so awaitRunning
    // must not complete before the gate opens, even though the body of the
    // work runs asynchronously
    inFlight.track {
      evaluated.set(true)
      gate.future
    }
    val awaitF = inFlight.awaitRunning()
    Future {
      gate.success(())
    }
    awaitF.map(_ => assert(evaluated.get()))
  }
}
