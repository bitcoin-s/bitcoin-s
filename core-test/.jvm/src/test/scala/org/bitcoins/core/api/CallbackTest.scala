package org.bitcoins.core.api

import org.bitcoins.asyncutil.AsyncUtil
import org.bitcoins.core.api.callback.{CallbackFactory, ModuleCallbacks}
import org.bitcoins.testkitcore.util.BitcoinSJvmTest
import org.scalatest.Assertion

import java.util.concurrent.TimeUnit
import scala.collection.mutable
import scala.concurrent.{Future, Promise}
import scala.concurrent.duration._
import scala.util.Success

class CallbackTest extends BitcoinSJvmTest {

  val testTimeout: FiniteDuration = 10.seconds

  it must "show callbacks being blocked" in {
    val promise = Promise[Assertion]()

    val f1: Callback[Unit] = _ => {

      val runnable: Runnable = () => {
        if (!promise.isCompleted) {
          promise.failure(
            new RuntimeException("2nd callback did not start before timeout")
          )
        }
      }
      AsyncUtil.scheduler.scheduleOnce(
        testTimeout.toMillis,
        TimeUnit.MILLISECONDS,
        runnable
      )
      promise.future.map(_ => ())
    }

    val f2: Callback[Unit] = _ => {
      if (!promise.isCompleted) {
        promise.complete(Success(succeed))
      }
      promise.future.map(_ => ())
    }

    val handler =
      CallbackHandler[Unit, Callback[Unit]](name = "name", Vector(f1, f2))

    // Start execution of callbacks
    handler.execute(())

    // Return result of the callbacks, f2 should complete first
    promise.future
  }

  /** Callbacks that record which instance ran, and fail once stopped */
  private case class RecordingCallbacks(
      name: String,
      ran: mutable.Buffer[String])
      extends ModuleCallbacks[RecordingCallbacks] {
    @volatile var stopped: Boolean = false

    def execute(): Future[Unit] = {
      if (stopped) Future.failed(new IllegalStateException(s"$name stopped"))
      else {
        ran.synchronized(ran += name)
        Future.unit
      }
    }

    override def +(other: RecordingCallbacks): RecordingCallbacks = other
  }

  private def recordingConfig(
      initial: RecordingCallbacks): CallbackConfig[RecordingCallbacks] = {
    val config = new CallbackConfig[RecordingCallbacks] {
      override def callbackFactory: CallbackFactory[RecordingCallbacks] =
        new CallbackFactory[RecordingCallbacks] {
          override val empty: RecordingCallbacks =
            RecordingCallbacks("empty", mutable.Buffer.empty)
        }
    }
    config.replaceCallbacks(initial)
    config
  }

  behavior of "CallbackConfig.executeOnCallbacks"

  it must "run on the replacement if the callbacks were replaced and stopped mid-offer" in {
    val ran = mutable.Buffer.empty[String]
    val old = RecordingCallbacks("old", ran)
    val replacement = RecordingCallbacks("new", ran)
    val config = recordingConfig(old)

    val f = config.executeOnCallbacks { callbacks =>
      if (callbacks eq old) {
        // a wallet switch lands between reading the callbacks and offering
        config.replaceCallbacks(replacement)
        old.stopped = true
      }
      callbacks.execute()
    }
    f.map(_ => assert(ran.toVector == Vector("new")))
  }

  it must "not retry a failure if the callbacks were not replaced" in {
    val ran = mutable.Buffer.empty[String]
    val callbacks = RecordingCallbacks("only", ran)
    callbacks.stopped = true
    val config = recordingConfig(callbacks)

    recoverToSucceededIf[IllegalStateException](
      config.executeOnCallbacks(_.execute()))
  }
}
