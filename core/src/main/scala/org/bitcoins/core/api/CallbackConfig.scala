package org.bitcoins.core.api

import org.bitcoins.core.api.callback.{CallbackFactory, ModuleCallbacks}
import org.bitcoins.core.util.Mutable

import scala.concurrent.{ExecutionContext, Future}

trait CallbackConfig[T <: ModuleCallbacks[T]] {

  private val atomicCallbacks: Mutable[T] = new Mutable(callbackFactory.empty)

  def isCallbackEmpty: Boolean =
    atomicCallbacks.atomicGet == callbackFactory.empty

  def addCallbacks(newCallbacks: T): T = {
    atomicCallbacks.atomicUpdate(newCallbacks) { case (t1, t2) =>
      t1.+(t2)
    }
  }

  def replaceCallbacks(newCallbacks: T): T = {
    atomicCallbacks.atomicSet(newCallbacks)
    newCallbacks
  }

  def callBacks: T = atomicCallbacks.atomicGet

  /** Runs `f` on the installed callbacks.
    *
    * If `f` fails after the callbacks were replaced, it runs again on the new
    * ones. Callbacks are replaced while elements are still being offered, e.g.
    * a wallet switch replaces the previous wallet's callbacks and then stops
    * them, so an element read against the old callbacks can reach them after
    * they stopped accepting elements. Retrying on the replacement delivers it
    * to the callbacks now installed instead of losing it.
    *
    * Producers should call this rather than capture [[callBacks]] once.
    */
  def executeOnCallbacks(f: T => Future[Unit])(implicit
      ec: ExecutionContext): Future[Unit] = {
    val current = callBacks
    Future.delegate(f(current)).recoverWith {
      case _ if !(callBacks eq current) => executeOnCallbacks(f)
    }
  }

  /** Clears all callbacks */
  def clearCallbacks(): Unit = {
    atomicCallbacks.atomicSet(callbackFactory.empty)
    ()
  }

  def callbackFactory: CallbackFactory[T]
}
