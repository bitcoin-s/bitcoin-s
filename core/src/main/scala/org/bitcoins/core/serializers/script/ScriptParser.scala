package org.bitcoins.core.serializers.script

import org.bitcoins.core.number.UInt32
import org.bitcoins.core.script.*
import org.bitcoins.core.script.constant.*
import org.bitcoins.core.util.BytesUtil
import org.bitcoins.crypto.{Factory, StringFactory}
import scodec.bits.ByteVector

import scala.annotation.tailrec
import scala.collection.mutable.ArrayBuffer
import scala.util.Try

/** Created by chris on 1/7/16.
  */
sealed abstract class ScriptParser
    extends Factory[Vector[ScriptToken]]
    with StringFactory[Vector[ScriptToken]] {

  /** Parses a list of bytes into a list of script tokens */
  override def fromBytes(bytes: ByteVector): Vector[ScriptToken] = {
    val scriptTokens: Vector[ScriptToken] = parse(bytes)
    scriptTokens
  }

  /** Parses an asm output script of a transaction example: "OP_DUP OP_HASH160
    * e2e7c1ab3f807151e832dd1accb3d4f5d7d19b4b OP_EQUALVERIFY OP_CHECKSIG"
    * example: ["0", "IF 0x50 ENDIF 1", "P2SH,STRICTENC", "0x50 is reserved (ok
    * if not executed)"] (from script_valid.json)
    */
  override def fromString(str: String): Vector[ScriptToken] = {
    if (
      str.length > 1 && str.substring(0, 2) == "0x" && str
        .split(" ")
        .length == 1
    ) {
      // parse this as a byte array that is led with a 0x for example
      // 0x4e03000000ffff
      val hex = str.substring(2, str.length)
      fromBytes(BytesUtil.decodeHex(hex))
    } else {
      val scriptTokens: Vector[ScriptToken] = parse(str)
      scriptTokens
    }
  }

  /** Parses a string to a sequence of script tokens example: "OP_DUP OP_HASH160
    * e2e7c1ab3f807151e832dd1accb3d4f5d7d19b4b OP_EQUALVERIFY OP_CHECKSIG"
    * example: ["0", "IF 0x50 ENDIF 1", "P2SH,STRICTENC", "0x50 is reserved (ok
    * if not executed)"] (from script_valid.json)
    */
  private def parse(str: String): Vector[ScriptToken] = {
    @tailrec
    def loop(operations: Vector[String], accum: ByteVector): ByteVector = {
      /*      logger.debug("Attempting to parse: " + operations.headOption)
      logger.debug("Accum: " + accum)*/
      operations match {
        // for parsing strings like 'Az', need to remove single quotes
        // example: [[https://github.com/bitcoin/bitcoin/blob/master/src/test/data/script_valid.json#L24]]
        case h +: t if h.nonEmpty && h.head == '\'' && h.last == '\'' =>
          val strippedQuotes = h.replace("\'", "")
          if (strippedQuotes.isEmpty) {
            loop(t, OP_0.bytes ++ accum)
          } else {
            val bytes: ByteVector = {
              val b = ByteVector.apply(strippedQuotes.getBytes)
              BytesUtil.decodeHex(BytesUtil.flipEndianness(b))
            }

            val bytesToPushOntoStack: Vector[ScriptToken] = {
              (bytes.size > 75) match {
                case true =>
                  val scriptNumber = ScriptNumber(
                    BytesUtil.flipEndianness(
                      ScriptNumberUtil.longToHex(bytes.size)))
                  bytes.size match {
                    case size if size < Byte.MaxValue =>
                      Vector(scriptNumber, OP_PUSHDATA1)
                    case size if size < Short.MaxValue =>
                      Vector(scriptNumber, OP_PUSHDATA2)
                    case size if size < Int.MaxValue =>
                      Vector(scriptNumber, OP_PUSHDATA4)
                    case size =>
                      sys.error(
                        s"Cannot have size large than Int.MaxValue (${Int.MaxValue}), got=$size")
                  }
                case false => Vector(BytesToPushOntoStack(bytes.size.toInt))
              }
            }

            val pushOpBytes: ByteVector =
              bytesToPushOntoStack.foldLeft(ByteVector.empty)(_ ++ _.bytes)
            val aggregation: ByteVector = bytes ++ pushOpBytes ++ accum
            loop(t, aggregation)
          }
        // if we see a byte constant in the form of "0x09adb"
        case h +: t if h.length > 1 && h.substring(0, 2) == "0x" =>
          loop(t,
               BytesUtil
                 .decodeHex(h.substring(2, h.length).toLowerCase)
                 .reverse ++ accum)
        // skip the empty string
        case h +: t if h == ""  => loop(t, accum)
        case h +: t if h == "0" => loop(t, OP_0.bytes ++ accum)

        case h +: t if ScriptOperation.fromStringOpt(h).isDefined =>
          val op = ScriptOperation.fromString(h)
          loop(t, op.bytes ++ accum)
        case h +: t if tryParsingLong(h) =>
          val hexLong =
            BytesUtil.flipEndianness(ScriptNumberUtil.longToHex(h.toLong))
          val bytesToPushOntoStack = BytesToPushOntoStack(hexLong.length / 2)
          // convert the string to int, then convert to hex
          loop(t,
               BytesUtil
                 .decodeHex(hexLong) ++ bytesToPushOntoStack.bytes ++ accum)
        // means that it must be a BytesToPushOntoStack followed by a script constant
        case h +: t =>
          // find the size of the string in bytes
          val bytesToPushOntoStack = BytesToPushOntoStack(h.length / 2)
          loop(t,
               BytesUtil
                 .decodeHex(
                   BytesUtil.flipEndianness(
                     h)) ++ bytesToPushOntoStack.bytes ++ accum)
        case _: Vector[_] =>
          accum
      }
    }
    if (tryParsingLong(str) && str.length > 1 && str.substring(0, 2) != "0x") {
      // for the case when there is just a single decimal constant
      // i.e. "8388607"
      val scriptNumber = ScriptNumber(parseLong(str))
      if (
        scriptNumber >= ScriptNumber.negativeOne && scriptNumber <= ScriptNumber(
          16)
      ) {
        Vector(ScriptNumberOperation.fromNumber(scriptNumber.toLong).get)
      } else {
        val bytesToPushOntoStack = BytesToPushOntoStack(scriptNumber.bytes.size)
        Vector(bytesToPushOntoStack, scriptNumber)
      }
    } else if (BytesUtil.isHex(str) && str.toLowerCase == str) {
      // if the given string is hex, it is pretty straight forward to parse it
      // convert the hex string to a byte array and parse it
      val bytes = BytesUtil.decodeHex(str)
      parse(bytes)
    } else {
      // this handles weird cases for parsing with various formats in bitcoin core.
      // take a look at https://github.com/bitcoin/bitcoin/blob/605c17844ea32b6d237db6d83871164dc7d59dab/src/core_read.cpp#L53-L88
      // for the offical parsing algorithm, for examples of weird formats look inside of
      // [[https://github.com/bitcoin/bitcoin/blob/master/src/test/data/script_valid.json]]
      val split = if (str.startsWith("#SCRIPT#")) {
        // drop #SCRIPT#
        str.split(" ").drop(1)
      } else {
        str.split(" ")
      }
      val parsedBytesFromString =
        loop(split.toVector, ByteVector.empty).reverse
      val result = parse(parsedBytesFromString)
      result
    }
  }

  /** Parses a byte array into a the asm operations for a script will throw an
    * exception if it fails to parse a op code
    */
  private def parse(bytes: ByteVector): Vector[ScriptToken] = {
    val accum = new ArrayBuffer[ScriptToken]()
    @tailrec
    def loop(bytes: ByteVector): ArrayBuffer[ScriptToken] = {
      // logger.debug("Byte to be parsed: " + bytes.headOption)
      if (bytes.nonEmpty) {
        val op = ScriptOperation.fromByte(bytes.head)
        val remaining =
          parseOperationByte(op, accum, bytes.tail)
        loop(remaining)
      } else {
        accum
      }
    }
    loop(bytes).toVector
  }

  /** Parses a redeem script from the given script token */
  def parseRedeemScript(scriptToken: ScriptToken): Try[Vector[ScriptToken]] = {
    val redeemScript: Try[Vector[ScriptToken]] = Try(parse(scriptToken.bytes))
    redeemScript
  }

  /** Slices the amount of bytes specified in the bytesToPushOntoStack parameter
    * and then creates a script constant from those bytes. Returns the script
    * constant and the byte array without the script constant
    */
  private def sliceConstant(
      bytesToPushOntoStack: BytesToPushOntoStack,
      data: ByteVector): (ByteVector, ByteVector) = {
    data.splitAt(bytesToPushOntoStack.opCode)
  }

  /** Parses the bytes in string format, an example input would look like this
    * "0x09 0x00000000 0x00000000 0x10" see
    * [[https://github.com/bitcoin/bitcoin/blob/master/src/test/data/script_valid.json#L21-L25]]
    * for examples of this
    */
  def parseBytesFromString(s: String): Vector[ScriptConstant] = {
    // logger.debug("Parsing bytes from string " + s)
    val scriptConstants = raw"\b0x([0-9a-f]+)\b".r
      .findAllMatchIn(s.toLowerCase)
      .map(g =>
        // 1 hex = 4 bits therefore 16 hex characters * 4 bits = 64
        // if it is not smaller than 16 hex characters it cannot
        // fit inside of a scala long
        // therefore store it as a script constant
        if (g.group(1).length <= 16) {
          ScriptNumber(g.group(1))
        } else {
          ScriptConstant(g.group(1))
        })
    scriptConstants.toVector
  }

  /** Parses an operation if the tail is a scodec.bits.ByteVector If the
    * operation is a bytesToPushOntoStack, it pushes the number of bytes onto
    * the stack specified by the bytesToPushOntoStack i.e. If the operation was
    * BytesToPushOntoStackImpl(5), it would slice 5 bytes off of the tail and
    * places them into a ScriptConstant and add them to the accumulator.
    */
  private def parseOperationByte(
      op: ScriptOperation,
      accum: ArrayBuffer[ScriptToken],
      tail: ByteVector): ByteVector = {
    op match {
      case bytesToPushOntoStack: BytesToPushOntoStack =>
        // logger.debug("Parsing operation byte: " +bytesToPushOntoStack )
        // means that we need to push x amount of bytes on to the stack
        val (constant, newTail) = sliceConstant(bytesToPushOntoStack, tail)
        val scriptConstant = ScriptConstant(constant)
        accum.++=(ArrayBuffer(bytesToPushOntoStack, scriptConstant))
        newTail
      case OP_PUSHDATA1 => parseOpPushData(op, accum, tail)
      case OP_PUSHDATA2 => parseOpPushData(op, accum, tail)
      case OP_PUSHDATA4 => parseOpPushData(op, accum, tail)
      case _            =>
        // means that we need to push the operation onto the stack
        accum.+=(op)
        tail
    }
  }

  /** Parses OP_PUSHDATA operations correctly. Slices the appropriate amount of
    * bytes off of the tail and pushes them onto the accumulator.
    *
    * @param op
    *   the script operation that is being parsed, this should be OP_PUSHDATA1,
    *   OP_PUSHDATA2, OP_PUSHDATA4 or else it throws an exception
    * @param accum
    *   the parsed script tokens so far
    * @param tail
    *   the bytes to be parsed still
    * @return
    */
  private def parseOpPushData(
      op: ScriptOperation,
      accum: ArrayBuffer[ScriptToken],
      tail: ByteVector): ByteVector = {

    def parseOpPushDataHelper(numBytes: Int): ByteVector = {
      // next numBytes is the size of the script constant
      val pushBytes = tail.slice(0, numBytes)
      val uInt32Push = UInt32(pushBytes.reverse)
      // need this for the case where we have an OP_PUSHDATA4 with a number larger than a int32 can hold
      // TODO: Review this more, see this transaction's scriptSig as an example: b30d3148927f620f5b1228ba941c211fdabdae75d0ba0b688a58accbf018f3cc
      val bytesForPushOp: Long = Try(uInt32Push.toLong).getOrElse(tail.length)
      val bytesToPushOntoStack = ScriptConstant(pushBytes)
      val endIndex = {
        val idx = bytesForPushOp + numBytes
        if (idx >= numBytes) idx else tail.size
      }
      val scriptConstantBytes = tail.slice(numBytes, endIndex)
      val scriptConstant = ScriptConstant(scriptConstantBytes)
      val restOfBytes = tail.slice(endIndex, tail.size)
      buildParsingHelper(op,
                         bytesToPushOntoStack,
                         scriptConstant,
                         restOfBytes,
                         accum)
    }

    op match {
      case OP_PUSHDATA1 =>
        parseOpPushDataHelper(1)
      case OP_PUSHDATA2 =>
        parseOpPushDataHelper(2)
      case OP_PUSHDATA4 =>
        parseOpPushDataHelper(4)
      case _: ScriptToken =>
        throw new RuntimeException(
          "parseOpPushData can only parse OP_PUSHDATA operations")
    }
  }

  /** Helper function to build the parsing helper for parsing an OP_PUSHDATA
    * operation
    * @param op
    *   the OP_PUSHDATA operation being added to the accum
    * @param bytesToPushOntoStack
    *   the number of bytes that are pushed onto the stack by the OP_PUSHDATA
    *   operation
    * @param scriptConstant
    *   the constant that is being pushed onto the stack by the OP_PUSHDATA
    *   operation
    * @param restOfBytes
    *   the remaining bytes that need to be parsed
    * @param accum
    *   the accumulator filled with script tokens that have already been parsed
    * @return
    */
  private def buildParsingHelper(
      op: ScriptOperation,
      bytesToPushOntoStack: ScriptConstant,
      scriptConstant: ScriptConstant,
      restOfBytes: ByteVector,
      accum: ArrayBuffer[ScriptToken]): ByteVector = {
    if (bytesToPushOntoStack.bytes == ByteVector.fromByte(0)) {
      // if we need to push 0 bytes onto the stack we do not add the script constant
      accum.++=(ArrayBuffer(op, bytesToPushOntoStack))
      restOfBytes
    } else {
      accum.++=(ArrayBuffer(op, bytesToPushOntoStack, scriptConstant))
      restOfBytes
    }
  }

  /** Checks if a string can be cast to an int */
  private def tryParsingLong(str: String): Boolean =
    Try(parseLong(str)).isSuccess

  private def parseLong(str: String) = {
    // strings shorter than 2 characters have never parsed as a long here: on
    // the JVM substring(0, 2) threw. Keep that, but without the out of bounds
    // read, which is undefined behavior on Scala.js
    require(str.length >= 2, s"Cannot parse a long from str=$str")
    if (str.substring(0, 2) == "0x") {
      val strRemoveHex = str.substring(2, str.length)
      ScriptNumberUtil.toLong(strRemoveHex)
    } else str.toLong
  }
}

object ScriptParser extends ScriptParser
