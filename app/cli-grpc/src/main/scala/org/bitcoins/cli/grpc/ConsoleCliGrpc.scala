package org.bitcoins.cli.grpc

import org.apache.pekko.actor.ActorSystem
import org.apache.pekko.grpc.GrpcClientSettings
import org.bitcoins.cli.CliCommand.{
  AddDLCOffer,
  DecodeAttestments,
  EstimateFee,
  GetAccounts,
  GetAddressLabels,
  GetAddresses,
  GetBalances,
  GetBestBlockHash,
  GetBlockCount,
  GetConnectionCount,
  GetDLCHostAddress,
  GetFilterCount,
  GetFilterHeaderCount,
  GetFundedAddresses,
  GetInfo,
  GetMedianTimePast,
  GetReservedUtxos,
  GetSpentAddresses,
  GetUnusedAddresses,
  GetUtxos,
  GetVersion,
  IncomingOffersList,
  IsEmpty,
  OfferSend,
  RemoveDLCOffer,
  WalletInfo,
  ZipDataDir
}
import org.bitcoins.cli.CliCommand.{
  AcceptDLCOfferFromFile,
  AddDLCSigsAndBroadcast,
  AddDLCSigsAndBroadcastFromFile,
  AddDLCSigsFromFile,
  CancelDLC,
  GetDLCWalletAccounting
}
import org.bitcoins.cli.{Config, ConsoleCli}
import org.bitcoins.commons.jsonmodels.BitcoinSServerInfo
import org.bitcoins.commons.jsonmodels.bitcoind.GetBlockHeaderResult
import org.bitcoins.commons.rpc.{
  AcceptDLC,
  AnalyzePSBT,
  AppServerCliCommand,
  CliCommand,
  CliGrpcCommand,
  CombinePSBTs,
  ContactAdd,
  ContactsList,
  ConvertToPSBT,
  CreateContractInfo,
  CreateMultisig,
  CreateNewAccount,
  DLCContactAdd,
  DecodeAnnouncement,
  DecodeContractInfo,
  DecodeOffer,
  DecodePSBT,
  DecodeRawTransaction,
  DropAddressLabel,
  DropAddressLabels,
  ExtractFromPSBT,
  FinalizePSBT,
  GetAddressInfo,
  GetAddressLabel,
  GetAddressTags,
  GetBalance,
  GetBlockHeader,
  GetConfirmedBalance,
  GetNewAddress,
  GetTransaction,
  GetUnconfirmedBalance,
  JoinPSBTs,
  LabelAddress,
  LockUnspent,
  OracleServerCliCommand,
  Rescan,
  ServerlessCliCommand
}
import org.bitcoins.commons.rpc.{
  AcceptDLCOffer,
  AddDLCSigs,
  BroadcastDLCFundingTx,
  CreateDLCOffer,
  ExecuteDLC,
  ExecuteDLCRefund,
  GetDLC,
  GetDLCFundingTx,
  GetDLCs,
  SignDLC,
  SignDLCFromFile
}
import org.bitcoins.commons.rpc.CliCommand.NoCommand
import org.bitcoins.commons.serializers.Picklers
import org.bitcoins.core.api.dlc.wallet.db.{DLCContactDb, IncomingDLCOfferDb}
import org.bitcoins.core.config.BitcoinNetworks
import org.bitcoins.core.number.{Int32, UInt32}
import org.bitcoins.core.protocol.tlv.DLCOfferTLV
import org.bitcoins.core.util.NetworkUtil
import org.bitcoins.crypto.{DoubleSha256DigestBE, Sha256Digest}
import org.bitcoins.server.grpc.{
  AcceptDlcOfferFromFileRequest,
  AcceptDlcOfferRequest,
  AddDlcSigsRequest,
  BroadcastDlcFundingTxRequest,
  CancelDlcRequest,
  CreateDlcOfferRequest,
  DLCWalletRoutesClient,
  DlcAcceptResponse,
  DlcClosingTxResponse,
  DlcFromFileRequest,
  DlcSignResponse,
  ExecuteDlcRefundRequest,
  ExecuteDlcRequest,
  GetDlcFundingTxRequest,
  GetDlcRequest,
  GetDlcWalletAccountingRequest,
  GetDlcsRequest,
  SignDlcFromFileRequest,
  SignDlcRequest
}
import org.bitcoins.server.grpc.{
  AcceptDlcRequest,
  AnalyzePsbtRequest,
  AnalyzePsbtResponse,
  ChainRoutesClient,
  CombinePsbtsRequest,
  CommonRoutesClient,
  ContactAddRequest,
  ContactsListRequest,
  ContactsListResponse,
  ConvertToPsbtRequest,
  CoreRoutesClient,
  CreateContractInfoRequest,
  CreateMultisigRequest,
  CreateNewAccountRequest,
  DLCRoutesClient,
  DecodeAnnouncementRequest,
  DecodeAttestmentsRequest,
  DecodeContractInfoRequest,
  DecodeOfferRequest,
  DecodePsbtRequest,
  DecodeRawTransactionRequest,
  DlcContactAddRequest,
  DropAddressLabelRequest,
  DropAddressLabelsRequest,
  EstimateFeeRequest,
  ExtractFromPsbtRequest,
  FinalizePsbtRequest,
  GetAccountsRequest,
  GetAddressInfoRequest,
  GetAddressLabelRequest,
  GetAddressLabelsRequest,
  GetAddressTagsRequest,
  GetAddressesRequest,
  GetBalanceRequest,
  GetBalancesRequest,
  GetBestBlockHashRequest,
  GetBlockCountRequest,
  GetBlockHeaderRequest,
  GetBlockHeaderResponse,
  GetConnectionCountRequest,
  GetDlcHostAddressRequest,
  GetFilterCountRequest,
  GetFilterHeaderCountRequest,
  GetFundedAddressesRequest,
  GetInfoRequest,
  GetMedianTimePastRequest,
  GetNewAddressRequest,
  GetReservedUtxosRequest,
  GetSpentAddressesRequest,
  GetTransactionRequest,
  GetUnusedAddressesRequest,
  GetUtxosRequest,
  GetUtxosResponse,
  GetVersionRequest,
  GetVersionResponse,
  GetWalletInfoRequest,
  GrpcAuth,
  GrpcClientTls,
  IncomingOfferListResponse,
  IncomingOffersListRequest,
  IsEmptyRequest,
  JoinPsbtsRequest,
  JsonResponse,
  LabelAddressRequest,
  LockUnspentRequest,
  NodeRoutesClient,
  OfferAddRequest,
  OfferRemoveRequest,
  OfferSendRequest,
  OutPoint,
  RescanRequest,
  WalletRoutesClient,
  ZipDataDirRequest
}
import org.bitcoins.commons.config.AppConfig
import scopt.OParser
import ujson.{Null, Num, Str}

import java.nio.file.Path
import java.time.Instant
import scala.concurrent.Future
import scala.util.{Failure, Success}

object ConsoleCliGrpc {

  def parser: OParser[Unit, Config] = ConsoleCli.parser

  // Global options that consume the following argument
  private val globalOptsWithArg: Set[String] =
    Set("--host", "--rpcport", "--password", "--rpccookiefile", "--tlscert")

  // scopt's cmd() requires the subcommand token to precede any global options.
  // This reorders args so leading global options are moved after the first
  // non-option token (the command name), preserving the original semantics.
  private def normalizeArgs(args: Vector[String]): Vector[String] = {
    @annotation.tailrec
    def peel(
        remaining: Vector[String],
        globalOpts: Vector[String]
    ): (Vector[String], Vector[String]) =
      remaining match {
        case opt +: value +: tail if globalOptsWithArg.contains(opt) =>
          peel(tail, globalOpts :+ opt :+ value)
        case flag +: tail if flag.startsWith("-") =>
          peel(tail, globalOpts :+ flag)
        case _ => (remaining, globalOpts)
      }

    val (cmdAndArgs, globalOpts) = peel(args, Vector.empty)
    cmdAndArgs ++ globalOpts
  }

  /** Where `bitcoin-s-cli-grpc` looks for the server's certificate if
    * `--tlscert` isn't given: the server's default location
    */
  val defaultTlsCertPath: Path =
    AppConfig.DEFAULT_BITCOIN_S_DATADIR.resolve(
      GrpcClientTls.defaultCertFileName)

  /** How to connect, from the `--tlscert` and `--notls` options */
  private[grpc] def clientTls(config: Config): Either[String, GrpcClientTls] =
    (config.tlsCertOpt, config.noTls) match {
      case (Some(_), true) =>
        Left("--tlscert and --notls can't be used together")
      case (_, true)           => Right(GrpcClientTls.Plaintext)
      case (Some(cert), false) => Right(GrpcClientTls.TrustCert(cert))
      case (None, false) => Right(GrpcClientTls.TrustCert(defaultTlsCertPath))
    }

  def exec(args: Vector[String])(implicit
      system: ActorSystem): Future[String] = {
    val normalized = normalizeArgs(args)
    OParser.parse(parser, normalized, Config.empty) match {
      case None =>
        Future.failed(
          new RuntimeException(
            s"Invalid arguments provided. See usage above. args=$normalized"))
      case Some(conf) =>
        conf.command match {
          case c: CliGrpcCommand =>
            exec(c, conf)
          case _: AppServerCliCommand | _: ServerlessCliCommand |
              _: OracleServerCliCommand =>
            Future.failed(
              new RuntimeException(
                s"Command ${conf.command} is not supported in gRPC mode"))
        }

    }
  }

  private def jsValueToString(value: ujson.Value): String = {
    value match {
      case Str(string)             => string
      case Num(num) if num.isWhole => num.toLong.toString
      case Num(num)                => num.toString
      case rest: ujson.Value       => rest.render(2)
    }
  }

  /** The gRPC server's default port, bitcoin-s.server.grpc.port in the server's
    * reference.conf
    */
  val defaultGrpcPort: Int = 10000

  /** The port to connect to: --rpcport if given, otherwise the gRPC server's
    * default port. [[Config.rpcPort]] falls back to the HTTP server's port.
    */
  private[grpc] def grpcPort(config: Config): Int =
    config.rpcPortOpt.getOrElse(defaultGrpcPort)

  def exec(command: CliGrpcCommand, config: Config)(implicit
      system: ActorSystem
  ): Future[String] = clientTls(config) match {
    case Left(err)  => Future.failed(new IllegalArgumentException(err))
    case Right(tls) => execWithTls(command, config, tls)
  }

  private def execWithTls(
      command: CliGrpcCommand,
      config: Config,
      tls: GrpcClientTls)(implicit system: ActorSystem): Future[String] = {
    import system.dispatcher

    val baseSettings = tls.configure(
      GrpcClientSettings.connectToServiceAt(ConsoleCli.host, grpcPort(config)))
    val cookieFile = ConsoleCli.rpcCookieFile(config)
    val password = ConsoleCli.rpcPassword(config, cookieFile)
    val clientSettings =
      if (password.isEmpty) {
        baseSettings
      } else {
        baseSettings.withCallCredentials(
          GrpcAuth.basicCallCredentials(password))
      }

    val commonClient = CommonRoutesClient(clientSettings)
    val coreClient = CoreRoutesClient(clientSettings)
    val chainClient = ChainRoutesClient(clientSettings)
    val nodeClient = NodeRoutesClient(clientSettings)
    val dlcClient = DLCRoutesClient(clientSettings)
    val walletClient = WalletRoutesClient(clientSettings)
    val dlcWalletClient = DLCWalletRoutesClient(clientSettings)

    val responseF = command match {
      case GetVersion =>
        commonClient.getVersion(GetVersionRequest()).map(formatGetVersion)
      case ZipDataDir(path) =>
        commonClient
          .zipDataDir(ZipDataDirRequest(path = path.toString))
          .map(_ => "")
      case GetInfo =>
        chainClient.getInfo(GetInfoRequest()).map(formatGetInfo)
      case GetBlockCount =>
        chainClient
          .getBlockCount(GetBlockCountRequest())
          .map(r => jsValueToString(Num(r.count)))
      case GetFilterCount =>
        chainClient
          .getFilterCount(GetFilterCountRequest())
          .map(r => jsValueToString(Num(r.count)))
      case GetFilterHeaderCount =>
        chainClient
          .getFilterHeaderCount(GetFilterHeaderCountRequest())
          .map(r => jsValueToString(Num(r.count)))
      case GetBestBlockHash =>
        chainClient
          .getBestBlockHash(GetBestBlockHashRequest())
          .map(r => jsValueToString(Str(r.hash)))
      case GetBlockHeader(hash) =>
        chainClient
          .getBlockHeader(GetBlockHeaderRequest(hash = hash.hex))
          .map(formatGetBlockHeader)
      case GetMedianTimePast =>
        chainClient
          .getMedianTimePast(GetMedianTimePastRequest())
          .map(r => r.mediantimepast.toString)
      case GetConnectionCount =>
        nodeClient
          .getConnectionCount(GetConnectionCountRequest())
          .map(r => jsValueToString(Num(r.count)))
      case IsEmpty =>
        walletClient
          .isEmpty(IsEmptyRequest())
          .map(r => jsValueToString(ujson.Bool(r.empty)))
      case command: GetBalance =>
        walletClient
          .getBalance(GetBalanceRequest(isSats = command.isSats))
          .map(r => jsValueToString(Num(r.balance)))
      case command: GetConfirmedBalance =>
        walletClient
          .getConfirmedBalance(GetBalanceRequest(isSats = command.isSats))
          .map(r => jsValueToString(Num(r.balance)))
      case command: GetUnconfirmedBalance =>
        walletClient
          .getUnconfirmedBalance(GetBalanceRequest(isSats = command.isSats))
          .map(r => jsValueToString(Num(r.balance)))
      case command: GetBalances =>
        walletClient
          .getBalances(GetBalancesRequest(isSats = command.isSats))
          .map { response =>
            jsValueToString(
              ujson.Obj(
                "confirmed" -> Num(response.confirmed),
                "unconfirmed" -> Num(response.unconfirmed),
                "reserved" -> Num(response.reserved),
                "total" -> Num(response.total)
              ))
          }
      case GetUtxos =>
        walletClient
          .getUtxos(GetUtxosRequest())
          .map(formatUtxos)
      case GetReservedUtxos =>
        walletClient
          .getReservedUtxos(GetReservedUtxosRequest())
          .map(formatUtxos)
      case GetAddresses =>
        walletClient
          .getAddresses(GetAddressesRequest())
          .map(r => formatStringArray(r.addresses))
      case GetSpentAddresses =>
        walletClient
          .getSpentAddresses(GetSpentAddressesRequest())
          .map(r => formatStringArray(r.addresses))
      case GetFundedAddresses =>
        walletClient
          .getFundedAddresses(GetFundedAddressesRequest())
          .map { response =>
            val json = ujson.Arr.from(
              response.fundedAddresses.map(fa =>
                ujson.Obj(
                  "address" -> Str(fa.address),
                  "value" -> Num(fa.valueSats.toDouble)
                ))
            )
            jsValueToString(json)
          }
      case GetUnusedAddresses =>
        walletClient
          .getUnusedAddresses(GetUnusedAddressesRequest())
          .map(r => formatStringArray(r.addresses))
      case GetAccounts =>
        walletClient
          .getAccounts(GetAccountsRequest())
          .map(r => formatStringArray(r.xpubs))
      case GetAddressLabels =>
        walletClient
          .getAddressLabels(GetAddressLabelsRequest())
          .map { response =>
            val json = ujson.Arr.from(
              response.addressLabels.map(labels =>
                ujson.Obj(
                  "address" -> Str(labels.address),
                  "labels" -> ujson.Arr.from(labels.labels.map(Str(_)))
                ))
            )
            jsValueToString(json)
          }
      case GetDLCHostAddress =>
        dlcClient
          .getDlcHostAddress(GetDlcHostAddressRequest())
          .map(r => jsValueToString(Str(r.address)))
      case command: AcceptDLC =>
        dlcClient
          .acceptDlc(
            AcceptDlcRequest(
              offer = command.offer.hex,
              peerAddr =
                s"${command.peerAddr.getHostString}:${command.peerAddr.getPort}",
              externalPayoutAddress =
                command.externalPayoutAddressOpt.map(_.toString),
              externalChangeAddress =
                command.externalChangeAddressOpt.map(_.toString)
            ))
          .map(_.acceptHex)
      case command: CreateContractInfo =>
        dlcClient
          .createContractInfo(
            CreateContractInfoRequest(
              announcement = command.announcementTLV.hex,
              totalCollateralSats = command.totalCollateral.satoshis.toLong,
              contractDescriptorHex = command.contractDescriptor.hex
            )
          )
          .map(_.contractInfoHex)
      case IncomingOffersList =>
        dlcClient
          .incomingOffersList(IncomingOffersListRequest())
          .map(formatOffersList)
      case command: AddDLCOffer =>
        dlcClient
          .offerAdd(
            OfferAddRequest(
              offer = command.offer.hex,
              peer = Some(command.peer),
              message = Some(command.message)
            ))
          .map(_.offerHash)
      case command: RemoveDLCOffer =>
        dlcClient
          .offerRemove(OfferRemoveRequest(hash = command.offerHash.hex))
          .map(_.offerHash)
      case command: OfferSend =>
        dlcClient
          .offerSend(
            OfferSendRequest(
              offerOrTempContractId = command.offer,
              peerAddress = command.peerAddress,
              message = command.message
            ))
          .map(_.tempContractId)
      case ContactsList =>
        dlcClient.contactsList(ContactsListRequest()).map(formatContactsList)
      case command: ContactAdd =>
        dlcClient
          .contactAdd(
            ContactAddRequest(
              alias = command.alias,
              address =
                s"${command.address.getHostString}:${command.address.getPort}",
              memo = command.memo
            ))
          .map(_.result)
      case command: DLCContactAdd =>
        dlcClient
          .dlcContactAdd(
            DlcContactAddRequest(
              dlcId = command.dlcId.hex,
              address =
                s"${command.address.getHostString}:${command.address.getPort}"
            ))
          .map { response =>
            jsValueToString(
              ujson.Obj(
                "dlcId" -> Str(response.dlcId),
                "contactId" -> Str(response.contactId)
              ))
          }
      case WalletInfo =>
        walletClient
          .getWalletInfo(GetWalletInfoRequest())
          .map { response =>
            jsValueToString(
              ujson.Obj(
                "walletName" -> Str(response.walletName),
                "rootXpub" -> Str(response.rootXpub),
                "xpub" -> Str(response.xpub),
                "hdAccount" -> Str(response.hdAccount),
                "height" -> Num(response.height.toDouble),
                "blockHash" -> Str(response.blockHash),
                "rescan" -> ujson.Bool(response.rescan),
                "imported" -> ujson.Bool(response.imported)
              ))
          }
      case command: GetNewAddress =>
        walletClient
          .getNewAddress(
            GetNewAddressRequest(label = command.labelOpt.map(_.name)))
          .map(r => jsValueToString(Str(r.address)))
      case command: GetTransaction =>
        walletClient
          .getTransaction(GetTransactionRequest(txid = command.txId.hex))
          .map(r => jsValueToString(r.txHex.map(Str(_)).getOrElse(ujson.Null)))
      case command: GetAddressTags =>
        walletClient
          .getAddressTags(
            GetAddressTagsRequest(address = command.address.value))
          .map(r => jsValueToString(ujson.Arr.from(r.tags.map(Str(_)))))
      case command: GetAddressLabel =>
        walletClient
          .getAddressLabel(
            GetAddressLabelRequest(address = command.address.value))
          .map(r => jsValueToString(ujson.Arr.from(r.labels.map(Str(_)))))
      case command: LabelAddress =>
        walletClient
          .labelAddress(
            LabelAddressRequest(address = command.address.value,
                                label = command.label.name))
          .map(r => jsValueToString(Str(r.message)))
      case command: DropAddressLabel =>
        walletClient
          .dropAddressLabel(
            DropAddressLabelRequest(address = command.address.value,
                                    label = command.label))
          .map(r => jsValueToString(Str(r.message)))
      case command: DropAddressLabels =>
        walletClient
          .dropAddressLabels(
            DropAddressLabelsRequest(address = command.address.value))
          .map(r => jsValueToString(Str(r.message)))
      case command: LockUnspent =>
        val outpoints = command.outputParam.map { op =>
          OutPoint(txid = op.txid.hex, vout = op.vout.toLong)
        }
        walletClient
          .lockUnspent(
            LockUnspentRequest(unlock = command.unlock, outpoints = outpoints))
          .map(r => jsValueToString(ujson.Bool(r.success)))
      case command: GetAddressInfo =>
        walletClient
          .getAddressInfo(
            GetAddressInfoRequest(address = command.address.value))
          .map { r =>
            jsValueToString(
              ujson.Obj(
                "pubkey" -> r.pubkey.map(Str(_)).getOrElse(ujson.Null),
                "hdPath" -> r.hdPath.map(Str(_)).getOrElse(ujson.Null)
              ))
          }
      case command: CreateNewAccount =>
        walletClient
          .createNewAccount(
            CreateNewAccountRequest(purpose = command.purpose.toString))
          .map(r => formatStringArray(r.xpubs))
      case command: Rescan =>
        walletClient
          .rescan(
            RescanRequest(
              ignoreCreationTime = command.ignoreCreationTime,
              batchSize = command.batchSize,
              startBlock = command.startBlock.map(_.toString),
              endBlock = command.endBlock.map(_.toString)
            ))
          .map(r => jsValueToString(Str(r.message)))
      case EstimateFee =>
        walletClient
          .estimateFee(EstimateFeeRequest())
          .map(r => jsValueToString(Num(r.satsPerVbyte)))
      case command: FinalizePSBT =>
        coreClient
          .finalizePsbt(FinalizePsbtRequest(psbt = command.psbt.base64))
          .map(_.psbtBase64)
      case command: ExtractFromPSBT =>
        coreClient
          .extractFromPsbt(ExtractFromPsbtRequest(psbt = command.psbt.base64))
          .map(_.txHex)
      case command: ConvertToPSBT =>
        coreClient
          .convertToPsbt(ConvertToPsbtRequest(txHex = command.tx.hex))
          .map(_.psbtBase64)
      case command: CombinePSBTs =>
        coreClient
          .combinePsbts(
            CombinePsbtsRequest(psbts = command.psbts.map(_.base64)))
          .map(_.psbtBase64)
      case command: JoinPSBTs =>
        coreClient
          .joinPsbts(JoinPsbtsRequest(psbts = command.psbts.map(_.base64)))
          .map(_.psbtBase64)
      case command: AnalyzePSBT =>
        coreClient
          .analyzePsbt(AnalyzePsbtRequest(psbt = command.psbt.base64))
          .map(formatAnalyzePsbt)
      case command: DecodePSBT =>
        coreClient
          .decodePsbt(DecodePsbtRequest(psbt = command.psbt.base64))
          .map(formatJson)
      case command: DecodeRawTransaction =>
        coreClient
          .decodeRawTransaction(
            DecodeRawTransactionRequest(txHex = command.tx.hex))
          .map(formatJson)
      case command: DecodeOffer =>
        coreClient
          .decodeOffer(DecodeOfferRequest(offerHex = command.offer.hex))
          .map(formatJson)
      case command: DecodeContractInfo =>
        coreClient
          .decodeContractInfo(
            DecodeContractInfoRequest(contractInfoHex =
              command.contractInfo.hex))
          .map(formatJson)
      case command: DecodeAnnouncement =>
        coreClient
          .decodeAnnouncement(
            DecodeAnnouncementRequest(announcementHex =
              command.announcement.hex))
          .map(formatJson)
      case command: DecodeAttestments =>
        coreClient
          .decodeAttestments(
            DecodeAttestmentsRequest(attestmentsHex = command.sigs.hex))
          .map(formatJson)
      case command: CreateMultisig =>
        coreClient
          .createMultisig(
            CreateMultisigRequest(
              requiredKeys = command.requiredKeys,
              publicKeys = command.keys.map(_.hex),
              addressType = command.addressType.toString
            ))
          .map { r =>
            jsValueToString(
              ujson.Obj(
                "address" -> Str(r.address),
                "redeemScript" -> Str(r.redeemScript)
              ))
          }
      case GetDLCs =>
        dlcWalletClient
          .getDlcs(GetDlcsRequest(contact = None))
          .map(r => formatJson(r.json))
      case command: GetDLCs =>
        dlcWalletClient
          .getDlcs(GetDlcsRequest(contact = command.contactId.map(addr =>
            s"${addr.getHostString}:${addr.getPort}")))
          .map(r => formatJson(r.json))
      case command: GetDLC =>
        dlcWalletClient
          .getDlc(GetDlcRequest(dlcId = command.dlcId.hex))
          .map(r => r.json.map(formatJson).getOrElse("null"))
      case command: CancelDLC =>
        dlcWalletClient
          .cancelDlc(CancelDlcRequest(dlcId = command.dlcId.hex))
          .map(_ => "Success")
      case command: CreateDLCOffer =>
        dlcWalletClient
          .createDlcOffer(
            CreateDlcOfferRequest(
              contractInfoHex = command.contractInfoTLV.hex,
              collateralSats = command.collateral.toLong,
              feeRateSatsPerVbyte =
                command.feeRateOpt.map(_.toSatsPerVByte.toLong),
              locktime = command.locktimeOpt.map(_.toLong),
              refundLocktime = command.refundLocktime.toLong,
              externalPayoutAddress =
                command.externalPayoutAddressOpt.map(_.toString),
              externalChangeAddress =
                command.externalChangeAddressOpt.map(_.toString),
              peerAddress = command.peerAddressOpt.map(addr =>
                s"${addr.getHostString}:${addr.getPort}")
            ))
          .map(_.offerHex)
      case command: AcceptDLCOffer =>
        dlcWalletClient
          .acceptDlcOffer(
            AcceptDlcOfferRequest(
              offerHex = command.offer.hex,
              peerAddress = command.peerAddress.map(addr =>
                s"${addr.getHostString}:${addr.getPort}"),
              externalPayoutAddress =
                command.externalPayoutAddressOpt.map(_.toString),
              externalChangeAddress =
                command.externalChangeAddressOpt.map(_.toString)
            ))
          .map(formatAccept)
      case command: AcceptDLCOfferFromFile =>
        dlcWalletClient
          .acceptDlcOfferFromFile(
            AcceptDlcOfferFromFileRequest(
              path = command.path.toString,
              destination = command.destination.map(_.toString),
              externalPayoutAddress = None,
              externalChangeAddress = None
            ))
          .map(formatAccept)
      case command: SignDLC =>
        dlcWalletClient
          .signDlc(SignDlcRequest(acceptHex = command.accept.hex))
          .map(formatSign)
      case command: SignDLCFromFile =>
        dlcWalletClient
          .signDlcFromFile(
            SignDlcFromFileRequest(path = command.path.toString,
                                   destination =
                                     command.destination.map(_.toString)))
          .map(formatSign)
      case command: AddDLCSigs =>
        dlcWalletClient
          .addDlcSigs(AddDlcSigsRequest(signHex = command.sigs.hex))
          .map(r => s"Successfully added sigs to DLC ${r.contractId}")
      case command: AddDLCSigsFromFile =>
        dlcWalletClient
          .addDlcSigsFromFile(DlcFromFileRequest(path = command.path.toString))
          .map(r => s"Successfully added sigs to DLC ${r.contractId}")
      case command: AddDLCSigsAndBroadcast =>
        dlcWalletClient
          .addDlcSigsAndBroadcast(AddDlcSigsRequest(signHex = command.sigs.hex))
          .map(_.txid)
      case command: AddDLCSigsAndBroadcastFromFile =>
        dlcWalletClient
          .addDlcSigsAndBroadcastFromFile(
            DlcFromFileRequest(path = command.path.toString))
          .map(_.txid)
      case command: GetDLCFundingTx =>
        dlcWalletClient
          .getDlcFundingTx(
            GetDlcFundingTxRequest(contractId = command.contractId.toHex))
          .map(_.txHex)
      case command: BroadcastDLCFundingTx =>
        dlcWalletClient
          .broadcastDlcFundingTx(
            BroadcastDlcFundingTxRequest(contractId = command.contractId.toHex))
          .map(_.txid)
      case command: ExecuteDLC =>
        dlcWalletClient
          .executeDlc(
            ExecuteDlcRequest(contractId = command.contractId.toHex,
                              oracleSigs = command.oracleSigs.map(_.hex),
                              noBroadcast = command.noBroadcast))
          .map(formatClosingTx)
      case command: ExecuteDLCRefund =>
        dlcWalletClient
          .executeDlcRefund(
            ExecuteDlcRefundRequest(contractId = command.contractId.toHex,
                                    noBroadcast = command.noBroadcast))
          .map(formatClosingTx)
      case GetDLCWalletAccounting =>
        dlcWalletClient
          .getDlcWalletAccounting(GetDlcWalletAccountingRequest())
          .map(r => formatJson(r.json))
      case NoCommand =>
        Future.failed(
          new IllegalArgumentException("You need to provide a command!"))
      case x: CliCommand =>
        Future.failed(
          new IllegalArgumentException(
            s"Command $x is not supported in gRPC mode"))
    }

    responseF.transformWith {
      case Success(result) =>
        for {
          _ <- commonClient.close()
          _ <- dlcWalletClient.close()
          _ <- coreClient.close()
          _ <- chainClient.close()
          _ <- nodeClient.close()
          _ <- dlcClient.close()
          _ <- walletClient.close()
        } yield result
      case Failure(err) =>
        for {
          _ <- commonClient.close()
          _ <- dlcWalletClient.close()
          _ <- coreClient.close()
          _ <- chainClient.close()
          _ <- nodeClient.close()
          _ <- dlcClient.close()
          _ <- walletClient.close()
          result <- Future.failed(withAuthHint(err, config, cookieFile))
        } yield result
    }
  }

  /** Explains how to authenticate if the server rejected our password */
  private def withAuthHint(
      err: Throwable,
      config: Config,
      cookieFile: Path): Throwable = err match {
    case s: io.grpc.StatusRuntimeException
        if s.getStatus.getCode == io.grpc.Status.Code.UNAUTHENTICATED =>
      val msg =
        if (config.rpcPassword.nonEmpty) "Incorrect RPC password"
        else
          s"Authentication failed. Pass the server's password with --password, or if the server has no password configured, check that you can read its cookie file $cookieFile (--rpccookiefile)"
      new RuntimeException(msg, s)
    case other => other
  }

  private def formatGetVersion(response: GetVersionResponse): String = {
    val version =
      response.version.map(Str.apply).getOrElse(Null)

    jsValueToString(ujson.Obj("version" -> version))
  }

  private def formatGetInfo(
      response: org.bitcoins.server.grpc.GetInfoResponse): String = {
    val info = BitcoinSServerInfo(
      network = BitcoinNetworks.fromString(response.network),
      blockHeight = response.blockHeight,
      blockHash = DoubleSha256DigestBE.fromHex(response.blockHash),
      torStarted = response.torStarted,
      syncing = response.syncing,
      isInitialBlockDownload = response.isInitialBlockDownload
    )
    jsValueToString(info.toJson)
  }

  private def formatGetBlockHeader(response: GetBlockHeaderResponse): String = {
    response.header match {
      case None => "null"
      case Some(header) =>
        val result = GetBlockHeaderResult(
          hash = DoubleSha256DigestBE.fromHex(header.hash),
          confirmations = header.confirmations,
          height = header.height,
          version = header.version,
          versionHex = Int32.fromHex(header.versionHex),
          merkleroot = DoubleSha256DigestBE.fromHex(header.merkleroot),
          // proto uint32 is Scala Int (signed); mask to recover unsigned bits
          time = UInt32(header.time.toLong & 0xffffffffL),
          mediantime = UInt32(header.mediantime.toLong & 0xffffffffL),
          nonce = UInt32(header.nonce.toLong & 0xffffffffL),
          bits = UInt32.fromHex(header.bits),
          difficulty = None,
          chainwork = header.chainwork,
          previousblockhash =
            header.previousblockhash.map(DoubleSha256DigestBE.fromHex),
          nextblockhash =
            header.nextblockhash.map(DoubleSha256DigestBE.fromHex),
          target = header.target
        )
        val json = upickle.default.writeJs(result)(
          using Picklers.getBlockHeaderResultPickler)
        jsValueToString(json)
    }
  }

  private def formatOffersList(response: IncomingOfferListResponse): String = {
    val ios: Seq[IncomingDLCOfferDb] = response.offers.map { offer =>
      IncomingDLCOfferDb(
        hash = Sha256Digest.fromHex(offer.hash),
        receivedAt = Instant.ofEpochSecond(offer.receivedAt),
        peer = offer.peer,
        message = offer.message,
        offerTLV = DLCOfferTLV.fromHex(offer.offerTlvHex)
      )
    }

    val offersJson =
      ios.map(io => upickle.default.writeJs(io)(using Picklers.dlcOfferAddW))
    val json = ujson.Arr.from(offersJson)

    jsValueToString(json)

  }

  private def formatContactsList(response: ContactsListResponse): String = {
    val contacts = response.contacts.map { c =>
      DLCContactDb(
        alias = c.alias,
        address = NetworkUtil
          .parseInetSocketAddress(c.address,
                                  org.bitcoins.core.config.DLC.DefaultPort),
        memo = c.memo
      )
    }

    val json = ujson.Arr.from(
      contacts.map(c =>
        upickle.default.writeJs(c)(using Picklers.contactDbPickler))
    )

    jsValueToString(json)
  }

  private def formatUtxos(response: GetUtxosResponse): String = {
    val json = ujson.Arr.from(
      response.utxos.map(utxo =>
        ujson.Obj(
          "outpoint" -> ujson.Obj("txid" -> Str(utxo.txid),
                                  "vout" -> Num(utxo.vout.toDouble)),
          "value" -> Num(utxo.valueSats.toDouble)
        ))
    )

    jsValueToString(json)
  }

  /** Renders the JSON a decode RPC returns like the HTTP cli renders it */
  private def formatJson(response: JsonResponse): String =
    formatJson(response.json)

  /** Renders JSON the server returns like the HTTP cli renders it */
  private def formatJson(json: String): String =
    jsValueToString(ujson.read(json))

  /** What the HTTP server returns for a message it may have written to a file
    */
  private def formatWritten(hex: String, writtenTo: Option[String]): String =
    writtenTo.map(path => s"Written to $path").getOrElse(hex)

  private def formatAccept(response: DlcAcceptResponse): String =
    formatWritten(response.acceptHex, response.writtenTo)

  private def formatSign(response: DlcSignResponse): String =
    formatWritten(response.signHex, response.writtenTo)

  /** The HTTP server returns the transaction when it wasn't broadcast and its
    * txid when it was
    */
  private def formatClosingTx(response: DlcClosingTxResponse): String =
    response.txHex.getOrElse(response.txid)

  /** Builds the JSON the HTTP server returns for analyzepsbt */
  private def formatAnalyzePsbt(response: AnalyzePsbtResponse): String = {
    val inputs = response.inputs.map { input =>
      val missingSigs: Vector[(String, ujson.Value)] =
        if (input.missingSigs.isEmpty) Vector.empty
        else
          Vector(
            "missing_sigs" -> ujson.Arr.from(input.missingSigs.map(Str(_))))
      ujson.Obj.from(
        Vector("has_utxo" -> ujson.Bool(input.hasUtxo),
               "is_final" -> ujson.Bool(input.isFinal)) ++
          missingSigs ++
          Vector("next" -> Str(input.next)))
    }
    val optionals: Vector[(String, ujson.Value)] = Vector(
      response.feeSats.map(fee => "fee" -> Num(fee.toDouble)),
      response.estimatedVsize.map(vsize =>
        "estimated_vsize" -> Num(vsize.toDouble)),
      response.estimatedSatsPerVbyte.map(rate =>
        "estimated_sats_vbyte" -> Num(rate.toDouble))
    ).flatten
    val json = ujson.Obj.from(
      Vector("inputs" -> ujson.Arr.from(inputs)) ++ optionals ++
        Vector("next" -> Str(response.next)))
    jsValueToString(json)
  }

  private def formatStringArray(values: Seq[String]): String = {
    val json = ujson.Arr.from(values.map(Str(_)))
    jsValueToString(json)
  }
}
