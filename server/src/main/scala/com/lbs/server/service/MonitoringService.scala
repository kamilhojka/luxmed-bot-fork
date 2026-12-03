package com.lbs.server.service

import com.lbs.api.exception.InvalidLoginOrPasswordException
import com.lbs.api.json.model.*
import com.lbs.bot.Bot
import com.lbs.bot.model.{Command, MessageSource, MessageSourceSystem}
import com.lbs.server.conversation.Pager
import com.lbs.server.conversation.Pager.SimpleItemsProvider
import com.lbs.server.service.MonitoringService.*
import com.lbs.common.Scheduler
import com.lbs.server.ThrowableOr
import com.lbs.server.lang.Localization
import com.lbs.server.repository.model.{*, given}
import com.lbs.server.util.DateTimeUtil.*
import com.lbs.server.util.ServerModelConverters.*
import com.typesafe.scalalogging.StrictLogging
import jakarta.annotation.PostConstruct
import org.springframework.beans.factory.annotation.Autowired
import org.springframework.stereotype.Service

import java.time.{LocalDateTime, ZonedDateTime}
import java.util.concurrent.{ConcurrentHashMap, ScheduledFuture}
import scala.collection.mutable
import scala.compiletime.uninitialized
import scala.concurrent.Await
import scala.concurrent.duration.*
import scala.language.implicitConversions
import scala.util.Random
import scala.util.control.NonFatal

@Service
class MonitoringService extends StrictLogging {

  @Autowired
  private[service] var bot: Bot = uninitialized
  @Autowired
  private[service] var dataService: DataService = uninitialized
  @Autowired
  private[service] var apiService: ApiService = uninitialized
  @Autowired
  private[service] var localization: Localization = uninitialized

  private var activeMonitorings = mutable.Map.empty[JLong, (Monitoring, ScheduledFuture[?])]

  private val dbChecker = new Scheduler(1)

  private val monitoringExecutor = new Scheduler(10)

  private val MaxDelay = 10.minute

  private val PeriodBase = 10.minute

  private val PeriodMaxDelta = 5.minute

  private def delay = Random.nextInt(MaxDelay.toSeconds.toInt).seconds

  private def period = (PeriodBase.toSeconds + Random.nextInt(PeriodMaxDelta.toSeconds.toInt)).seconds

  private var checkedOn: ZonedDateTime = uninitialized

  // shortcut: pagination snapshots live until restart; persist them if navigation must survive restarts.
  private val notifications = new ConcurrentHashMap[(MessageSource, String), (SimpleItemsProvider[TermExt], Monitoring)]

  private def notificationPage(items: SimpleItemsProvider[TermExt], monitoring: Monitoring) = {
    val messages = lang(monitoring.userId)
    Pager.renderPage(
      items,
      (term, _, index) => messages.availableTermEntry(term, monitoring, index),
      messages.availableTermsHeader,
      messages,
      PaginationPrefix
    )
  }

  def notifyUserAboutTerms(terms: Seq[TermExt], monitoring: Monitoring): Unit = {
    if (terms.nonEmpty) {
      val items = new SimpleItemsProvider(terms, pageSize = 1)
      val (message, keyboard) = notificationPage(items, monitoring)
      val messageId = Await.result(bot.sendMessageConfirmed(monitoring.source, message, keyboard), 30.seconds)
      notifications.put((monitoring.source, messageId), (items, monitoring))
    }
  }

  def paginateNotification(command: Command): Unit = {
    command.callbackData match {
      case Some(NextPage | PreviousPage) =>
        Option(notifications.get((command.source, command.message.messageId))).foreach { case (items, monitoring) =>
          items.synchronized {
            if (command.callbackData.contains(NextPage)) items.next() else items.previous()
            val (message, keyboard) = notificationPage(items, monitoring)
            bot.sendEditMessage(command.source, command.message.messageId, message, inlineKeyboard = keyboard)
          }
        }
      case _ => // ignore unrelated callbacks
    }
  }

  private[service] def handleAvailableTerms(terms: Seq[TermExt], monitoring: Monitoring): Unit = {
    val sortedTerms = terms.sortBy(_.term.dateTimeFrom.get)
    if (monitoring.autobook) {
      sortedTerms.headOption.foreach(bookAppointment(_, monitoring, monitoring.rebookIfExists))
    } else {
      val notifiedKeys = monitoring.notifiedTermKeys.linesIterator.toSet
      val newTerms = sortedTerms.distinctBy(termKey).filterNot(term => notifiedKeys.contains(termKey(term)))
      if (newTerms.nonEmpty) {
        logger.debug(s"Found ${newTerms.length} new terms by monitoring [#${monitoring.recordId}]")
        notifyUserAboutTerms(newTerms, monitoring)
        val previousKeys = monitoring.notifiedTermKeys
        monitoring.notifiedTermKeys = (notifiedKeys ++ newTerms.map(termKey)).mkString("\n")
        try dataService.saveMonitoring(monitoring)
        catch {
          case NonFatal(ex) =>
            monitoring.notifiedTermKeys = previousKeys
            throw ex
        }
      } else {
        logger.debug(s"No new terms found for monitoring [#${monitoring.recordId}]")
      }
    }
  }

  private def termKey(term: TermExt): String = s"${term.term.scheduleId}_${term.term.dateTimeFrom.get}"

  def findAvailableTerms(monitoring: Monitoring): ThrowableOr[List[TermExt]] = {
    val dateFrom = optimizeDateFrom(monitoring.dateFrom.toLocalDateTime, monitoring.offset)
    if (monitoring.isRehab) {
      apiService.getAvailableRehabTerms(
        monitoring.accountId,
        monitoring.cityId,
        monitoring.cityName,
        monitoring.serviceVariantId,
        Option(monitoring.serviceInstanceId).map(_.toLong).getOrElse(0L),
        monitoring.referralId,
        monitoring.referralTypeId,
        dateFrom,
        monitoring.dateTo.toLocalDateTime,
        timeFrom = monitoring.timeFrom,
        timeTo = monitoring.timeTo,
        facilityId = Option(monitoring.clinicId).map(_.toLong),
        doctorId = monitoring.doctorId
      )
    } else {
      apiService.getAvailableTerms(
        monitoring.accountId,
        monitoring.cityId,
        monitoring.clinicId,
        monitoring.serviceId,
        monitoring.doctorId,
        dateFrom,
        monitoring.dateTo.toLocalDateTime,
        timeFrom = monitoring.timeFrom,
        timeTo = monitoring.timeTo
      )
    }
  }

  private def monitor(monitoring: Monitoring): Unit = {
    logger.debug(s"Looking for available terms. Monitoring [#${monitoring.recordId}]")
    findAvailableTerms(monitoring) match {
      case Right(terms) =>
        if (terms.nonEmpty) {
          handleAvailableTerms(terms, monitoring)
        } else {
          logger.debug(s"No new terms found for monitoring [#${monitoring.recordId}]")
        }
      case Left(ex: InvalidLoginOrPasswordException) =>
        logger.error(s"User entered invalid name or password. Monitoring will be disabled", ex)
        bot.sendMessage(monitoring.source, lang(monitoring.userId).invalidLoginOrPassword)
        val activeUserMonitorings = dataService.getActiveMonitorings(monitoring.accountId)
        activeUserMonitorings.foreach { m =>
          deactivateMonitoring(m.accountId, m.recordId)
        }
      case Left(ex) => logger.error(s"Unable to receive terms by monitoring [#${monitoring.recordId}]", ex)
    }
  }

  private def optimizeDateFrom(date: LocalDateTime, offset: Int) = {
    val nowWithOffset = LocalDateTime.now().plusHours(offset)
    if (date.isBefore(nowWithOffset)) nowWithOffset else date
  }

  private def initializeMonitorings(allMonitorings: Seq[Monitoring]): Unit = {
    allMonitorings.foreach { monitoring =>
      if (monitoring.active && !activeMonitorings.contains(monitoring.recordId)) {
        val delaySnapshot = delay
        val periodSnapshot = period
        val future = monitoringExecutor.schedule(monitor(monitoring), delaySnapshot, periodSnapshot)
        logger.debug(
          s"Scheduled monitoring: [#${monitoring.recordId}] with delay: $delaySnapshot and period: $periodSnapshot"
        )
        activeMonitorings += (monitoring.recordId -> (monitoring -> future))
      }
    }
    logger.debug(s"Number of active monitorings: ${activeMonitorings.size}")
  }

  private def initializeNewMonitorings(): Unit = {
    logger.debug(s"Looking for new monitorings created since $checkedOn")
    val currentTime = ZonedDateTime.now()
    val monitorings = dataService.getActiveMonitoringsSince(checkedOn)
    logger.debug(s"New monitorings found: ${monitorings.length}")
    checkedOn = currentTime
    initializeMonitorings(monitorings)
  }

  def notifyChatAboutExpiredMonitoring(monitoring: Monitoring): Unit = {
    bot.sendMessage(monitoring.source, lang(monitoring.userId).monitoringExpired(monitoring))
  }

  private def disableOutdated(): Unit = {
    val now = ZonedDateTime.now()
    val toDisable = activeMonitorings.collect {
      case (id, (monitoring, _)) if monitoring.dateTo.isBefore(now) =>
        id -> monitoring
    }

    toDisable.foreach { case (id, monitoring) =>
      logger.debug(s"Monitoring [#$id] is going to be disable as outdated")
      notifyChatAboutExpiredMonitoring(monitoring)
      deactivateMonitoring(monitoring.accountId, id)
    }
  }

  private def updateMonitorings(): Unit = {
    initializeNewMonitorings()
    disableOutdated()
  }

  private def initializeDbChecker(): Unit = {
    dbChecker.schedule(updateMonitorings(), 1.minute)
  }

  private def bookAppointment(term: TermExt, monitoring: Monitoring, rebookIfExists: Boolean): Unit = {
    val bookingResult = for {
      xsrfToken <- apiService.getXsrfToken(monitoring.accountId)
      locktermRequest =
        if (monitoring.isRehab)
          (term, monitoring.referralId.toLong, monitoring.referralTypeId.toInt).mapTo[ReservationLocktermRequest]
        else
          term.mapTo[ReservationLocktermRequest]
      reservationLocktermResponse <- apiService.reservationLockterm(monitoring.accountId, xsrfToken, locktermRequest)
      temporaryReservationId = reservationLocktermResponse.value.temporaryReservationId
      response <-
        if (reservationLocktermResponse.value.changeTermAvailable && rebookIfExists) {
          logger.info(s"Service [${monitoring.serviceName}] is already booked. Trying to update term")
          bookOrUnlockTerm(
            monitoring.accountId,
            xsrfToken,
            temporaryReservationId,
            apiService.reservationChangeTerm(
              _,
              xsrfToken,
              (reservationLocktermResponse, term).mapTo[ReservationChangetermRequest]
            )
          )
        } else {
          bookOrUnlockTerm(
            monitoring.accountId,
            xsrfToken,
            temporaryReservationId,
            apiService
              .reservationConfirm(_, xsrfToken, (reservationLocktermResponse, term).mapTo[ReservationConfirmRequest])
          )
        }
    } yield response
    bookingResult match {
      case Right(_) =>
        bot.sendMessage(monitoring.source, lang(monitoring.userId).appointmentIsBooked(term, monitoring))
        deactivateMonitoring(monitoring.accountId, monitoring.recordId)
      case Left(ex) =>
        logger.error(s"Unable to book appointment by monitoring [${monitoring.recordId}]", ex)
    }
  }

  private def bookOrUnlockTerm[T](
    accountId: Long,
    xsrfToken: XsrfToken,
    temporaryReservationId: Long,
    fn: (Long) => Either[Throwable, T]
  ): Either[Throwable, T] = {
    fn(accountId) match {
      case r @ Left(_) =>
        apiService.deleteTemporaryReservation(accountId, xsrfToken, temporaryReservationId)
        r
      case r => r
    }
  }

  def deactivateMonitoring(accountId: JLong, monitoringId: JLong): Unit = {
    val activeMonitoringMaybe = activeMonitorings.remove(monitoringId)
    activeMonitoringMaybe match {
      case Some((monitoring, future)) =>
        logger.debug(s"Deactivating scheduled monitoring [#$monitoringId]")
        if (!future.isCancelled) {
          future.cancel(true)
        }
        monitoring.active = false
        dataService.saveMonitoring(monitoring)
      case None =>
        logger.debug(s"Deactivating unscheduled monitoring [#$monitoringId]")
        dataService.findMonitoring(accountId, monitoringId).foreach { monitoring =>
          monitoring.active = false
          dataService.saveMonitoring(monitoring)
        }
    }
  }

  def createMonitoring(monitoring: Monitoring): Monitoring = {
    val userMonitoringsCount = dataService.getActiveMonitoringsCount(monitoring.accountId)
    require(userMonitoringsCount + 1 <= 10, lang(monitoring.userId).maximumMonitoringsLimitExceeded)
    dataService.saveMonitoring(monitoring)
  }

  def getActiveMonitorings(accountId: Long): Seq[Monitoring] = {
    dataService.getActiveMonitorings(accountId)
  }

  def getMonitoringsPage(accountId: Long, start: Int, count: Int): Seq[Monitoring] = {
    dataService.getMonitoringsPage(accountId, start, count)
  }

  def getAllMonitoringsCount(accountId: Long): Long = {
    dataService.getAllMonitoringsCount(accountId)
  }

  def bookAppointmentByScheduleId(accountId: Long, monitoringId: Long, scheduleId: Long, time: Long): Unit = {
    val monitoringMaybe = dataService.findMonitoring(accountId, monitoringId)
    monitoringMaybe match {
      case Some(monitoring) =>
        val termsEither = findAvailableTerms(monitoring)
        termsEither match {
          case Right(terms) =>
            val termMaybe = terms.find(term =>
              term.term.scheduleId == scheduleId && minutesSinceBeginOf2018(term.term.dateTimeFrom.get) == time
            )
            termMaybe match {
              case Some(term) =>
                bookAppointment(term, monitoring, rebookIfExists = true)
              case None =>
                bot.sendMessage(monitoring.source, lang(monitoring.userId).termIsOutdated)
            }
          case Left(ex: InvalidLoginOrPasswordException) =>
            logger.error(s"User entered invalid name or password. Monitoring will be disabled", ex)
            bot.sendMessage(monitoring.source, lang(monitoring.userId).loginHasChangedOrWrong)
          case Left(ex) =>
            logger.error(s"Error occurred during receiving terms for monitoring [#${monitoring.recordId}]", ex)
        }
      case None =>
        logger.debug(s"Monitoring [#$monitoringId] not found in db")
    }
  }

  extension (monitoring: Monitoring)
    def source: MessageSource = MessageSource(MessageSourceSystem(monitoring.sourceSystemId), monitoring.chatId)

  private def lang(userId: Long) = localization.lang(userId)

  @PostConstruct
  private def initialize(): Unit = {
    checkedOn = ZonedDateTime.now()
    val monitorings = dataService.getActiveMonitorings
    logger.debug(s"Active monitorings found: ${monitorings.length}")
    initializeMonitorings(monitorings)
    disableOutdated()
    initializeDbChecker()
  }
}

object MonitoringService {
  val PaginationPrefix = "monitoring_"
  val NextPage = PaginationPrefix + Pager.Tags.Next
  val PreviousPage = PaginationPrefix + Pager.Tags.Previous
}
