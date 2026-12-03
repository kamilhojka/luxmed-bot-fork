package com.lbs.server.service

import com.lbs.api.json.model.*
import com.lbs.bot.Bot
import com.lbs.bot.model.{Command, InlineKeyboard, Message, MessageSource, TaggedButton, TelegramMessageSourceSystem}
import com.lbs.server.lang.{Pl, Localization}
import com.lbs.server.repository.model.Monitoring
import com.lbs.server.util.DateTimeUtil.minutesSinceBeginOf2018
import org.assertj.core.api.Assertions.{assertThat, assertThatThrownBy}
import org.junit.jupiter.api.Test
import org.mockito.ArgumentCaptor
import org.mockito.ArgumentMatchers.{any, anyLong, anyString, eq as eqTo}
import org.mockito.Mockito.{mock, never, times, verify, verifyNoInteractions, when}

import java.time.{LocalDateTime, LocalTime, ZonedDateTime}
import scala.jdk.CollectionConverters.*
import java.util.concurrent.{CountDownLatch, TimeUnit}
import java.util.concurrent.atomic.AtomicInteger
import scala.concurrent.{Await, ExecutionContext, Future, Promise}
import scala.concurrent.duration.*

class MonitoringServiceSpec {

  private val bot = mock(classOf[Bot])
  private val dataService = mock(classOf[DataService])
  private val apiService = mock(classOf[ApiService])
  private val localization = mock(classOf[Localization])
  private val service = newService()

  when(localization.lang(anyLong())).thenReturn(Pl)
  private val messageIds = new AtomicInteger
  when(bot.sendMessageConfirmed(any(), anyString(), any()))
    .thenAnswer(_ => Future.successful(messageIds.incrementAndGet().toString))
  when(dataService.saveMonitoring(any())).thenAnswer(invocation => invocation.getArgument(0))

  private def newService(): MonitoringService = {
    val service = new MonitoringService
    service.bot = bot
    service.dataService = dataService
    service.apiService = apiService
    service.localization = localization
    service
  }

  private def termAt(dateTime: LocalDateTime, scheduleId: Long): TermExt = {
    val date = LuxmedFunnyDateTime(dateTimeLocal = Some(dateTime))
    val doctor = Doctor(Some("dr"), None, Some("John"), None, None, 50L, Some("Smith"))
    val term = Term(
      Some("Clinic"),
      10L,
      5L,
      date,
      date,
      doctor,
      None,
      isAdditional = false,
      isImpediment = false,
      isTelemedicine = false,
      1L,
      scheduleId,
      100L
    )
    TermExt(AdditionalData(isPreparationRequired = false, preparationItems = Nil), term)
  }

  private def monitoring: Monitoring = {
    val monitoring = Monitoring(
      userId = 1L,
      username = "testuser",
      accountId = 1L,
      chatId = "1",
      sourceSystemId = TelegramMessageSourceSystem.id,
      payerId = 1L,
      cityId = 1L,
      cityName = "Krakow",
      clinicId = Some(10L),
      clinicName = "Clinic",
      serviceId = 100L,
      serviceName = "Consultation",
      doctorId = None,
      doctorName = "Any",
      dateFrom = ZonedDateTime.now(),
      dateTo = ZonedDateTime.now().plusMonths(1),
      timeFrom = LocalTime.of(7, 0),
      timeTo = LocalTime.of(21, 0),
      offset = 0
    )
    monitoring.recordId = 1L
    monitoring
  }

  @Test
  def fetchCurrentTermsUsingMonitoringFiltersAndOffsetWithoutSavingOrBooking(): Unit = {
    val activeMonitoring = monitoring
    activeMonitoring.dateFrom = ZonedDateTime.now().minusDays(1)
    activeMonitoring.offset = 3
    activeMonitoring.notifiedTermKeys = "already shown"
    when(
      apiService.getAvailableTerms(anyLong(), anyLong(), any(), anyLong(), any(), any(), any(), any(), any(), anyLong())
    )
      .thenReturn(Right(Nil))

    val earliest = LocalDateTime.now().plusHours(3)
    assertThat(service.findAvailableTerms(activeMonitoring)).isEqualTo(Right(Nil))
    val latest = LocalDateTime.now().plusHours(3)

    val fromDate = ArgumentCaptor.forClass(classOf[LocalDateTime])
    verify(apiService).getAvailableTerms(
      eqTo(1L),
      eqTo(1L),
      eqTo(Some(10L)),
      eqTo(100L),
      eqTo(None),
      fromDate.capture(),
      eqTo(activeMonitoring.dateTo.toLocalDateTime),
      eqTo(activeMonitoring.timeFrom),
      eqTo(activeMonitoring.timeTo),
      anyLong()
    )
    assertThat(fromDate.getValue).isAfterOrEqualTo(earliest).isBeforeOrEqualTo(latest)
    assertThat(activeMonitoring.notifiedTermKeys).isEqualTo("already shown")
    verifyNoInteractions(bot, dataService)
  }

  @Test
  def fetchRehabTermsUsingAllSavedReferralAndFacilityFilters(): Unit = {
    val activeMonitoring = monitoring
    activeMonitoring.isRehab = true
    activeMonitoring.dateFrom = ZonedDateTime.now().plusDays(2)
    activeMonitoring.serviceVariantId = 200L
    activeMonitoring.serviceInstanceId = 123L
    activeMonitoring.referralId = 456L
    activeMonitoring.referralTypeId = 2
    activeMonitoring.doctorId = 50L
    when(
      apiService.getAvailableRehabTerms(
        anyLong(),
        anyLong(),
        anyString(),
        anyLong(),
        anyLong(),
        anyLong(),
        any(),
        any(),
        any(),
        any(),
        any(),
        any(),
        any()
      )
    ).thenReturn(Right(Nil))

    assertThat(service.findAvailableTerms(activeMonitoring)).isEqualTo(Right(Nil))
    verify(apiService).getAvailableRehabTerms(
      1L,
      1L,
      "Krakow",
      200L,
      123L,
      456L,
      2,
      activeMonitoring.dateFrom.toLocalDateTime,
      activeMonitoring.dateTo.toLocalDateTime,
      activeMonitoring.timeFrom,
      activeMonitoring.timeTo,
      Some(10L),
      Some(50L)
    )

    activeMonitoring.serviceInstanceId = null
    service.findAvailableTerms(activeMonitoring)
    verify(apiService).getAvailableRehabTerms(
      1L,
      1L,
      "Krakow",
      200L,
      0L,
      456L,
      2,
      activeMonitoring.dateFrom.toLocalDateTime,
      activeMonitoring.dateTo.toLocalDateTime,
      activeMonitoring.timeFrom,
      activeMonitoring.timeTo,
      Some(10L),
      Some(50L)
    )
    verifyNoInteractions(bot, dataService)
  }

  @Test
  def reserveARehabResultUsingTheSameMonitoringSearch(): Unit = {
    val activeMonitoring = monitoring
    activeMonitoring.isRehab = true
    activeMonitoring.serviceVariantId = 200L
    activeMonitoring.serviceInstanceId = 123L
    activeMonitoring.referralId = 456L
    activeMonitoring.referralTypeId = 2
    val date = LocalDateTime.now().plusDays(1).withSecond(0).withNano(0)
    when(dataService.findMonitoring(1L, 1L)).thenReturn(Some(activeMonitoring))
    when(
      apiService.getAvailableRehabTerms(
        anyLong(),
        anyLong(),
        anyString(),
        anyLong(),
        anyLong(),
        anyLong(),
        any(),
        any(),
        any(),
        any(),
        any(),
        any(),
        any()
      )
    ).thenReturn(Right(List(termAt(date, 7L))))
    when(apiService.getXsrfToken(1L)).thenReturn(Left(new RuntimeException("Stop before booking")))

    service.bookAppointmentByScheduleId(1L, 1L, 7L, minutesSinceBeginOf2018(date))

    verify(apiService).getXsrfToken(1L)
    verify(apiService, never()).getAvailableTerms(
      anyLong(),
      anyLong(),
      any(),
      anyLong(),
      any(),
      any(),
      any(),
      any(),
      any(),
      anyLong()
    )
    verify(dataService, never()).saveMonitoring(any())
  }

  @Test
  def notifyAboutNewEarlierAndLaterTermsOnlyOnce(): Unit = {
    val activeMonitoring = monitoring
    val first = termAt(LocalDateTime.of(2026, 12, 3, 12, 0), 1L)
    val later = termAt(LocalDateTime.of(2026, 12, 4, 12, 0), 2L)
    val earlier = termAt(LocalDateTime.of(2026, 12, 2, 12, 0), 3L)

    service.handleAvailableTerms(Seq(first), activeMonitoring)
    service.handleAvailableTerms(Seq(later, first, earlier), activeMonitoring)
    service.handleAvailableTerms(Seq(first, earlier, later), activeMonitoring)

    val messages = ArgumentCaptor.forClass(classOf[String])
    verify(bot, times(2)).sendMessageConfirmed(any(), messages.capture(), any())
    verify(dataService, times(2)).saveMonitoring(activeMonitoring)
    assertThat(messages.getAllValues.get(1))
      .contains("/reserve_1_3_", "/reserve_1_2_", "Strona 1 z 1")
      .doesNotContain("/reserve_1_1_")
    assertThat(activeMonitoring.notifiedTermKeys.linesIterator.size).isEqualTo(3)
    assertThat(activeMonitoring.active).isTrue
  }

  @Test
  def ignoreLegacyBestTermEvenWhenItIsInThePast(): Unit = {
    val activeMonitoring = monitoring
    activeMonitoring.bestTermDateTime = LocalDateTime.of(2026, 11, 26, 13, 30)

    service.handleAvailableTerms(Seq(termAt(LocalDateTime.of(2026, 12, 3, 12, 0), 1L)), activeMonitoring)

    verify(bot, times(1)).sendMessageConfirmed(any(), anyString(), any())
    verify(dataService, times(1)).saveMonitoring(activeMonitoring)
    assertThat(activeMonitoring.active).isTrue
  }

  @Test
  def distinguishSchedulesAndTimesAndDeduplicateTheSameTerm(): Unit = {
    val activeMonitoring = monitoring
    val date = LocalDateTime.of(2026, 12, 3, 12, 0)
    val first = termAt(date, 1L)

    service.handleAvailableTerms(Seq(first, first, termAt(date, 2L), termAt(date.plusHours(1), 1L)), activeMonitoring)
    service.handleAvailableTerms(Seq(first, termAt(date, 2L), termAt(date.plusHours(1), 1L)), activeMonitoring)

    val message = ArgumentCaptor.forClass(classOf[String])
    verify(bot, times(1)).sendMessageConfirmed(any(), message.capture(), any())
    assertThat(message.getValue.split("/reserve_").length - 1).isEqualTo(3)
    assertThat(message.getValue).contains("Strona 1 z 1")
    assertThat(activeMonitoring.notifiedTermKeys.linesIterator.size).isEqualTo(3)
  }

  @Test
  def rememberTermsAfterTheyDisappearAndAfterRestart(): Unit = {
    val activeMonitoring = monitoring
    val term = termAt(LocalDateTime.of(2026, 12, 3, 12, 0), 1L)
    service.handleAvailableTerms(Seq(term), activeMonitoring)
    service.handleAvailableTerms(Nil, activeMonitoring)

    val reloadedMonitoring = monitoring
    reloadedMonitoring.notifiedTermKeys = activeMonitoring.notifiedTermKeys
    newService().handleAvailableTerms(Seq(term), reloadedMonitoring)

    verify(bot, times(1)).sendMessageConfirmed(any(), anyString(), any())
    verify(dataService, times(1)).saveMonitoring(activeMonitoring)
  }

  @Test
  def reportAll67TermsAfterSendingAndBrowseAtMostFiveAppointmentsPerPage(): Unit = {
    val activeMonitoring = monitoring
    val date = LocalDateTime.of(2026, 12, 3, 12, 0)
    val terms = (1L to 67L).map(id => termAt(date.plusHours(id), id))

    service.handleAvailableTerms(terms.reverse, activeMonitoring)
    assertThat(activeMonitoring.notifiedTermKeys.linesIterator.size).isEqualTo(67)
    service.handleAvailableTerms(terms, activeMonitoring)
    service.handleAvailableTerms(Nil, activeMonitoring)
    service.handleAvailableTerms(terms.reverse, activeMonitoring)

    val message = ArgumentCaptor.forClass(classOf[String])
    val keyboard = ArgumentCaptor.forClass(classOf[Option[InlineKeyboard]])
    verify(bot).sendMessageConfirmed(any(), message.capture(), keyboard.capture())
    assertThat(message.getValue).startsWith("✅ Nowe terminy z monitoringu. Strona 1 z 14\n\n")
    (1L to 5L).foreach(id => assertThat(message.getValue).contains(s"/reserve_1_${id}_"))
    assertThat(message.getValue.split("/reserve_").length - 1).isEqualTo(5)
    assertThat(message.getValue).doesNotContain("/reserve_1_6_")
    val next = keyboard.getValue.get.buttons.flatten.head.asInstanceOf[TaggedButton]
    assertThat(next.label).isEqualTo("Dalej")
    assertThat(next.tag).isEqualTo(MonitoringService.NextPage)

    (2 to 14).foreach(_ => service.paginateNotification(pageCommand("1", MonitoringService.NextPage)))
    val edits = ArgumentCaptor.forClass(classOf[String])
    val keyboards = ArgumentCaptor.forClass(classOf[Option[InlineKeyboard]])
    verify(bot, times(13)).sendEditMessage(any(), eqTo("1"), edits.capture(), keyboards.capture())
    edits.getAllValues.asScala.zipWithIndex.foreach { case (text, index) =>
      val pageTerms = terms.slice((index + 1) * 5, (index + 2) * 5)
      assertThat(text).contains(s"Strona ${index + 2} z 14")
      pageTerms.foreach(term => assertThat(text).contains(s"/reserve_1_${term.term.scheduleId}_"))
      assertThat(text.split("/reserve_").length - 1).isEqualTo(pageTerms.size)
    }
    val previous = keyboards.getAllValues.get(12).get.buttons.flatten.head.asInstanceOf[TaggedButton]
    assertThat(previous.label).isEqualTo("Wstecz")
    assertThat(previous.tag).isEqualTo(MonitoringService.PreviousPage)
    verify(dataService).saveMonitoring(activeMonitoring)
    assertThat(activeMonitoring.active).isTrue
  }

  private def pageCommand(messageId: String, tag: String): Command =
    Command(MessageSource(TelegramMessageSourceSystem, "1"), Message(messageId), Some(tag))

  @Test
  def keepPaginationIndependentAcrossNotificationsAndMonitorings(): Unit = {
    val activeMonitoring = monitoring
    val date = LocalDateTime.of(2026, 12, 3, 12, 0)
    val first = (1L to 11L).map(id => termAt(date.plusHours(id), id))
    val second = (12L to 18L).map(id => termAt(date.plusHours(id), id))
    service.handleAvailableTerms(first, activeMonitoring)
    service.paginateNotification(pageCommand("1", MonitoringService.NextPage))
    service.handleAvailableTerms(first ++ second, activeMonitoring)
    val anotherMonitoring = monitoring
    anotherMonitoring.recordId = 2L
    service.handleAvailableTerms(first, anotherMonitoring)
    service.paginateNotification(pageCommand("3", MonitoringService.NextPage))
    service.paginateNotification(pageCommand("2", MonitoringService.NextPage))
    service.paginateNotification(pageCommand("1", MonitoringService.NextPage))
    service.paginateNotification(pageCommand("2", MonitoringService.PreviousPage))
    service.paginateNotification(pageCommand("1", MonitoringService.PreviousPage))

    val edits = ArgumentCaptor.forClass(classOf[String])
    verify(bot, times(3)).sendEditMessage(any(), eqTo("1"), edits.capture(), any())
    val oldPages = edits.getAllValues.asScala.toSeq
    assertThat(oldPages(0)).contains("Strona 2 z 3", "/reserve_1_6_")
    assertThat(oldPages(1)).contains("Strona 3 z 3", "/reserve_1_11_")
    assertThat(oldPages(2)).contains("Strona 2 z 3", "/reserve_1_6_")
    val anotherEdit = ArgumentCaptor.forClass(classOf[String])
    verify(bot).sendEditMessage(any(), eqTo("3"), anotherEdit.capture(), any())
    assertThat(anotherEdit.getValue).contains("Strona 2 z 3", "/reserve_2_6_")
    val newEdits = ArgumentCaptor.forClass(classOf[String])
    verify(bot, times(2)).sendEditMessage(any(), eqTo("2"), newEdits.capture(), any())
    assertThat(newEdits.getAllValues.get(0)).contains("Strona 2 z 2", "/reserve_1_17_")
    assertThat(newEdits.getAllValues.get(1)).contains("Strona 1 z 2", "/reserve_1_12_")
    assertThat(activeMonitoring.notifiedTermKeys.linesIterator.size).isEqualTo(18)
  }

  @Test
  def ignoreUnknownMessagesAndChatsAndClampPageBoundaries(): Unit = {
    val activeMonitoring = monitoring
    val date = LocalDateTime.of(2026, 12, 3, 12, 0)
    service.handleAvailableTerms(Seq(termAt(date, 1L)), activeMonitoring)
    service.paginateNotification(pageCommand("unknown", MonitoringService.NextPage))
    service.paginateNotification(
      pageCommand("1", MonitoringService.NextPage)
        .copy(source = MessageSource(TelegramMessageSourceSystem, "another chat"))
    )
    service.paginateNotification(pageCommand("1", "unrelated"))
    verify(bot, never()).sendEditMessage(any(), anyString(), anyString(), any())
    service.paginateNotification(pageCommand("1", MonitoringService.PreviousPage))
    service.paginateNotification(pageCommand("1", MonitoringService.NextPage))
    val message = ArgumentCaptor.forClass(classOf[String])
    verify(bot, times(2)).sendEditMessage(any(), eqTo("1"), message.capture(), any())
    assertThat(message.getValue).contains("Strona 1 z 1", "/reserve_1_1_")
  }

  @Test
  def emptyResultsSendNothingAndPreserveHistory(): Unit = {
    val activeMonitoring = monitoring
    activeMonitoring.notifiedTermKeys = "already reported"
    service.handleAvailableTerms(Nil, activeMonitoring)
    service.notifyUserAboutTerms(Nil, activeMonitoring)
    assertThat(activeMonitoring.notifiedTermKeys).isEqualTo("already reported")
    assertThat(activeMonitoring.active).isTrue
    verifyNoInteractions(bot, dataService)
  }

  @Test
  def waitForTelegramConfirmationBeforeReportingAnyAppointments(): Unit = {
    val activeMonitoring = monitoring
    val pending = Promise[String]()
    val sending = new CountDownLatch(1)
    when(bot.sendMessageConfirmed(any(), anyString(), any())).thenAnswer { _ =>
      sending.countDown()
      pending.future
    }
    val terms = (1L to 7L).map(id => termAt(LocalDateTime.of(2026, 12, 3, 12, 0).plusHours(id), id))
    val delivery = Future(service.handleAvailableTerms(terms, activeMonitoring))(using ExecutionContext.global)
    try {
      assertThat(sending.await(5, TimeUnit.SECONDS)).isTrue
      assertThat(activeMonitoring.notifiedTermKeys).isEmpty()
      verifyNoInteractions(dataService)
    } finally pending.trySuccess("confirmed")
    Await.result(delivery, 5.seconds)
    assertThat(activeMonitoring.notifiedTermKeys.linesIterator.size).isEqualTo(7)
    verify(dataService).saveMonitoring(activeMonitoring)
  }

  @Test
  def keepNotificationHistorySeparateForEachMonitoring(): Unit = {
    val term = termAt(LocalDateTime.of(2026, 12, 3, 12, 0), 1L)
    service.handleAvailableTerms(Seq(term), monitoring)
    service.handleAvailableTerms(Seq(term), monitoring)

    verify(bot, times(2)).sendMessageConfirmed(any(), anyString(), any())
  }

  @Test
  def doNotMarkTermsAsShownWhenSendingFails(): Unit = {
    val activeMonitoring = monitoring
    val terms = (1L to 7L).map(id => termAt(LocalDateTime.of(2026, 12, 3, 12, 0).plusHours(id), id))
    when(bot.sendMessageConfirmed(any(), anyString(), any()))
      .thenReturn(Future.failed(new RuntimeException("Send failed")))
      .thenReturn(Future.successful("retry"))

    assertThatThrownBy(() => service.handleAvailableTerms(terms, activeMonitoring))
      .isInstanceOf(classOf[RuntimeException])
    assertThat(activeMonitoring.notifiedTermKeys).isEmpty()
    verifyNoInteractions(dataService)

    service.handleAvailableTerms(terms, activeMonitoring)
    service.handleAvailableTerms(terms, activeMonitoring)
    assertThat(activeMonitoring.notifiedTermKeys.linesIterator.size).isEqualTo(7)
    verify(bot, times(2)).sendMessageConfirmed(any(), anyString(), any())
    verify(dataService, times(1)).saveMonitoring(activeMonitoring)
  }

  @Test
  def restoreNotificationHistoryWhenSavingFails(): Unit = {
    val activeMonitoring = monitoring
    val terms = Seq(termAt(LocalDateTime.of(2026, 12, 3, 12, 0), 1L))
    when(dataService.saveMonitoring(any()))
      .thenThrow(new RuntimeException("Save failed"))
      .thenAnswer(invocation => invocation.getArgument(0))

    assertThatThrownBy(() => service.handleAvailableTerms(terms, activeMonitoring))
      .isInstanceOf(classOf[RuntimeException])
    assertThat(activeMonitoring.notifiedTermKeys).isEmpty()

    service.handleAvailableTerms(terms, activeMonitoring)
    verify(bot, times(2)).sendMessageConfirmed(any(), anyString(), any())
    assertThat(activeMonitoring.notifiedTermKeys).isNotEmpty()
  }

  @Test
  def retryTheEarliestAutomaticBookingEvenIfItWasPreviouslyShown(): Unit = {
    val activeMonitoring = monitoring
    activeMonitoring.autobook = true
    val date = LocalDateTime.of(2026, 12, 3, 12, 0)
    activeMonitoring.notifiedTermKeys = s"1_$date"
    when(apiService.getXsrfToken(anyLong())).thenReturn(Right(XsrfToken("token", Nil)))
    when(apiService.reservationLockterm(anyLong(), any(), any())).thenReturn(Left(new RuntimeException("Unavailable")))
    val terms = Seq(termAt(date.plusHours(1), 2L), termAt(date, 1L))

    service.handleAvailableTerms(terms, activeMonitoring)
    service.handleAvailableTerms(terms, activeMonitoring)

    val request = ArgumentCaptor.forClass(classOf[ReservationLocktermRequest])
    verify(apiService, times(2)).reservationLockterm(anyLong(), any(), request.capture())
    assertThat(request.getAllValues.asScala.map(_.scheduleId).toSeq).isEqualTo(Seq(1L, 1L))
    verifyNoInteractions(bot, dataService)
  }
}
