package com.lbs.server.service

import com.lbs.api.json.model.*
import com.lbs.bot.Bot
import com.lbs.bot.model.TelegramMessageSourceSystem
import com.lbs.server.lang.{En, Localization}
import com.lbs.server.repository.model.Monitoring
import com.lbs.server.util.DateTimeUtil.minutesSinceBeginOf2018
import org.assertj.core.api.Assertions.{assertThat, assertThatThrownBy}
import org.junit.jupiter.api.Test
import org.mockito.ArgumentCaptor
import org.mockito.ArgumentMatchers.{any, anyLong, anyString, eq as eqTo}
import org.mockito.Mockito.{doThrow, mock, never, times, verify, verifyNoInteractions, when}

import java.time.{LocalDateTime, LocalTime, ZonedDateTime}
import scala.jdk.CollectionConverters.*

class MonitoringServiceSpec {

  private val bot = mock(classOf[Bot])
  private val dataService = mock(classOf[DataService])
  private val apiService = mock(classOf[ApiService])
  private val localization = mock(classOf[Localization])
  private val service = newService()

  when(localization.lang(anyLong())).thenReturn(En)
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
    verify(bot, times(2)).sendMessage(any(), messages.capture())
    verify(dataService, times(2)).saveMonitoring(activeMonitoring)
    assertThat(messages.getAllValues.get(1)).contains("/reserve_1_2_", "/reserve_1_3_").doesNotContain("/reserve_1_1_")
    assertThat(activeMonitoring.notifiedTermKeys.linesIterator.size).isEqualTo(3)
    assertThat(activeMonitoring.active).isTrue
  }

  @Test
  def ignoreLegacyBestTermEvenWhenItIsInThePast(): Unit = {
    val activeMonitoring = monitoring
    activeMonitoring.bestTermDateTime = LocalDateTime.of(2026, 11, 26, 13, 30)

    service.handleAvailableTerms(Seq(termAt(LocalDateTime.of(2026, 12, 3, 12, 0), 1L)), activeMonitoring)

    verify(bot, times(1)).sendMessage(any(), anyString())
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
    verify(bot, times(1)).sendMessage(any(), message.capture())
    assertThat(message.getValue.split("/reserve_").length - 1).isEqualTo(3)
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

    verify(bot, times(1)).sendMessage(any(), anyString())
    verify(dataService, times(1)).saveMonitoring(activeMonitoring)
  }

  @Test
  def rememberOnlyShownTermsAndSendTheRestOnTheNextCheck(): Unit = {
    val activeMonitoring = monitoring
    val date = LocalDateTime.of(2026, 12, 3, 12, 0)
    val terms = (1L to 7L).map(id => termAt(date.plusHours(id), id))

    service.handleAvailableTerms(terms.reverse, activeMonitoring)

    assertThat(activeMonitoring.notifiedTermKeys.linesIterator.size).isEqualTo(5)
    service.handleAvailableTerms(terms, activeMonitoring)
    service.handleAvailableTerms(terms, activeMonitoring)

    val messages = ArgumentCaptor.forClass(classOf[String])
    verify(bot, times(2)).sendMessage(any(), messages.capture())
    val sent = messages.getAllValues.asScala.toSeq
    assertThat(sent.head.split("/reserve_").length - 1).isEqualTo(5)
    assertThat(sent.head).doesNotContain("/reserve_1_6_", "/reserve_1_7_")
    assertThat(sent.head.indexOf("/reserve_1_1_")).isLessThan(sent.head.indexOf("/reserve_1_2_"))
    assertThat(sent(1).split("/reserve_").length - 1).isEqualTo(2)
    assertThat(sent(1)).contains("/reserve_1_6_", "/reserve_1_7_")
    assertThat(activeMonitoring.notifiedTermKeys.linesIterator.size).isEqualTo(7)
    verify(dataService, times(2)).saveMonitoring(activeMonitoring)
  }

  @Test
  def keepNotificationHistorySeparateForEachMonitoring(): Unit = {
    val term = termAt(LocalDateTime.of(2026, 12, 3, 12, 0), 1L)
    service.handleAvailableTerms(Seq(term), monitoring)
    service.handleAvailableTerms(Seq(term), monitoring)

    verify(bot, times(2)).sendMessage(any(), anyString())
  }

  @Test
  def doNotMarkTermsAsShownWhenSendingFails(): Unit = {
    val activeMonitoring = monitoring
    val terms = Seq(termAt(LocalDateTime.of(2026, 12, 3, 12, 0), 1L))
    doThrow(new RuntimeException("Send failed")).doNothing().when(bot).sendMessage(any(), anyString())

    assertThatThrownBy(() => service.handleAvailableTerms(terms, activeMonitoring))
      .isInstanceOf(classOf[RuntimeException])
    assertThat(activeMonitoring.notifiedTermKeys).isEmpty()
    verifyNoInteractions(dataService)

    service.handleAvailableTerms(terms, activeMonitoring)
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
    verify(bot, times(2)).sendMessage(any(), anyString())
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
