package com.lbs.server.conversation

import com.lbs.api.json.model.*
import com.lbs.bot.Bot
import com.lbs.bot.model.{Command, Message, MessageSource, TelegramMessageSourceSystem}
import com.lbs.server.conversation.Login.UserId
import com.lbs.server.lang.{En, Localization, Pl, Ua}
import com.lbs.server.repository.model.Monitoring
import com.lbs.server.service.{DataService, MonitoringService}
import org.mockito.ArgumentCaptor
import org.mockito.ArgumentMatchers.{any, eq as eqTo}
import org.mockito.Mockito.*

import java.time.{LocalDateTime, LocalTime, ZonedDateTime}

class MonitoringTermsViewerSpec extends AkkaTestKit {
  private val source = MessageSource(TelegramMessageSourceSystem, "1")
  private val userId = UserId(1L, "testuser", 1L, source)

  private def termAt(date: LocalDateTime, id: Long): TermExt = {
    val time = LuxmedFunnyDateTime(dateTimeLocal = Some(date))
    val doctor = Doctor(Some("dr"), None, Some("John"), None, None, 50L, Some("Smith"))
    TermExt(
      AdditionalData(isPreparationRequired = false, preparationItems = Nil),
      Term(Some("Clinic"), 10L, 5L, time, time, doctor, None, false, false, false, 1L, id, 100L)
    )
  }

  private class Fixture {
    val bot = mock(classOf[Bot])
    val dataService = mock(classOf[DataService])
    val monitoringService = mock(classOf[MonitoringService])
    val localization = mock(classOf[Localization])
    val monitoring = new Monitoring
    monitoring.recordId = 42L
    monitoring.accountId = userId.accountId
    monitoring.serviceName = "Consultation"
    monitoring.cityName = "Krakow"
    monitoring.doctorName = "Any"
    monitoring.clinicName = "Any"
    monitoring.dateFrom = ZonedDateTime.now().minusDays(1)
    monitoring.dateTo = ZonedDateTime.now().plusDays(7)
    monitoring.timeFrom = LocalTime.of(7, 0)
    monitoring.timeTo = LocalTime.of(21, 0)
    when(localization.lang(userId.userId)).thenReturn(Pl)
    when(dataService.findMonitoring(userId.accountId, 42L)).thenReturn(Some(monitoring))
    val viewer = new MonitoringTermsViewer(userId, bot, dataService, monitoringService, localization)(system)

    def check(id: String = "42"): Unit = {
      viewer.restart()
      viewer ! id
    }
  }

  "Monitoring terms" must {
    "show all current results in date order across pages, including previously notified terms" in {
      val f = new Fixture
      val date = LocalDateTime.now().plusDays(1).withSecond(0).withNano(0)
      val terms = (1L to 7L).map(id => termAt(date.plusHours(id), id)).toList
      val history = s"1_${date.plusHours(1)}"
      f.monitoring.notifiedTermKeys = history
      f.monitoring.autobook = true
      when(f.monitoringService.findAvailableTerms(f.monitoring)).thenReturn(Right(terms.reverse))

      f.check()
      val firstPage = ArgumentCaptor.forClass(classOf[String])
      awaitAssert(verify(f.bot).sendMessage(eqTo(source), firstPage.capture(), any()))
      assert(firstPage.getValue.contains("/reserve_42_1_"))
      assert(!firstPage.getValue.contains("/reserve_42_6_"))
      assert(firstPage.getValue.split("/reserve_").length - 1 == 5)
      assert(firstPage.getValue.indexOf("/reserve_42_1_") < firstPage.getValue.indexOf("/reserve_42_2_"))

      f.viewer ! Command(source, Message("page"), Some(Pager.Tags.Next))
      val secondPage = ArgumentCaptor.forClass(classOf[String])
      awaitAssert(verify(f.bot).sendEditMessage(eqTo(source), eqTo("page"), secondPage.capture(), any()))
      assert(secondPage.getValue.contains("/reserve_42_6_"))
      assert(secondPage.getValue.contains("/reserve_42_7_"))
      assert(secondPage.getValue.split("/reserve_").length - 1 == 2)

      f.check()
      awaitAssert(verify(f.monitoringService, times(2)).findAvailableTerms(f.monitoring))
      assert(f.monitoring.notifiedTermKeys == history)
      assert(f.monitoring.active)
      verify(f.dataService, never()).saveMonitoring(any())
      verify(f.monitoringService, never()).notifyUserAboutTerms(any(), any())
      f.viewer.destroy()
    }

    "report when there are no available appointments" in {
      val f = new Fixture
      when(f.monitoringService.findAvailableTerms(f.monitoring)).thenReturn(Right(Nil))
      f.check()
      awaitAssert(verify(f.bot).sendMessage(source, Pl.noMonitoringTerms))
      f.viewer.destroy()
    }

    "display API failures without changing the monitoring" in {
      val f = new Fixture
      when(f.monitoringService.findAvailableTerms(f.monitoring))
        .thenReturn(Left(new RuntimeException("API unavailable")))
      f.check()
      awaitAssert(verify(f.bot).sendMessage(source, "API unavailable"))
      assert(f.monitoring.active)
      verify(f.dataService, never()).saveMonitoring(any())
      f.viewer.destroy()
    }

    "reject a missing or another account's monitoring" in {
      val f = new Fixture
      when(f.dataService.findMonitoring(userId.accountId, 99L)).thenReturn(None)
      f.check("99")
      awaitAssert(verify(f.bot).sendMessage(source, Pl.monitoringUnavailable))
      verify(f.dataService).findMonitoring(userId.accountId, 99L)
      verifyNoInteractions(f.monitoringService)
      f.viewer.destroy()
    }

    "reject inactive and expired monitorings" in {
      for (expired <- Seq(false, true)) {
        val f = new Fixture
        if (expired) f.monitoring.dateTo = ZonedDateTime.now().minusDays(1)
        else f.monitoring.active = false
        f.check()
        awaitAssert(verify(f.bot).sendMessage(source, Pl.monitoringUnavailable))
        verifyNoInteractions(f.monitoringService)
        f.viewer.destroy()
      }
    }

    "reject out-of-range identifiers without querying the database" in {
      val f = new Fixture
      f.check("999999999999999999999999999")
      awaitAssert(verify(f.bot).sendMessage(source, Pl.monitoringUnavailable))
      verifyNoInteractions(f.dataService, f.monitoringService)
      f.viewer.destroy()
    }

    "offer a check link using the record identifier in every language" in {
      val f = new Fixture
      for (lang <- Seq(Pl, En, Ua)) {
        assert(lang.monitoringEntry(f.monitoring, 0, 0).contains("/check_42"))
        assert(lang.monitoringEntry(f.monitoring, 0, 0).contains("/cancel_0"))
      }
      assert(Pl.monitoringEntry(f.monitoring, 0, 0).contains("Sprawdź teraz"))
    }
  }
}
