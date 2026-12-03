package com.lbs.server.conversation

import com.lbs.bot.model.{Command, Message, MessageSource, TelegramMessageSourceSystem}
import com.lbs.server.conversation.Login.UserId
import com.lbs.server.conversation.base.ConversationTestProbe
import com.lbs.server.service.{DataService, MonitoringService}
import org.mockito.Mockito.*

class ChatSpec extends AkkaTestKit {
  "Chat" must {
    "route checks from any conversation, forward paging, and preserve reservation handling" in {
      val source = MessageSource(TelegramMessageSourceSystem, "1")
      val userId = UserId(1L, "testuser", 1L, source)
      val viewer = ConversationTestProbe[MonitoringTermsViewer]()
      val help = ConversationTestProbe[Help]()
      val monitorings = ConversationTestProbe[Monitorings]()
      val monitoringService = mock(classOf[MonitoringService])
      val chat = new Chat(
        userId,
        mock(classOf[DataService]),
        monitoringService,
        _ => ConversationTestProbe[Book]().conversation,
        _ => ConversationTestProbe[RehabBook]().conversation,
        _ => help.conversation,
        _ => monitorings.conversation,
        _ => viewer.conversation,
        _ => ConversationTestProbe[MonitoringsHistory]().conversation,
        _ => ConversationTestProbe[HistoryViewer]().conversation,
        _ => ConversationTestProbe[ReservedVisitsViewer]().conversation,
        _ => ConversationTestProbe[Settings]().conversation,
        _ => ConversationTestProbe[Account]().conversation
      )(system)
      def command(text: String): Command = Command(source, Message("1", Some(text)))

      chat.start()
      chat ! command("/monitorings")
      awaitAssert(verify(monitorings.conversation).restart())
      chat ! command("/check_42")
      viewer.expectMsg("42")

      val next = Command(source, Message("page"), Some(Pager.Tags.Next))
      chat ! next
      viewer.expectMsg(next)
      chat ! command("/help")
      help.expectMsg(command("/help"))
      val notificationNext = Command(source, Message("old-notification"), Some(MonitoringService.NextPage))
      chat ! notificationNext
      awaitAssert(verify(monitoringService).paginateNotification(notificationNext))
      chat ! command("/check_99")
      viewer.expectMsg("99")
      val notificationPrevious = notificationNext.copy(callbackData = Some(MonitoringService.PreviousPage))
      chat ! notificationPrevious
      awaitAssert(verify(monitoringService).paginateNotification(notificationPrevious))
      chat ! command("/reserve_99_100_12345")
      awaitAssert(verify(monitoringService).bookAppointmentByScheduleId(userId.accountId, 99L, 100L, 12345L))
    }
  }
}
