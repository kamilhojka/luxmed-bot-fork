package com.lbs.server.service

import com.lbs.bot.{Bot, createInlineKeyboard}
import com.lbs.bot.model.{Button, MessageSource, TelegramMessageSourceSystem}
import com.lbs.bot.telegram.TelegramBot
import org.mockito.Mockito.*
import org.scalatest.wordspec.AnyWordSpec

import scala.concurrent.{Await, Promise}
import scala.concurrent.duration.*

class BotSpec extends AnyWordSpec {
  "Confirmed delivery" must {
    "preserve Telegram's pending result, message ID, keyboard and failure" in {
      val telegram = mock(classOf[TelegramBot])
      val bot = new Bot(telegram)
      val source = MessageSource(TelegramMessageSourceSystem, "1")
      val keyboard = createInlineKeyboard(Seq(Button("Dalej", "monitoring_next")))
      val pending = Promise[String]()
      when(telegram.sendMessageConfirmed("1", "notification", keyboard)).thenReturn(pending.future)
      val sent = bot.sendMessageConfirmed(source, "notification", keyboard)
      assert(!sent.isCompleted)
      pending.success("42")
      assert(Await.result(sent, 1.second) == "42")
      val failure = new RuntimeException("Telegram rejected the message")
      val rejected = Promise[String]()
      when(telegram.sendMessageConfirmed("1", "notification", keyboard)).thenReturn(rejected.future)
      val retry = bot.sendMessageConfirmed(source, "notification", keyboard)
      rejected.failure(failure)
      assert(Await.result(retry.failed, 1.second) eq failure)
    }
  }
}
