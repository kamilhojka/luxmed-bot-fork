package com.lbs.server.conversation

import com.lbs.api.json.model.TermExt
import com.lbs.bot.Bot
import com.lbs.bot.model.Command
import com.lbs.server.conversation.Login.UserId
import com.lbs.server.conversation.Pager.SimpleItemsProvider
import com.lbs.server.conversation.base.Conversation
import com.lbs.server.lang.{Localizable, Localization}
import com.lbs.server.repository.model.Monitoring
import com.lbs.server.service.{DataService, MonitoringService}
import org.apache.pekko.actor.ActorSystem

import java.time.ZonedDateTime

class MonitoringTermsViewer(
  val userId: UserId,
  bot: Bot,
  dataService: DataService,
  monitoringService: MonitoringService,
  val localization: Localization
)(val actorSystem: ActorSystem)
    extends Conversation[Monitoring]
    with Localizable {

  private var termsPager = Option.empty[Pager[TermExt]]

  entryPoint(awaitMonitoring)

  private def awaitMonitoring: Step =
    monologue { case Msg(id: String, _) =>
      val monitoring = id.toLongOption
        .flatMap(dataService.findMonitoring(userId.accountId, _))
        .filter(m => m.active && !m.dateTo.isBefore(ZonedDateTime.now()))
      monitoring match {
        case Some(m) => goto(showTerms).using(m)
        case None =>
          bot.sendMessage(userId.source, lang.monitoringUnavailable)
          end()
      }
    }

  private def showTerms: Step =
    ask { monitoring =>
      termsPager.foreach(_.destroy())
      val pager = new Pager[TermExt](
        userId,
        bot,
        (term, _, index) => lang.availableTermEntry(term, monitoring, index),
        (page, pages) => lang.termsHeader(page, pages),
        None,
        localization,
        self
      )(actorSystem)
      termsPager = Some(pager)
      pager.start()
      pager ! monitoringService
        .findAvailableTerms(monitoring)
        .map(terms => new SimpleItemsProvider(terms.sortBy(_.term.dateTimeFrom.get)))
    } onReply {
      case Msg(cmd: Command, _) =>
        termsPager.foreach(_ ! cmd)
        stay()
      case Msg(Pager.NoItemsFound, _) =>
        bot.sendMessage(userId.source, lang.noMonitoringTerms)
        end()
    }

  beforeDestroy {
    termsPager.foreach(_.destroy())
  }
}
