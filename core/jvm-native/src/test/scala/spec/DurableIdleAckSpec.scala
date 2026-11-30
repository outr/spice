package spec

import fabric.rw.*
import org.scalatest.matchers.should.Matchers
import org.scalatest.wordspec.AnyWordSpec
import rapid.Task
import spice.http.{ConnectionStatus, WebSocket}
import spice.http.durable.*

import java.util.concurrent.ConcurrentLinkedQueue
import scala.concurrent.duration.*
import scala.jdk.CollectionConverters.*

/** An open durable socket acks what came in once, a batch's delay after it came, and with nothing coming in sends
  * nothing: an ack timer looped every `ackBatchDelay` for as long as the socket was open and sent the same seq each
  * time, ten frames a second from every idle socket, each written, sent and read by the peer. */
class DurableIdleAckSpec extends AnyWordSpec with Matchers {
  private class Wire extends WebSocket {
    override def connect(): Task[ConnectionStatus] = Task { _status @= ConnectionStatus.Open; ConnectionStatus.Open }
    override def disconnect(): Unit = _status @= ConnectionStatus.Closed
  }
  private def await(p: => Boolean): Unit = {
    val deadline = System.nanoTime() + 5.seconds.toNanos
    while (!p && System.nanoTime() < deadline) Task.sleep(10.millis).sync()
    p shouldBe true
  }

  "a durable socket's acks" should {
    "be sent once for what came in, and not at all while nothing does" in {
      val socket = new DurableSocket[String, String, String](DurableSocketConfig(), new InMemoryEventLog[String, String],
        "channel")
      val wire = new Wire
      val frames = new ConcurrentLinkedQueue[String]
      wire.send.text.attach(s => { frames.add(s); () })
      wire.connect().sync()
      socket.bind(wire)
      socket.activate()
      def acks: List[String] = frames.asScala.toList.filter(_.contains("\"ack\""))
      // nothing in: no ack, however long it stays open
      Task.sleep(500.millis).sync()
      acks shouldBe Nil
      // three events, fewer than a batch: one ack of the last, after the batch's delay
      (1 to 3).foreach(seq => wire.receive.text @= s"""{"type":"event","seq":$seq,"data":"e$seq"}""")
      await(acks.nonEmpty)
      Task.sleep(500.millis).sync()
      acks.size shouldBe 1
      acks.head should include("\"seq\":3")
      // one more: one more ack
      wire.receive.text @= """{"type":"event","seq":4,"data":"e4"}"""
      await(acks.size == 2)
      Task.sleep(500.millis).sync()
      acks.size shouldBe 2
      acks(1) should include("\"seq\":4")
      socket.close()
    }
  }
}
