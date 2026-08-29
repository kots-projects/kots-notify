package kots.notify.mem

import cats.effect.IO
import kots.notify.{DeliveryLog, DeliveryLogContract}

class MemDeliveryLogSpec extends DeliveryLogContract {
  def log: IO[DeliveryLog[IO]] = MemDeliveryLog.create[IO].map(l => l: DeliveryLog[IO])
}
