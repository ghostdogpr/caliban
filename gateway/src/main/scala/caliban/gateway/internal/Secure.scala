package caliban.gateway.internal

import zio.Random.RandomScala
import zio.{ Random, ZIO }

import java.security.SecureRandom

object Secure {
  private[internal] lazy val secureRandom: Random =
    RandomScala(new SecureRandom())

  def secured[R, E, A](f: => ZIO[R, E, A]): ZIO[R, E, A] =
    ZIO.withRandom(secureRandom)(f)
}
