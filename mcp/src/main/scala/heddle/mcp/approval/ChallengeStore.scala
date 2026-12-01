package heddle.mcp.approval

import zio.{Duration, IO, Ref, ULayer, ZIO, ZLayer}

/** Why a challenge could not be issued or taken. */
enum ChallengeFault:
  case Unavailable
  case Unknown
  case Expired
  case Replay
  case Mismatch

/** The call a challenge was minted for: one server, one tool, and the hash of its canonical arguments. */
final case class ChallengeBinding(server: String, tool: String, argsHash: String)

/** A challenge a caller may present once, before `expiresAt` (epoch millis). */
final case class Issued(challenge: String, expiresAt: Long)

/** Single-use challenges. `issue` prunes expired rows and refuses once `capacity` rows are still live, so the store
  * cannot grow without a bound. `take` marks a matching challenge spent until it expires. A binding that does not match
  * is left open. A spent challenge is a replay, not a second verification.
  */
trait ChallengeStore:
  def issue(binding: ChallengeBinding, ttl: Duration): IO[ChallengeFault, Issued]
  def take(challenge: String, binding: ChallengeBinding): IO[ChallengeFault, Unit]

object ChallengeStore:
  val Capacity: Int = 256

  def memory: ULayer[ChallengeStore] =
    memory(Capacity)

  def memory(capacity: Int): ULayer[ChallengeStore] =
    ZLayer.fromZIO(Ref.make(Map.empty[String, Slot]).map(slots => Memory(slots, math.max(capacity, 1))))

  private enum Slot:
    case Open(binding: ChallengeBinding, expiresAt: Long)
    case Spent(expiresAt: Long)

  private enum Attempt:
    case Ready(issued: Issued)
    case Collided
    case Full

  private final class Memory(slots: Ref[Map[String, Slot]], capacity: Int) extends ChallengeStore:
    def issue(binding: ChallengeBinding, ttl: Duration): IO[ChallengeFault, Issued] =
      ZIO.clockWith(_.instant).flatMap { now =>
        val exp                                         = now.toEpochMilli + ttl.toMillis
        def once(left: Int): IO[ChallengeFault, Issued] =
          zio.Random.nextUUID.map(_.toString).flatMap { id =>
            slots
              .modify { current =>
                val live = current.filter((_, slot) => expiresAt(slot) > now.toEpochMilli)
                if live.size >= capacity then (Attempt.Full, live)
                else if live.contains(id) then (Attempt.Collided, live)
                else (Attempt.Ready(Issued(id, exp)), live.updated(id, Slot.Open(binding, exp)))
              }
              .flatMap {
                case Attempt.Ready(issued)        => ZIO.succeed(issued)
                case Attempt.Full                 => ZIO.fail(ChallengeFault.Unavailable)
                case Attempt.Collided if left > 1 => once(left - 1)
                case Attempt.Collided             => ZIO.fail(ChallengeFault.Unavailable)
              }
          }
        once(8)
      }

    def take(challenge: String, binding: ChallengeBinding): IO[ChallengeFault, Unit] =
      ZIO.clockWith(_.instant).flatMap { now =>
        slots
          .modify { current =>
            current.get(challenge) match
              case Some(slot) if expiresAt(slot) <= now.toEpochMilli =>
                (Left(ChallengeFault.Expired), current - challenge)
              case Some(Slot.Spent(_)) =>
                (Left(ChallengeFault.Replay), current)
              case Some(Slot.Open(bound, _)) if bound != binding =>
                (Left(ChallengeFault.Mismatch), current)
              case Some(Slot.Open(_, exp)) =>
                (Right(()), current.updated(challenge, Slot.Spent(exp)))
              case None =>
                (Left(ChallengeFault.Unknown), current)
          }
          .flatMap(ZIO.fromEither)
      }

    private def expiresAt(slot: Slot): Long = slot match
      case Slot.Open(_, exp) => exp
      case Slot.Spent(exp)   => exp
  end Memory
end ChallengeStore
