package heddle.oauth.passkey

import scala.annotation.unused
import zio.ZLayer

private[passkey] object PasskeyStorePlatform:
  def file(@unused path: String, @unused capacity: Int): ZLayer[Any, PasskeyStoreError, PasskeyStore] =
    ZLayer.fail(PasskeyStoreError.Unavailable)
