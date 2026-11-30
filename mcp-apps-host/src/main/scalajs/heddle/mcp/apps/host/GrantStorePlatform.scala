package heddle.mcp.apps.host

import scala.annotation.unused
import zio.ZLayer

private[host] object GrantStorePlatform:
  def file(@unused path: String, @unused capacity: Int): ZLayer[Any, GrantStoreError, GrantStore] =
    ZLayer.fail(GrantStoreError.Unavailable)
