package heddle.mcp.apps.host

import zio.*
import zio.test.*

/** JS has no grant file. The layer fails before it touches a path. */
object GrantStoreJsSpec extends ZIOSpecDefault:
  def spec = suite("GrantStore file on JS")(
    test("the file store is unavailable") {
      ZIO.service[GrantStore].provide(GrantStore.file("grants.json", 4)).either.map { opened =>
        assertTrue(opened == Left(GrantStoreError.Unavailable))
      }
    }
  )
