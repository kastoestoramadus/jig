package machinespir.it.jig

import org.ekrich.config.*
import java.nio.file.{Path, Files}
import scala.util.{Try, Success, Failure}
import scala.jdk.CollectionConverters.*

class PackageTest extends munit.FunSuite:
  case class TestConfig(name: String, age: Int) derives ConfigCodec

  test("read with default config") {
    val config = ConfigFactory.parseString("""
      |name = "John"
      |age = 30
      """.stripMargin)

    val defaultConfig = ConfigFactory
      .defaultOverrides()
      .withFallback(config)
      .withFallback(ConfigFactory.defaultApplication())
      .resolve()

    val tempFile = Files.createTempFile("application", ".conf")
    Files.writeString(tempFile, defaultConfig.root.render(ConfigRenderOptions.defaults))

    System.setProperty("config.file", tempFile.toFile.getAbsolutePath)
    try
      val result = read[TestConfig]
      assertEquals(result, Right(TestConfig("John", 30)))
    finally System.clearProperty("config.file")
  }

  test("read.config with explicit Config object") {
    val config = ConfigFactory.parseString("""
      |name = "Jane"
      |age = 25
      """.stripMargin)

    val result = read.config[TestConfig](config)
    assertEquals(result, Right(TestConfig("Jane", 25)))
  }

  test("read.file from Path") {
    val tempFile = Files.createTempFile("test-config", ".conf")
    try
      Files.writeString(
        tempFile,
        """
        |name = "Bob"
        |age = 40
        """.stripMargin
      )

      val result = read.file[TestConfig](tempFile)
      assertEquals(result, Right(TestConfig("Bob", 40)))
    finally Files.deleteIfExists(tempFile)
  }

  test("read handles invalid config") {
    val config = ConfigFactory.parseString("""
      |name = "Invalid"
      |age = "not a number"
      """.stripMargin)

    val result = read.config[TestConfig](config)
    assert(result.isLeft)
  }

  test("write.file to Path") {
    val tempFile = Files.createTempFile("test-config-write", ".conf")
    try
      val config = TestConfig("Alice", 35)
      val result = write.file(config, tempFile)
      assert(result.isRight)

      val readBack = read.file[TestConfig](tempFile)
      assertEquals(readBack, Right(config))
    finally Files.deleteIfExists(tempFile)
  }

  test("write to String") {
    val config = TestConfig("Charlie", 45)
    val result = write(config)

    val parsedBack = ConfigFactory.parseString(result)
    val readBack = read.config[TestConfig](parsedBack)
    assertEquals(readBack, Right(config))
  }

  test("write formats the output and keeps comments") {
    case class Tls(@comment("PEM file") cert: String) derives ConfigCodec
    case class Pool(size: Int) derives ConfigCodec
    case class Server(@comment("Bind address") host: String, pool: Pool, ports: List[Int], tls: Tls) derives ConfigCodec

    val config = Server("0.0.0.0", Pool(10), List(80, 443), Tls("/etc/cert.pem"))
    val result = write(config)

    assertEquals(
      result,
      """# Bind address
        |host = "0.0.0.0"
        |pool.size = 10
        |ports = [
        |  80
        |  443
        |]
        |tls {
        |  # PEM file
        |  cert = "/etc/cert.pem"
        |}
        |""".stripMargin
    )
    assertEquals(read.config[Server](ConfigFactory.parseString(result)), Right(config))
  }

  test("write leaves JSON and compact output as the render options ask") {
    val config = TestConfig("Eve", 30)

    assertEquals(write(config, renderOptions = ConfigRenderOptions.concise), """{"age":30,"name":"Eve"}""")
    assertEquals(write(config, renderOptions = JigRenderOptions.setFormatted(false)), "age=30,name=Eve")
  }

  test("write puts every line of a multi-line comment behind a #") {
    case class Limits(@comment("Upper bound\nper client") max: Int) derives ConfigCodec

    assertEquals(write(Limits(5)), "# Upper bound\n# per client\nmax = 5\n")
  }

  test("write takes format options") {
    case class Pool(size: Int) derives ConfigCodec
    case class Server(pool: Pool) derives ConfigCodec

    val options = JigFormatOptions.setColonAssign(true).setSimplifyNestedObjects(false)
    assertEquals(write(Server(Pool(10)), formatOptions = options), "pool {\n  size: 10\n}\n")
  }

  test("write renders a value that is not an object") {
    assertEquals(write(5), "5")
    assertEquals(write("a b"), "\"a b\"")
    assertEquals(write(List(1, 2)), "[\n  1\n  2\n]\n")
  }

  test("write handles complex objects") {
    case class ComplexConfig(nested: TestConfig, enabled: Boolean) derives ConfigCodec

    val config = ComplexConfig(TestConfig("Dave", 50), true)
    val result = write(config)
    assert(result.nonEmpty)
  }
