package machinespir.it.jig

import org.ekrich.config.*
import org.ekrich.config.parser.ConfigDocumentFactory
import scala.util.{Try, Success, Failure}
import java.nio.file.{Path, Files}
import scala.jdk.CollectionConverters.*

export org.ekrich.config.{Config, ConfigFactory, ConfigFormatOptions, ConfigRenderOptions}

val JigRenderOptions =
  ConfigRenderOptions.defaults.setComments(true).setJson(false).setOriginComments(false).setFormatted(true)

/** Two-space indent, and an object with a single field written as a path: `pool.size = 10`. */
val JigFormatOptions =
  ConfigFormatOptions.defaults.setDoubleIndent(false).setSimplifyNestedObjects(true)

case class ConfigError(msg: String, errors: List[ConfigEntryError] = List.empty, cause: Throwable = null)
    extends Exception(msg, cause):
  override def toString: String =
    s"""ConfigError(
      |  msg = $msg,
      |  errors = $errors,
      |  cause = $cause
      |)""".stripMargin

  def render: String =
    s"""Configuration error: ${msg}
       |  ${errors.map(e => s" * ${e.render}").mkString("\n")}
       |${if cause != null then "Caused by: " else ""}
       |  ${Option(cause).map(c => s"  ${c.toString}").mkString("\n")}
       |""".stripMargin

object read:
  def apply[A](using reader: ConfigReader[A]): Either[ConfigError, A] =
    Try(ConfigFactory.load()) match
      case Success(config) =>
        reader.read(config.root).toEither.left.map { nel =>
          ConfigError(s"Failed to read config", nel.toList)
        }
      case Failure(e) =>
        Left(ConfigError(s"Failed to load config: ${e.getMessage}"))

  object config:
    def apply[A](config: Config)(using reader: ConfigReader[A]): Either[ConfigError, A] =
      reader.read(config.root).toEither.left.map { nel =>
        ConfigError(s"Failed to read config", nel.toList)
      }

  object file:
    def apply[A](path: Path)(using reader: ConfigReader[A]): Either[ConfigError, A] =
      Try(ConfigFactory.parseFile(path.toFile)) match
        case Success(config) =>
          reader.read(config.root).toEither.left.map { nel =>
            ConfigError(s"Failed to read config", nel.toList)
          }
        case Failure(e) =>
          Left(ConfigError(s"Failed to read config from path ${path}: ${e.getMessage}"))

object write:
  object file:
    def apply[A](
        a: A,
        path: Path,
        includeComments: Boolean = true,
        renderOptions: ConfigRenderOptions = JigRenderOptions,
        formatOptions: ConfigFormatOptions = JigFormatOptions
    )(using
        writer: ConfigWriter[A]
    ): Either[ConfigError, Unit] =
      Try {
        Files.writeString(path, write(a, includeComments, renderOptions, formatOptions))

        ()
      }.toEither.left.map { e =>
        ConfigError(s"Failed to write config to path ${path}: ${e.getMessage}", cause = e)
      }

  /** `formatOptions` apply only when `renderOptions` ask for formatted HOCON, not JSON. */
  def apply[A](
      a: A,
      includeComments: Boolean = true,
      renderOptions: ConfigRenderOptions = JigRenderOptions,
      formatOptions: ConfigFormatOptions = JigFormatOptions
  )(using
      writer: ConfigWriter[A]
  ): String =
    val value = writer.write(a, includeComments)
    val rendered = value.render(renderOptions)
    // a lone scalar is not a HOCON document, so there is nothing to parse and format
    val isDocument = value.valueType == ConfigValueType.OBJECT || value.valueType == ConfigValueType.LIST
    if isDocument && renderOptions.getFormatted && !renderOptions.getJson then
      ConfigDocumentFactory.parseString(rendered).format(formatOptions).render
    else rendered
