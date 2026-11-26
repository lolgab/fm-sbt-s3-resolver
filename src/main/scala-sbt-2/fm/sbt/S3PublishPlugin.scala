/*
 * Copyright 2014 Frugal Mechanic (http://frugalmechanic.com)
 *
 * Licensed under the Apache License, Version 2.0 (the "License");
 * you may not use this file except in compliance with the License.
 * You may obtain a copy of the License at
 *
 *     http://www.apache.org/licenses/LICENSE-2.0
 *
 * Unless required by applicable law or agreed to in writing, software
 * distributed under the License is distributed on an "AS IS" BASIS,
 * WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
 * See the License for the specific language governing permissions and
 * limitations under the License.
 */
package fm.sbt

import java.io.{File, IOException}
import java.net.{URI, URL}
import sbt.*
import sbt.Keys.*
import sbt.librarymanagement.{MakePomConfiguration, MavenCache, MavenRepo, ModuleDescriptor, ModuleDescriptorConfiguration, PublishConfiguration, Publisher, PublisherInterface, URLRepository}
import sbt.util.Logger

/**
 * Since sbt 2.1 publishing no longer goes through Apache Ivy, so the Ivy s3:// URLHandler
 * registered by [[S3ResolverPlugin]] is never used, and sbt's own publisher only supports
 * http(s):// and file: repositories.
 *
 * When `publishTo` points at an s3:// repository, this plugin lets sbt publish into a local
 * staging repository (so the layout, checksums and cross-versioned names are exactly what sbt
 * produces for any other repository) and then uploads the staged files to S3.
 */
object S3PublishPlugin extends AutoPlugin {
  override def trigger: PluginTrigger = allRequirements
  override def requires: Plugins = S3ResolverPlugin

  private final case class S3PublishTarget(
    name: String,
    remoteBase: String,
    stagingResolver: Resolver,
    stagingDir: File
  )

  private def stagingName(name: String): String = s"$name (fm-sbt-s3-resolver staging)"

  private def s3Target(publishTo: Option[Resolver], stagingDir: File): Option[S3PublishTarget] = publishTo.flatMap {
    case repo: MavenRepo if repo.root.startsWith("s3://") =>
      Some(S3PublishTarget(repo.name, repo.root, MavenCache(stagingName(repo.name), stagingDir), stagingDir))

    case repo: URLRepository =>
      val artifactPatterns: Vector[String] = repo.patterns.artifactPatterns
      artifactPatterns.headOption.filter(p => p.startsWith("s3://") && p.contains("[organisation]")).map { pattern =>
        val remoteBase: String = pattern.substring(0, pattern.indexOf("[organisation]"))
        val stagingBase: String = stagingDir.getAbsoluteFile.toURI.toString.stripSuffix("/") + "/"
        def toStaging(p: String): String = if (p.startsWith(remoteBase)) stagingBase + p.stripPrefix(remoteBase) else p
        val stagingPatterns = repo.patterns
          .withArtifactPatterns(artifactPatterns.map(toStaging))
          .withIvyPatterns(repo.patterns.ivyPatterns.map(toStaging))
        val stagingResolver = FileRepository(stagingName(repo.name), Resolver.defaultFileConfiguration, stagingPatterns)
        S3PublishTarget(repo.name, remoteBase, stagingResolver, stagingDir)
      }

    case _ => None
  }

  private val s3PublishTarget = taskKey[Option[S3PublishTarget]]("The s3:// publishTo repository, with its local staging repository").withRank(KeyRanks.Invisible)

  override def projectSettings: Seq[Setting[?]] = Seq(
    s3PublishTarget := Def.uncached(s3Target(publishTo.value, target.value / "fm-sbt-s3-resolver-staging")),
    otherResolvers := Def.uncached(otherResolvers.value ++ s3PublishTarget.value.map(_.stagingResolver)),
    publisher := Def.uncached(Publisher(new S3Publisher(publisher.value, s3PublishTarget.value)))
  )

  private final class S3Publisher(underlying: Publisher, s3Target: Option[S3PublishTarget]) extends PublisherInterface {
    override def moduleDescriptor(moduleSetting: ModuleDescriptorConfiguration): ModuleDescriptor = {
      underlying.moduleDescriptor(moduleSetting)
    }

    override def makePomFile(module: ModuleDescriptor, configuration: MakePomConfiguration, log: Logger): File = {
      underlying.makePomFile(module, configuration, log)
    }

    override def publish(module: ModuleDescriptor, configuration: PublishConfiguration, log: Logger): Unit = {
      s3Target.filter(t => configuration.resolverName.contains(t.name)) match {
        case None => underlying.publish(module, configuration, log)
        case Some(t) =>
          IO.delete(t.stagingDir)
          underlying.publish(module, configuration.withResolverName(t.stagingResolver.name), log)
          upload(t, configuration.overwrite, log)
      }
    }

    private def upload(t: S3PublishTarget, overwrite: Boolean, log: Logger): Unit = {
      val files: Seq[(File, URL)] = t.stagingDir.allPaths.get()
        .filter(f => f.isFile && f.getName != "maven-metadata-local.xml")
        .sortBy(_.getPath)
        .map { f =>
          val relativePath: String = IO.relativize(t.stagingDir, f).getOrElse(sys.error(s"$f is not under ${t.stagingDir}"))
          f -> URI.create(t.remoteBase.stripSuffix("/") + "/" + relativePath.replace(File.separatorChar, '/')).toURL()
        }

      val handler: S3URLHandler = new S3URLHandler

      if (!overwrite) {
        files.foreach { case (_, url) =>
          if (handler.isReachable(url)) throw new IOException(
            s"$url already exists and overwriting is disabled.\n\t" +
            "Publish a new version, or relax the setting as follows:\n\t" +
            "publish / publishConfiguration := publishConfiguration.value.withOverwrite(true)"
          )
        }
      }

      files.foreach { case (file, url) =>
        log.info(s"Uploading $url")
        handler.upload(file, url, null)
      }

      log.info(s"Published ${files.size} files to ${t.remoteBase}")
    }
  }
}
