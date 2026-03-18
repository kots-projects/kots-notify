package kots.notify.smtp

import cats.effect.IO
import cats.effect.Resource

import java.nio.charset.StandardCharsets
import java.nio.file.Files
import java.nio.file.Path
import java.nio.file.attribute.PosixFilePermissions
import java.security.KeyStore
import java.util.Base64
import javax.net.ssl.SSLContext
import javax.net.ssl.TrustManagerFactory

/** A self-signed certificate for the local host, written as PEM for a server and trusted by `context`. */
final class TestCertificate private (val dir: Path, store: KeyStore) {

  /** A context that trusts this certificate and nothing else. */
  def context: SSLContext = {
    val trust = TrustManagerFactory.getInstance(TrustManagerFactory.getDefaultAlgorithm)
    trust.init(store)
    val context = SSLContext.getInstance("TLS")
    context.init(null, trust.getTrustManagers, null)
    context
  }
}

object TestCertificate {

  private val Password = "changeit"

  /** A fresh certificate, its directory removed on release. */
  val resource: Resource[IO, TestCertificate] =
    Resource.make(IO.blocking(create()))(certificate => TestDirectory.remove(certificate.dir))

  private def create(): TestCertificate = {
    val dir = Files.createTempDirectory("smtp-tls", PosixFilePermissions.asFileAttribute(PosixFilePermissions.fromString("rwxr-xr-x")))
    val keystore = dir.resolve("server.p12")
    val keytool = Path.of(sys.props("java.home"), "bin", "keytool").toString
    val process = new ProcessBuilder(
      keytool, "-genkeypair", "-alias", "server", "-keyalg", "RSA", "-keysize", "2048", "-validity", "2",
      "-dname", "CN=localhost", "-ext", "SAN=dns:localhost,ip:127.0.0.1", "-storetype", "PKCS12",
      "-keystore", keystore.toString, "-storepass", Password, "-keypass", Password,
    ).redirectErrorStream(true).start()
    val output = new String(process.getInputStream.readAllBytes(), StandardCharsets.UTF_8)
    if (process.waitFor() != 0) sys.error(s"keytool failed: $output")
    val store = KeyStore.getInstance("PKCS12")
    val in = Files.newInputStream(keystore)
    try store.load(in, Password.toCharArray)
    finally in.close()
    pem(dir.resolve("cert.pem"), "CERTIFICATE", store.getCertificate("server").getEncoded)
    pem(dir.resolve("key.pem"), "PRIVATE KEY", store.getKey("server", Password.toCharArray).getEncoded)
    val trusted = KeyStore.getInstance("PKCS12")
    trusted.load(null, null)
    trusted.setCertificateEntry("server", store.getCertificate("server"))
    new TestCertificate(dir, trusted)
  }

  private def pem(path: Path, kind: String, der: Array[Byte]): Unit = {
    val body = Base64.getMimeEncoder(64, "\n".getBytes(StandardCharsets.US_ASCII)).encodeToString(der)
    Files.write(path, s"-----BEGIN $kind-----\n$body\n-----END $kind-----\n".getBytes(StandardCharsets.US_ASCII))
    Files.setPosixFilePermissions(path, PosixFilePermissions.fromString("rw-r--r--"))
    ()
  }
}
