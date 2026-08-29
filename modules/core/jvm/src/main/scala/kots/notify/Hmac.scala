package kots.notify

import java.security.MessageDigest
import javax.crypto.Mac
import javax.crypto.spec.SecretKeySpec

/** Keyed digests the provider callback signatures are made with, and a compare that takes the same time. */
object Hmac {

  def sha256(key: Array[Byte], data: Array[Byte]): Array[Byte] = mac("HmacSHA256", key, data)

  def sha1(key: Array[Byte], data: Array[Byte]): Array[Byte] = mac("HmacSHA1", key, data)

  def same(left: Array[Byte], right: Array[Byte]): Boolean = MessageDigest.isEqual(left, right)

  private def mac(algorithm: String, key: Array[Byte], data: Array[Byte]): Array[Byte] = {
    val instance = Mac.getInstance(algorithm)
    instance.init(new SecretKeySpec(key, algorithm))
    instance.doFinal(data)
  }
}
