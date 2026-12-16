package com.github.luben.zstd

import org.scalatest.flatspec.AnyFlatSpec

import java.io._
import java.nio._
import scala.io._
import scala.util.Using

class ZstdDictSpec extends AnyFlatSpec {

  def source = Source.fromFile("src/test/resources/xml")(Codec.ISO8859).map{_.toByte}

  def train(legacy: Boolean, sampleSize: Int): Array[Byte] = {
    val src = source.sliding(1024, 1024).take(sampleSize).map(_.toArray)
    val trainer = new ZstdDictTrainer(1024 * sampleSize, 32 * sampleSize)
    for (sample <- src) {
      trainer.addSample(sample)
    }
    val dict = trainer.trainSamples(legacy)
    assert(Zstd.getDictIdFromDict(dict) != 0)
    dict
  }

  def wrapInDirectByteBuffer(array: Array[Byte]): ByteBuffer = {
    //use a slightly oversized buffer and a nonzero offset to test we use the position/limit too
    val bb = ByteBuffer.allocateDirect(array.length + 13);
    bb.limit(bb.capacity())
    bb.position(7)
    bb.limit(bb.position() + array.length)
    bb.put(array)
    bb.flip()
    bb
  }

  "Zstd" should "report error when failing to make a dict" in {
    val src = source.sliding(28, 28).take(4).map(_.toArray)
    val trainer = new ZstdDictTrainer(1024 * 1024, 32 * 1024)
    for (sample <- src) {
      trainer.addSample(sample)
    }
    intercept[com.github.luben.zstd.ZstdException] {
      trainer.trainSamples(false)
    }
  }

  val input = source.toArray
  val legacyS = List(true, false)
  val levels = List(1)
  for {
       legacy <- legacyS
       dict = train(legacy, 1024)
       dict2 = train(legacy, 512)
       dictInDirectByteBuffer = wrapInDirectByteBuffer(dict)
       level <- levels
  } {

    "Zstd" should s"round-trip compression/decompression with dict at level $level with legacy $legacy" in {
      val compressed = Zstd.compressUsingDict(input, dict, level)
      val decompressed = Zstd.decompress(compressed, dict, input.length)
      assert(Zstd.getDictIdFromFrame(compressed) == Zstd.getDictIdFromDict(dict))
      assert(input.toSeq == decompressed.toSeq)
    }

    it should s"round-trip compression/decompression ByteBuffers with dict at level $level with legacy $legacy" in {
      val size = input.length
      val inBuf = ByteBuffer.allocateDirect(size)
      inBuf.put(input)
      inBuf.flip()
      val compressed = ByteBuffer.allocateDirect(Zstd.compressBound(size).toInt);
      Zstd.compress(compressed, inBuf, dict, level)
      compressed.flip()
      val decompressed = ByteBuffer.allocateDirect(size)
      Zstd.decompress(decompressed, compressed, dict)
      decompressed.flip()
      val out = new Array[Byte](decompressed.remaining)
      decompressed.get(out)
      assert(input.toSeq == out.toSeq)
    }

    it should s"round-trip compression/decompression with fast dict at level $level with legacy $legacy" in {
      val size = input.length
      val cdict = new ZstdDictCompress(dict, level)
      val compressed = Zstd.compress(input, cdict)
      cdict.close
      val ddict = new ZstdDictDecompress(dict)
      val decompressed = Zstd.decompress(compressed, ddict, size)
      ddict.close
      assert(Zstd.getDictIdFromFrame(compressed) == Zstd.getDictIdFromDict(dict))
      assert(input.toSeq == decompressed.toSeq)
    }

    it should s"round-trip compression/decompression in place with fast dict at level $level with legacy $legacy" in {
      val size = input.length
      val cdict = new ZstdDictCompress(dict, level)
      val compressed = new Array[Byte](size)
      val compressed_size = Zstd.compress(compressed, input, cdict)
      cdict.close
      val ddict = new ZstdDictDecompress(dict)
      val decompressed = new Array[Byte](size)
      Zstd.decompressFastDict(decompressed, 0, compressed, 0, compressed_size.toInt, ddict)
      ddict.close
      assert(Zstd.getDictIdFromFrame(compressed) == Zstd.getDictIdFromDict(dict))
      assert(input.toSeq == decompressed.toSeq)
    }

    it should s"round-trip compression/decompression ByteBuffers with fast dict at level $level with byReference $legacy" in {
      val byReference = legacy // Reuse the variance flag here.
      val size = input.length
      val inBuf = ByteBuffer.allocateDirect(size)
      inBuf.put(input)
      inBuf.flip()
      val cdict = new ZstdDictCompress(dictInDirectByteBuffer, level, byReference)
      val compressed = ByteBuffer.allocateDirect(Zstd.compressBound(size).toInt);
      Zstd.compress(compressed, inBuf, cdict)
      compressed.flip()
      cdict.close
      val ddict = new ZstdDictDecompress(dictInDirectByteBuffer, byReference)
      val decompressed = ByteBuffer.allocateDirect(size)
      Zstd.decompress(decompressed, compressed, ddict)
      decompressed.flip()
      ddict.close
      val out = new Array[Byte](decompressed.remaining)
      decompressed.get(out)
      assert(Zstd.getDictIdFromFrameBuffer(compressed) == Zstd.getDictIdFromDictDirect(dictInDirectByteBuffer))
      assert(input.toSeq == out.toSeq)
    }

    it should s"round-trip compression/decompression with byte[]/fast dict at level $level with legacy $legacy" in {
      val size = input.length
      val compressed = Zstd.compressUsingDict(input, dict, level)
      val ddict = new ZstdDictDecompress(dict)
      val decompressed = Zstd.decompress(compressed, ddict, size)
      ddict.close
      assert(Zstd.getDictIdFromFrame(compressed) == Zstd.getDictIdFromDict(dict))
      assert(input.toSeq == decompressed.toSeq)
    }

    it should s"round-trip compression/decompression with fast/byte[] dict at level $level with legacy $legacy" in {
      val size = input.length
      val cdict = new ZstdDictCompress(dict, 0, dict.size, level)
      val compressed = Zstd.compress(input, cdict)
      cdict.close
      val decompressed = Zstd.decompress(compressed, dict, size)
      assert(Zstd.getDictIdFromFrame(compressed) == Zstd.getDictIdFromDict(dict))
      assert(input.toSeq == decompressed.toSeq)
    }

    it should s"compress with a byte[] and decompress with a ByteBuffer using byte[] dict $level with legacy $legacy" in {
      val size = input.length
      val compressed = Zstd.compressUsingDict(input, dict, level)
      val compressedBuffer = ByteBuffer.allocateDirect(compressed.size)
      compressedBuffer.put(compressed)
      compressedBuffer.limit(compressedBuffer.position())
      compressedBuffer.flip()

      val decompressedBuffer = Zstd.decompress(compressedBuffer, dict, size)
      val decompressed = new Array[Byte](size)
      decompressedBuffer.get(decompressed)
      assert(Zstd.getDictIdFromFrameBuffer(compressedBuffer) == Zstd.getDictIdFromDict(dict))
      assert(Zstd.getDictIdFromFrame(compressed) == Zstd.getDictIdFromDict(dict))
      assert(input.toSeq == decompressed.toSeq)
    }

    it should s"compress with a byte[] and decompress with a ByteBuffer using fast dict $level with legacy $legacy" in {
      val size = input.length
      val cdict = new ZstdDictCompress(dict, 0, dict.size, level)
      val compressed = Zstd.compress(input, cdict)
      val compressedBuffer = ByteBuffer.allocateDirect(compressed.size)
      compressedBuffer.put(compressed)
      compressedBuffer.flip()
      cdict.close

      val ddict = new ZstdDictDecompress(dict)
      val decompressedBuffer = Zstd.decompress(compressedBuffer, ddict, size)
      val decompressed = new Array[Byte](size)
      decompressedBuffer.get(decompressed)
      ddict.close
      assert(Zstd.getDictIdFromFrameBuffer(compressedBuffer) == Zstd.getDictIdFromDict(dict))
      assert(Zstd.getDictIdFromFrame(compressed) == Zstd.getDictIdFromDict(dict))
      assert(input.toSeq == decompressed.toSeq)
    }

    it should s"compress with a ByteBuffer and decompress with a byte[] using fast dict $level with legacy $legacy" in {
      val size = input.length
      val cdict = new ZstdDictCompress(dict, 0, dict.size, level)
      val inputBuffer = ByteBuffer.allocateDirect(size)
      inputBuffer.put(input)
      inputBuffer.flip()
      val compressedBuffer: ByteBuffer = Zstd.compress(inputBuffer, cdict)
      val compressed = new Array[Byte](compressedBuffer.limit() - compressedBuffer.position())
      compressedBuffer.get(compressed)
      cdict.close
      val ddict = new ZstdDictDecompress(dict)
      val decompressed = Zstd.decompress(compressed, ddict, size)
      ddict.close
      assert(Zstd.getDictIdFromFrameBuffer(compressedBuffer) == Zstd.getDictIdFromDict(dict))
      assert(Zstd.getDictIdFromFrame(compressed) == Zstd.getDictIdFromDict(dict))
      assert(input.toSeq == decompressed.toSeq)
    }

    it should s"compress with a ByteBuffer and decompress with a byte[] using byte[] dict $level with legacy $legacy" in {
      val size = input.length
      val cdict = new ZstdDictCompress(dict, 0, dict.size, level)
      val inputBuffer = ByteBuffer.allocateDirect(size)
      inputBuffer.put(input)
      inputBuffer.flip()
      val compressedBuffer: ByteBuffer = Zstd.compress(inputBuffer, dict, level)
      val compressed = new Array[Byte](compressedBuffer.limit() - compressedBuffer.position())
      compressedBuffer.get(compressed)
      cdict.close
      val decompressed = Zstd.decompress(compressed, dict, size)
      assert(Zstd.getDictIdFromFrameBuffer(compressedBuffer) == Zstd.getDictIdFromDict(dict))
      assert(Zstd.getDictIdFromFrame(compressed) == Zstd.getDictIdFromDict(dict))
      assert(input.toSeq == decompressed.toSeq)
    }

    it should s"round-trip streaming compression/decompression with byte[] dict with legacy $legacy " in {
      val size  = input.length
      val os    = new ByteArrayOutputStream(Zstd.compressBound(size.toLong).toInt)
      val zos   = new ZstdOutputStream(os, 1)
      zos.setDict(dict)
      val block = 128 * 1024
      var ptr   = 0
      while (ptr < size) {
        val chunk = if (size - ptr > block) block else size - ptr
        zos.write(input, ptr, chunk)
        ptr += chunk
      }
      zos.flush
      zos.close
      val compressed = os.toByteArray
      // now decompress
      val is    = new ByteArrayInputStream(compressed)
      val zis   = new ZstdInputStream(is)
      zis.setDict(dict)
      val output= Array.fill[Byte](size)(0)
      ptr       = 0

      while (ptr < size) {
        val chunk = if (size - ptr > block) block else size - ptr
        zis.read(output, ptr, chunk)
        ptr += chunk
      }
      zis.close
      assert(Zstd.getDictIdFromFrame(compressed) == Zstd.getDictIdFromDict(dict))
      assert(input.toSeq == output.toSeq)
    }

    it should s"round-trip streaming compression/decompression with fast dict with legacy $legacy " in {
      val size  = input.length
      val cdict = new ZstdDictCompress(dict, 0, dict.size, 1)
      val os    = new ByteArrayOutputStream(Zstd.compressBound(size.toLong).toInt)
      val zos   = new ZstdOutputStream(os, 1)
      zos.setDict(cdict)
      val block = 128 * 1024
      var ptr   = 0
      while (ptr < size) {
        val chunk = if (size - ptr > block) block else size - ptr
        zos.write(input, ptr, chunk)
        ptr += chunk
      }
      zos.close
      val compressed = os.toByteArray

      // now decompress
      val ddict = new ZstdDictDecompress(dict)
      val is    = new ByteArrayInputStream(compressed)
      val zis   = new ZstdInputStream(is)
      zis.setDict(ddict)
      val output= Array.fill[Byte](size)(0)
      ptr       = 0

      while (ptr < size) {
        val chunk = if (size - ptr > block) block else size - ptr
        zis.read(output, ptr, chunk)
        ptr += chunk
      }
      zis.close
      assert(Zstd.getDictIdFromFrame(compressed) == Zstd.getDictIdFromDict(dict))
      assert(input.toSeq == output.toSeq)
    }

    it should s"round-trip streaming compression/decompression with multiple fast dicts with legacy $legacy " in {
      // given: compress using first one dictionary, then another
      val cdict = new ZstdDictCompress(dict, 0, dict.length, 1)
      val cdict2 = new ZstdDictCompress(dict2, 0, dict2.length, 1)

      val compressedWithDict1 = compressWithDict(cdict)
      val compressedWithDict2 = compressWithDict(cdict2)

      // when: decompress with the both dictionaries configured and multiple dict references enabled
      val ddict = new ZstdDictDecompress(dict)
      val ddict2 = new ZstdDictDecompress(dict2)

      val dicts = ddict::ddict2::Nil
      val uncompressed1 = uncompressWithMultipleDicts(compressedWithDict1, dicts)
      val uncompressed2 = uncompressWithMultipleDicts(compressedWithDict2, dicts)

      // then: both compressed inputs decompressed successfully
      assert(uncompressed1.toSeq == input.toSeq)
      assert(Zstd.getDictIdFromFrame(compressedWithDict1) == Zstd.getDictIdFromDict(dict))

      assert(uncompressed2.toSeq == input.toSeq)
      assert(Zstd.getDictIdFromFrame(compressedWithDict2) == Zstd.getDictIdFromDict(dict2))
    }

    it should s"round-trip streaming compression/decompression with multiple fast dicts with legacy $legacy and disabled multiple dict references" in {
      // given: compress using first one dictionary, then another
      val cdict = new ZstdDictCompress(dict, 0, dict.length, 1)
      val cdict2 = new ZstdDictCompress(dict2, 0, dict2.length, 1)

      val compressedWithDict1 = compressWithDict(cdict)
      val compressedWithDict2 = compressWithDict(cdict2)

      // when: decompress with the both dictionaries configured and multiple dict references disabled
      //       -> should be used only the second one
      val ddict = new ZstdDictDecompress(dict)
      val ddict2 = new ZstdDictDecompress(dict2)

      val dicts = ddict :: ddict2 :: Nil
      val uncompressed2 = uncompressWithMultipleDicts(compressedWithDict2, dicts, multipleDdicts = false)

      // then: decompression of compressed with the first dict should fail with dictionary mismatch,
      //       the second one should be decompressed successfully
      val caughtException = intercept[ZstdIOException] {
        uncompressWithMultipleDicts(compressedWithDict1, dicts, multipleDdicts = false)
      }
      assert(caughtException.getMessage == "Dictionary mismatch")

      assert(uncompressed2.toSeq == input.toSeq)
      assert(Zstd.getDictIdFromFrame(compressedWithDict2) == Zstd.getDictIdFromDict(dict2))
    }

    def compressWithDict(cdict: ZstdDictCompress): Array[Byte] = {
      val os = new ByteArrayOutputStream(Zstd.compressBound(input.length.toLong).toInt)
      Using(new ZstdOutputStream(os, 1)) { zos =>
        zos.setDict(cdict)
        zos.write(input)
      }
      os.toByteArray
    }

    def uncompressWithMultipleDicts(
      compressed: Array[Byte],
      dicts: List[ZstdDictDecompress],
      multipleDdicts: Boolean = true
    ): Array[Byte] = {
      Using.resources(
        new ZstdInputStream(new ByteArrayInputStream(compressed))
          .setRefMultipleDDicts(multipleDdicts),
        new ByteArrayOutputStream()
      ) { (zis, os) =>
        dicts.foreach(zis.setDict)

        zis.transferTo(os)
        os.toByteArray
      }
    }

    it should s"round-trip streaming ByteBuffer compression/decompression with byte[] dict with legacy $legacy" in {
      val size  = input.length
      val os    = ByteBuffer.allocateDirect(Zstd.compressBound(size.toLong).toInt)
      // compress
      val ib    = ByteBuffer.allocateDirect(size)
      ib.put(input)
      ib.flip

      val osw = new ZstdDirectBufferCompressingStream(os, 1)
      osw.setDict(dict)
      osw.compress(ib)
      osw.flush
      osw.close
      os.flip

      assert(Zstd.getDictIdFromFrameBuffer(os) == Zstd.getDictIdFromDict(dict))

      // now decompress
      val zis   = new ZstdDirectBufferDecompressingStream(os)
      zis.setDict(dict)
      val output= Array.fill[Byte](size)(0)
      val block = ByteBuffer.allocateDirect(128 * 1024)
      var offset = 0
      while (zis.hasRemaining) {
        block.clear()
        val read = zis.read(block)
        block.flip()
        block.get(output, offset, read)
        offset += read
      }
      zis.close
      assert(input.toSeq == output.toSeq)
    }

    it should s"round-trip streaming ByteBuffer compression/decompression with fast dict with legacy $legacy" in {
      val cdict = new ZstdDictCompress(dict, 0, dict.size, 1)
      val size  = input.length
      val os    = ByteBuffer.allocateDirect(Zstd.compressBound(size.toLong).toInt)

      // compress
      val ib    = ByteBuffer.allocateDirect(size)
      ib.put(input)
      ib.flip

      val osw = new ZstdDirectBufferCompressingStream(os, 1)
      osw.setDict(cdict)
      osw.compress(ib)
      osw.close
      os.flip

      assert(Zstd.getDictIdFromFrameBuffer(os) == Zstd.getDictIdFromDict(dict))

      // now decompress
      val zis   = new ZstdDirectBufferDecompressingStream(os)
      val ddict = new ZstdDictDecompress(dict)
      zis.setDict(ddict)
      val output= Array.fill[Byte](size)(0)
      val block = ByteBuffer.allocateDirect(128 * 1024)
      var offset = 0
      while (zis.hasRemaining) {
        block.clear()
        val read = zis.read(block)
        block.flip()
        block.get(output, offset, read)
        offset += read
      }
      zis.close
      assert(input.toSeq == output.toSeq)
    }

    def readFully(zis: InputStream, size: Int): Array[Byte] = {
      val output = Array.fill[Byte](size)(0)
      var ptr = 0
      while (ptr < size) {
        val read = zis.read(output, ptr, size - ptr)
        assert(read > 0)
        ptr += read
      }
      output
    }

    it should s"not free a fast dict while ZstdInputStream uses it with legacy $legacy" in {
      val compressed = Zstd.compressUsingDict(input, dict, 1)
      val ddict = new ZstdDictDecompress(dict)
      val zis = new ZstdInputStreamNoFinalizer(new ByteArrayInputStream(compressed))
      zis.setDict(ddict)
      // the stream references the native dictionary, closing it would leave a dangling pointer
      val e = intercept[IllegalStateException] {
        ddict.close()
      }
      assert(e.getMessage == "Attempt to close while in use")
      val output = readFully(zis, input.length)
      zis.close()
      assert(input.toSeq == output.toSeq)
      // closing the stream releases the dictionary
      ddict.close()
    }

    it should s"release the previous fast dict and failed fast dicts in ZstdInputStream with legacy $legacy" in {
      val compressed = Zstd.compressUsingDict(input, dict, 1)
      val ddict = new ZstdDictDecompress(dict)
      val ddict2 = new ZstdDictDecompress(dict2)
      val zis = new ZstdInputStreamNoFinalizer(new ByteArrayInputStream(compressed))
      zis.setDict(ddict2)
      zis.setDict(ddict)
      // the replaced dictionary is not in use anymore
      ddict2.close()
      intercept[IllegalStateException] {
        ddict.close()
      }
      // advance into the frame, so loading a dictionary now fails
      val head = readFully(zis, 16)
      val ddict3 = new ZstdDictDecompress(dict2)
      intercept[ZstdIOException] {
        zis.setDict(ddict3)
      }
      // a dictionary that failed to load is not retained
      ddict3.close()
      val rest = readFully(zis, input.length - 16)
      zis.close()
      assert(input.toSeq == (head ++ rest).toSeq)
      ddict.close()
    }

    it should s"not free a fast dict while ZstdOutputStream uses it with legacy $legacy" in {
      val cdict = new ZstdDictCompress(dict, 0, dict.length, 1)
      val cdict2 = new ZstdDictCompress(dict2, 0, dict2.length, 1)
      val os = new ByteArrayOutputStream(Zstd.compressBound(input.length.toLong).toInt)
      val zos = new ZstdOutputStreamNoFinalizer(os, 1)
      zos.setDict(cdict2)
      zos.setDict(cdict)
      // the replaced dictionary is not in use anymore
      cdict2.close()
      // the stream references the native dictionary, closing it would leave a dangling pointer
      val e = intercept[IllegalStateException] {
        cdict.close()
      }
      assert(e.getMessage == "Attempt to close while in use")
      zos.write(input)
      zos.close()
      // closing the stream releases the dictionary
      cdict.close()
      val compressed = os.toByteArray
      assert(Zstd.getDictIdFromFrame(compressed) == Zstd.getDictIdFromDict(dict))
      assert(input.toSeq == Zstd.decompress(compressed, dict, input.length).toSeq)
    }

    it should s"not free a fast dict while ZstdBufferDecompressingStream uses it with legacy $legacy" in {
      val compressed = Zstd.compressUsingDict(input, dict, 1)
      val ddict = new ZstdDictDecompress(dict)
      val ddict2 = new ZstdDictDecompress(dict2)
      val zis = new ZstdBufferDecompressingStreamNoFinalizer(ByteBuffer.wrap(compressed))
      zis.setDict(ddict2)
      zis.setDict(ddict)
      // the replaced dictionary is not in use anymore
      ddict2.close()
      // the stream references the native dictionary, closing it would leave a dangling pointer
      val e = intercept[IllegalStateException] {
        ddict.close()
      }
      assert(e.getMessage == "Attempt to close while in use")
      val output = ByteBuffer.allocate(input.length)
      val block = ByteBuffer.allocate(128 * 1024)
      while (zis.hasRemaining) {
        block.clear()
        zis.read(block)
        block.flip()
        output.put(block)
      }
      zis.close()
      assert(!zis.hasRemaining)
      assert(input.toSeq == output.array.toSeq)
      // closing the stream releases the dictionary
      ddict.close()
    }

    it should s"not free a fast dict while ZstdCompressCtx uses it with legacy $legacy" in {
      val cdict = new ZstdDictCompress(dict, 0, dict.length, 1)
      val cdict2 = new ZstdDictCompress(dict2, 0, dict2.length, 1)
      val cctx = new ZstdCompressCtx()
      cctx.loadDict(cdict2)
      cctx.loadDict(cdict)
      // the replaced dictionary is not in use anymore
      cdict2.close()
      // the context references the native dictionary, closing it would leave a dangling pointer
      val e = intercept[IllegalStateException] {
        cdict.close()
      }
      assert(e.getMessage == "Attempt to close while in use")
      val compressed = cctx.compress(input)
      cctx.close()
      // closing the context releases the dictionary
      cdict.close()
      assert(Zstd.getDictIdFromFrame(compressed) == Zstd.getDictIdFromDict(dict))
      assert(input.toSeq == Zstd.decompress(compressed, dict, input.length).toSeq)
    }

    it should s"release the fast dict of a ZstdCompressCtx on byte[] dict load, failed load and reset with legacy $legacy" in {
      val cdict = new ZstdDictCompress(dict, 0, dict.length, 1)
      val cdict2 = new ZstdDictCompress(dict2, 0, dict2.length, 1)
      val cctx = new ZstdCompressCtx()
      cctx.loadDict(cdict2)
      // loading a byte[] dictionary replaces the fast dict, which is not in use anymore
      cctx.loadDict(dict2)
      cdict2.close()
      cctx.loadDict(cdict)
      // start a frame, so loading a dictionary now fails
      val src = ByteBuffer.allocateDirect(input.length)
      src.put(input)
      src.flip()
      val dst = ByteBuffer.allocateDirect(Zstd.compressBound(input.length.toLong).toInt)
      cctx.compressDirectByteBufferStream(dst, src, EndDirective.CONTINUE)
      val cdict3 = new ZstdDictCompress(dict2, 0, dict2.length, 1)
      intercept[ZstdException] {
        cctx.loadDict(cdict3)
      }
      // a dictionary that failed to load is not retained
      cdict3.close()
      // the loaded dictionary is still in use
      intercept[IllegalStateException] {
        cdict.close()
      }
      while (!cctx.compressDirectByteBufferStream(dst, src, EndDirective.END)) {}
      dst.flip()
      val compressed = new Array[Byte](dst.remaining)
      dst.get(compressed)
      assert(Zstd.getDictIdFromFrame(compressed) == Zstd.getDictIdFromDict(dict))
      assert(input.toSeq == Zstd.decompress(compressed, dict, input.length).toSeq)
      // reset removes the dictionary from the context and releases it
      cctx.reset()
      cdict.close()
      val plain = cctx.compress(input)
      cctx.close()
      assert(Zstd.getDictIdFromFrame(plain) == 0)
      assert(input.toSeq == Zstd.decompress(plain, input.length).toSeq)
    }

    it should s"not free a fast dict while ZstdDecompressCtx uses it with legacy $legacy" in {
      val compressed = Zstd.compressUsingDict(input, dict, 1)
      val ddict = new ZstdDictDecompress(dict)
      val ddict2 = new ZstdDictDecompress(dict2)
      val dctx = new ZstdDecompressCtx()
      dctx.loadDict(ddict2)
      dctx.loadDict(ddict)
      // the replaced dictionary is not in use anymore
      ddict2.close()
      // the context references the native dictionary, closing it would leave a dangling pointer
      val e = intercept[IllegalStateException] {
        ddict.close()
      }
      assert(e.getMessage == "Attempt to close while in use")
      val decompressed = dctx.decompress(compressed, input.length)
      dctx.close()
      // closing the context releases the dictionary
      ddict.close()
      assert(input.toSeq == decompressed.toSeq)
    }

    it should s"release the fast dict of a ZstdDecompressCtx on byte[] dict load and reset with legacy $legacy" in {
      val compressed = Zstd.compressUsingDict(input, dict, 1)
      val ddict = new ZstdDictDecompress(dict)
      val ddict2 = new ZstdDictDecompress(dict2)
      val dctx = new ZstdDecompressCtx()
      dctx.loadDict(ddict2)
      // loading a byte[] dictionary replaces the fast dict, which is not in use anymore
      dctx.loadDict(dict)
      ddict2.close()
      assert(input.toSeq == dctx.decompress(compressed, input.length).toSeq)
      dctx.loadDict(ddict)
      intercept[IllegalStateException] {
        ddict.close()
      }
      // reset removes the dictionary from the context and releases it
      dctx.reset()
      ddict.close()
      intercept[ZstdException] {
        dctx.decompress(compressed, input.length)
      }
      dctx.close()
    }

    it should s"not free a fast dict while ZstdDirectBufferCompressingStream uses it with legacy $legacy" in {
      val cdict = new ZstdDictCompress(dict, 0, dict.length, 1)
      val cdict2 = new ZstdDictCompress(dict2, 0, dict2.length, 1)
      val os = ByteBuffer.allocateDirect(Zstd.compressBound(input.length.toLong).toInt)
      val ib = ByteBuffer.allocateDirect(input.length)
      ib.put(input)
      ib.flip()
      val osw = new ZstdDirectBufferCompressingStreamNoFinalizer(os, 1)
      osw.setDict(cdict2)
      osw.setDict(cdict)
      // the replaced dictionary is not in use anymore
      cdict2.close()
      val e = intercept[IllegalStateException] {
        cdict.close()
      }
      assert(e.getMessage == "Attempt to close while in use")
      osw.compress(ib)
      // the initialized native stream references the dictionary, closing it would leave a dangling pointer
      val e2 = intercept[IllegalStateException] {
        cdict.close()
      }
      assert(e2.getMessage == "Attempt to close while in use")
      osw.close()
      // closing the stream releases the dictionary
      cdict.close()
      os.flip()
      val compressed = new Array[Byte](os.remaining)
      os.get(compressed)
      assert(Zstd.getDictIdFromFrame(compressed) == Zstd.getDictIdFromDict(dict))
      assert(input.toSeq == Zstd.decompress(compressed, dict, input.length).toSeq)
    }

    it should s"release the fast dict of an unused or byte[] dict ZstdDirectBufferCompressingStream with legacy $legacy" in {
      val cdict = new ZstdDictCompress(dict2, 0, dict2.length, 1)
      // closing a stream that was never used releases the dictionary
      val unused = new ZstdDirectBufferCompressingStreamNoFinalizer(ByteBuffer.allocateDirect(16), 1)
      unused.setDict(cdict)
      unused.close()
      cdict.close()
      // a byte[] dictionary replaces the fast dict, which is not in use anymore
      val cdict2 = new ZstdDictCompress(dict2, 0, dict2.length, 1)
      val os = ByteBuffer.allocateDirect(Zstd.compressBound(input.length.toLong).toInt)
      val ib = ByteBuffer.allocateDirect(input.length)
      ib.put(input)
      ib.flip()
      val osw = new ZstdDirectBufferCompressingStreamNoFinalizer(os, 1)
      osw.setDict(cdict2)
      osw.setDict(dict)
      cdict2.close()
      osw.compress(ib)
      osw.close()
      os.flip()
      val compressed = new Array[Byte](os.remaining)
      os.get(compressed)
      assert(Zstd.getDictIdFromFrame(compressed) == Zstd.getDictIdFromDict(dict))
      assert(input.toSeq == Zstd.decompress(compressed, dict, input.length).toSeq)
    }

    it should s"not keep a context in use after loading a closed fast dict with legacy $legacy" in {
      val cdict = new ZstdDictCompress(dict, 0, dict.length, 1)
      cdict.close()
      val cctx = new ZstdCompressCtx()
      intercept[IllegalStateException] {
        cctx.loadDict(cdict)
      }
      // the context is not left in use and can be closed
      cctx.close()
      val ddict = new ZstdDictDecompress(dict)
      ddict.close()
      val dctx = new ZstdDecompressCtx()
      intercept[IllegalStateException] {
        dctx.loadDict(ddict)
      }
      dctx.close()
    }
  }

  val boundsDict = input.slice(0, 16 * 1024)
  val invalidDictRanges = List(
    (boundsDict.length - 10, boundsDict.length),   // reads past the end of the array
    (-1, boundsDict.length),                       // negative offset reads before the array
    (-1024, 16),                                   // negative offset with a small length
    (0, -1),                                       // negative length
    (0, boundsDict.length + 1),                    // length larger than the array
    (1, Int.MaxValue),                             // overflowing offset + length
    (boundsDict.length + 1, 0),                    // offset past the end of the array
    (Int.MaxValue, 1)                              // overflowing offset
  )

  for ((offset, length) <- invalidDictRanges) {
    "ZstdDictCompress" should s"reject out of bounds dictionary range offset=$offset length=$length" in {
      intercept[IllegalArgumentException] {
        new ZstdDictCompress(boundsDict, offset, length, 1)
      }
    }

    "ZstdDictDecompress" should s"reject out of bounds dictionary range offset=$offset length=$length" in {
      intercept[IllegalArgumentException] {
        new ZstdDictDecompress(boundsDict, offset, length)
      }
    }
  }

  "ZstdDict" should "round-trip with a dictionary at an offset filling the rest of the buffer" in {
    val prefix = 7
    val buffer = Array.fill[Byte](prefix)(0) ++ boundsDict
    val cdict = new ZstdDictCompress(buffer, prefix, buffer.length - prefix, 1)
    val compressed = Zstd.compress(input, cdict)
    cdict.close
    val ddict = new ZstdDictDecompress(buffer, prefix, buffer.length - prefix)
    val decompressed = Zstd.decompress(compressed, ddict, input.length)
    ddict.close
    assert(input.toSeq == decompressed.toSeq)
  }

  "ZstdInputStreamNoFinalizer" should "refuse to configure a closed stream" in {
    val dict  = train(false, 512)
    val ddict = new ZstdDictDecompress(dict)
    val zis   = new ZstdInputStreamNoFinalizer(new ByteArrayInputStream(Array[Byte]()))
    zis.setDict(ddict)
    zis.close
    // the native stream has been freed, none of these may reach it
    val setters: List[(String, () => Any)] = List(
      "setDict(byte[])"             -> (() => zis.setDict(dict)),
      "setDict(ZstdDictDecompress)" -> (() => zis.setDict(ddict)),
      "setLongMax"                  -> (() => zis.setLongMax(20)),
      "setRefMultipleDDicts"        -> (() => zis.setRefMultipleDDicts(true))
    )
    for ((name, setter) <- setters) {
      val e = intercept[IOException] {
        setter()
      }
      assert(e.getMessage == "Stream closed", s"$name on a closed stream")
    }
    // closing the stream released the dict and the refused setDict did not acquire it again
    ddict.close
  }

  "ZstdOutputStreamNoFinalizer" should "refuse to configure a closed stream" in {
    val dict  = train(false, 512)
    val cdict = new ZstdDictCompress(dict, 1)
    val zos   = new ZstdOutputStreamNoFinalizer(new ByteArrayOutputStream(), 1)
    zos.setCloseFrameOnFlush(true)
    zos.setDict(cdict)
    zos.write(input, 0, 1024)
    // flushing closes the frame, so after close() only the closed-stream check
    // stands between the setters and the freed native stream
    zos.flush
    zos.close
    val setters: List[(String, () => Any)] = List(
      "setChecksum"               -> (() => zos.setChecksum(true)),
      "setLevel"                  -> (() => zos.setLevel(3)),
      "setLong"                   -> (() => zos.setLong(20)),
      "setWorkers"                -> (() => zos.setWorkers(0)),
      "setOverlapLog"             -> (() => zos.setOverlapLog(0)),
      "setJobSize"                -> (() => zos.setJobSize(0)),
      "setTargetLength"           -> (() => zos.setTargetLength(0)),
      "setMinMatch"               -> (() => zos.setMinMatch(4)),
      "setSearchLog"              -> (() => zos.setSearchLog(1)),
      "setChainLog"               -> (() => zos.setChainLog(10)),
      "setHashLog"                -> (() => zos.setHashLog(10)),
      "setWindowLog"              -> (() => zos.setWindowLog(20)),
      "setStrategy"               -> (() => zos.setStrategy(1)),
      "setDict(byte[])"           -> (() => zos.setDict(dict)),
      "setDict(ZstdDictCompress)" -> (() => zos.setDict(cdict))
    )
    for ((name, setter) <- setters) {
      val e = intercept[IOException] {
        setter()
      }
      assert(e.getMessage == "StreamClosed", s"$name on a closed stream")
    }
    // closing the stream released the dict and the refused setDict did not acquire it again
    cdict.close
  }

  def refuseToConfigureClosedBufferStream(zis: BaseZstdBufferDecompressingStreamNoFinalizer): Unit = {
    val dict  = train(false, 512)
    val ddict = new ZstdDictDecompress(dict)
    zis.setDict(ddict)
    zis.close
    // a closed stream has nothing left to read
    assert(!zis.hasRemaining)
    // the native stream has been freed, none of these may reach it
    val setters: List[(String, () => Any)] = List(
      "setDict(byte[])"             -> (() => zis.setDict(dict)),
      "setDict(ZstdDictDecompress)" -> (() => zis.setDict(ddict)),
      "setLongMax"                  -> (() => zis.setLongMax(20))
    )
    for ((name, setter) <- setters) {
      val e = intercept[IOException] {
        setter()
      }
      assert(e.getMessage == "Stream closed", s"$name on a closed stream")
    }
    // closing the stream released the dict and the refused setDict did not acquire it again
    ddict.close
  }

  "ZstdDirectBufferDecompressingStreamNoFinalizer" should "refuse to configure a closed stream" in {
    refuseToConfigureClosedBufferStream(new ZstdDirectBufferDecompressingStreamNoFinalizer(ByteBuffer.allocateDirect(0)))
  }

  "ZstdBufferDecompressingStreamNoFinalizer" should "refuse to configure a closed stream" in {
    refuseToConfigureClosedBufferStream(new ZstdBufferDecompressingStreamNoFinalizer(ByteBuffer.allocate(0)))
  }

  // Starts `call` on another thread and checks that it waits for the
  // stream operation the current thread is in the middle of.
  class BlockedCall(call: () => Any) {
    @volatile var failure: Throwable = null
    val thread = new Thread(new Runnable {
      override def run(): Unit = {
        try {
          call()
        } catch {
          case e: Throwable => failure = e
        }
      }
    })
    thread.start()
    val deadline = System.nanoTime() + 10L * 1000 * 1000 * 1000
    while (thread.getState != Thread.State.BLOCKED && thread.getState != Thread.State.TERMINATED && System.nanoTime() < deadline) {
      Thread.sleep(1)
    }
    assert(thread.getState == Thread.State.BLOCKED)

    def join(): Unit = {
      thread.join(10000)
      assert(!thread.isAlive)
      if (failure != null) throw failure
    }
  }

  def raceDuringRefill(direct: Boolean, closing: Boolean, call: BaseZstdBufferDecompressingStreamNoFinalizer => Any): Unit = {
    val data       = input.slice(0, 64 * 1024)
    val compressed = Zstd.compress(data)
    val source     = if (direct) ByteBuffer.allocateDirect(compressed.length) else ByteBuffer.allocate(compressed.length)
    source.put(compressed)
    source.flip()
    var raced = false
    var blocked: BlockedCall = null
    val zis: BaseZstdBufferDecompressingStreamNoFinalizer = if (direct) {
      new ZstdDirectBufferDecompressingStreamNoFinalizer(source) {
        override protected def refill(toRefill: ByteBuffer): ByteBuffer = {
          if (!raced) {
            raced = true
            blocked = new BlockedCall(() => call(this))
          }
          toRefill
        }
      }
    } else {
      new ZstdBufferDecompressingStreamNoFinalizer(source) {
        override protected def refill(toRefill: ByteBuffer): ByteBuffer = {
          if (!raced) {
            raced = true
            blocked = new BlockedCall(() => call(this))
          }
          toRefill
        }
      }
    }
    val target = if (direct) ByteBuffer.allocateDirect(data.length) else ByteBuffer.allocate(data.length)
    while (!raced && zis.hasRemaining) {
      zis.read(target)
    }
    assert(blocked != null)
    blocked.join()
    if (closing) {
      assert(!zis.hasRemaining)
      intercept[IOException] {
        zis.read(target)
      }
    } else {
      while (zis.hasRemaining) {
        zis.read(target)
      }
      zis.close
    }
    target.flip()
    val output = new Array[Byte](target.remaining)
    target.get(output)
    assert(data.toSeq == output.toSeq)
  }

  for (direct <- List(true, false)) {
    val kind = if (direct) "ZstdDirectBufferDecompressingStreamNoFinalizer" else "ZstdBufferDecompressingStreamNoFinalizer"

    kind should "not close the stream while a read is in progress" in {
      raceDuringRefill(direct, true, zis => zis.close)
    }

    kind should "not change the long window while a read is in progress" in {
      raceDuringRefill(direct, false, zis => zis.setLongMax(20))
    }

    kind should "not load a byte[] dictionary while a read is in progress" in {
      val dict = train(false, 512)
      raceDuringRefill(direct, false, zis => zis.setDict(dict))
    }

    kind should "not load a ZstdDictDecompress while a read is in progress" in {
      val ddict = new ZstdDictDecompress(train(false, 512))
      raceDuringRefill(direct, false, zis => zis.setDict(ddict))
      ddict.close
    }
  }

  def raceDuringFlushBuffer(duringFlush: Boolean): Unit = {
    val data   = input.slice(0, 1024 * 1024)
    val source = ByteBuffer.allocateDirect(data.length)
    source.put(data)
    source.flip()
    val sink = ByteBuffer.allocateDirect(Zstd.compressBound(data.length).toInt)
    var armed = !duringFlush
    var raced = false
    var blocked: BlockedCall = null
    val zos = new ZstdDirectBufferCompressingStreamNoFinalizer(ByteBuffer.allocateDirect(16), 1) {
      override protected def flushBuffer(toFlush: ByteBuffer): ByteBuffer = {
        if (armed && !raced) {
          raced = true
          blocked = new BlockedCall(() => this.close())
        }
        toFlush.flip()
        sink.put(toFlush)
        toFlush.clear()
        toFlush
      }
    }
    zos.compress(source)
    if (duringFlush) {
      armed = true
      zos.flush()
    }
    assert(blocked != null)
    blocked.join()
    intercept[IOException] {
      zos.flush()
    }
    sink.flip()
    val compressed = new Array[Byte](sink.remaining)
    sink.get(compressed)
    assert(data.toSeq == Zstd.decompress(compressed, data.length).toSeq)
  }

  "ZstdDirectBufferCompressingStreamNoFinalizer" should "not close the stream while compressing" in {
    raceDuringFlushBuffer(false)
  }

  it should "not close the stream while flushing" in {
    raceDuringFlushBuffer(true)
  }

  // Calls setDict from another thread while the stream is compressing (or closing)
  // and checks that it waits for the stream operation instead of racing with it.
  def raceSetDictDuringFlushBuffer(closing: Boolean, call: ZstdDirectBufferCompressingStreamNoFinalizer => Any): Unit = {
    val data   = input.slice(0, 1024 * 1024)
    val source = ByteBuffer.allocateDirect(data.length)
    source.put(data)
    source.flip()
    val sink = ByteBuffer.allocateDirect(Zstd.compressBound(data.length).toInt)
    var armed = !closing
    var raced = false
    var blocked: BlockedCall = null
    val zos = new ZstdDirectBufferCompressingStreamNoFinalizer(ByteBuffer.allocateDirect(16), 1) {
      override protected def flushBuffer(toFlush: ByteBuffer): ByteBuffer = {
        if (armed && !raced) {
          raced = true
          blocked = new BlockedCall(() => call(this))
        }
        toFlush.flip()
        sink.put(toFlush)
        toFlush.clear()
        toFlush
      }
    }
    zos.compress(source)
    if (closing) {
      armed = true
      zos.close()
      assert(blocked != null)
      // the dictionary is only set once the stream has been closed
      blocked.join()
    } else {
      assert(blocked != null)
      // the dictionary is only set once the compression is done, by then the stream is initialized
      val e = intercept[IllegalStateException] {
        blocked.join()
      }
      assert(e.getMessage == "Change of parameter on initialized stream")
      zos.close()
    }
    sink.flip()
    val compressed = new Array[Byte](sink.remaining)
    sink.get(compressed)
    // the frame was not compressed with the dictionary
    assert(Zstd.getDictIdFromFrame(compressed) == 0)
    assert(data.toSeq == Zstd.decompress(compressed, data.length).toSeq)
  }

  it should "not load a byte[] dictionary while compressing" in {
    val dict = train(false, 512)
    raceSetDictDuringFlushBuffer(false, zos => zos.setDict(dict))
  }

  it should "not load a ZstdDictCompress while compressing" in {
    val cdict = new ZstdDictCompress(train(false, 512), 1)
    raceSetDictDuringFlushBuffer(false, zos => zos.setDict(cdict))
    // the refused dictionary was not retained by the stream
    cdict.close
  }

  it should "not load a dictionary while closing" in {
    val dict = train(false, 512)
    raceSetDictDuringFlushBuffer(true, zos => zos.setDict(dict))
  }

  val trainSampleSize = 1024
  val trainSamplesCount = 512

  def directTrainingSamples(): ByteBuffer = {
    val samples = ByteBuffer.allocateDirect(trainSampleSize * trainSamplesCount)
    samples.put(input, 0, samples.capacity)
    samples.flip()
    samples
  }

  for (legacy <- legacyS) {
    "Zstd" should s"train a dict from sample sizes filling the direct samples buffer with legacy $legacy" in {
      val samples = directTrainingSamples()
      val sizes = Array.fill(trainSamplesCount)(trainSampleSize)
      val dictBuffer = ByteBuffer.allocateDirect(32 * trainSamplesCount)
      val result = Zstd.trainFromBufferDirect(samples, sizes, dictBuffer, legacy)
      assert(!Zstd.isError(result))
      assert(result > 0)
    }

    it should s"reject sample sizes reading past the direct samples buffer with legacy $legacy" in {
      // the samples buffer is a small view on a larger allocation holding valid training data,
      // without the capacity check the trainer reads past the end of the view and builds a dict
      val backing = directTrainingSamples()
      backing.limit(trainSampleSize)
      val samples = backing.slice()
      assert(samples.capacity == trainSampleSize)
      val sizes = Array.fill(trainSamplesCount)(trainSampleSize)
      val dictBuffer = ByteBuffer.allocateDirect(32 * trainSamplesCount)
      val result = Zstd.trainFromBufferDirect(samples, sizes, dictBuffer, legacy)
      assert(Zstd.isError(result))
    }

    it should s"reject negative sample sizes with legacy $legacy" in {
      val samples = directTrainingSamples()
      val sizes = Array.fill(trainSamplesCount)(trainSampleSize)
      sizes(0) = 3 * trainSampleSize
      sizes(1) = -trainSampleSize
      // the total still matches the buffer capacity, only the negative size is invalid
      assert(sizes.sum == samples.capacity)
      val dictBuffer = ByteBuffer.allocateDirect(32 * trainSamplesCount)
      val result = Zstd.trainFromBufferDirect(samples, sizes, dictBuffer, legacy)
      assert(Zstd.isError(result))
    }

    it should s"reject sample sizes whose total overflows 32 bits with legacy $legacy" in {
      val samples = directTrainingSamples()
      val sizes = Array.fill(trainSamplesCount)(0)
      // 2 * Int.MaxValue + 2 == 2^32, which wraps around to 0 in a 32-bit size_t
      sizes(0) = Int.MaxValue
      sizes(1) = Int.MaxValue
      sizes(2) = 2
      val dictBuffer = ByteBuffer.allocateDirect(32 * trainSamplesCount)
      val result = Zstd.trainFromBufferDirect(samples, sizes, dictBuffer, legacy)
      assert(Zstd.isError(result))
    }

    it should s"reject non-direct samples or dict buffers with legacy $legacy" in {
      val sizes = Array.fill(trainSamplesCount)(trainSampleSize)
      val heapSamples = ByteBuffer.allocate(trainSampleSize * trainSamplesCount)
      heapSamples.put(input, 0, heapSamples.capacity)
      heapSamples.flip()
      val heapResult = Zstd.trainFromBufferDirect(heapSamples, sizes, ByteBuffer.allocateDirect(32 * trainSamplesCount), legacy)
      assert(Zstd.isError(heapResult))
      val heapDictResult = Zstd.trainFromBufferDirect(directTrainingSamples(), sizes, ByteBuffer.allocate(32 * trainSamplesCount), legacy)
      assert(Zstd.isError(heapDictResult))
    }
  }

  "ZstdDictCompress/ZstdDictDecompress" should "reject empty direct dictionary buffers" in {
    for (byReference <- List(false, true)) {
      val empty = ByteBuffer.allocateDirect(16)
      empty.position(16)
      intercept[IllegalArgumentException] {
        new ZstdDictCompress(empty, 3, byReference)
      }
      intercept[IllegalArgumentException] {
        new ZstdDictDecompress(empty, byReference)
      }
      intercept[IllegalArgumentException] {
        new ZstdDictCompress(ByteBuffer.allocateDirect(0), 3, byReference)
      }
      intercept[IllegalArgumentException] {
        new ZstdDictDecompress(ByteBuffer.allocateDirect(0), byReference)
      }
    }
  }

  // Keeps calling `op` on another thread, closes the context while `op` is inside the native
  // call `nativeMethod`, and checks that close() waits for that call and then frees the context,
  // instead of failing with "Attempt to close while in use" and leaving the native context and
  // the dictionary it references allocated.
  def closeDuringNativeCall(ctx: Closeable, nativeMethod: String, closedMessage: String)(op: () => Unit): Unit = {
    val failure = new java.util.concurrent.atomic.AtomicReference[Throwable]()
    val calls   = new java.util.concurrent.atomic.AtomicInteger()
    val worker  = new Thread(new Runnable {
      override def run(): Unit = {
        try {
          while (calls.get < 100000) {
            op()
            calls.incrementAndGet()
            // leave the context alone for a moment between two calls
            Thread.sleep(1)
          }
        } catch {
          case e: Throwable => failure.set(e)
        }
      }
    })
    worker.start()
    val deadline = System.nanoTime() + 60L * 1000 * 1000 * 1000
    while (worker.isAlive && System.nanoTime() < deadline &&
           !worker.getStackTrace.exists(_.getMethodName == nativeMethod)) {}
    assert(worker.isAlive, s"$nativeMethod was not reached: ${failure.get}")
    ctx.close()
    worker.join(60000)
    assert(!worker.isAlive)
    // the call in progress completed, the next one found the context closed
    val e = failure.get
    assert(e.isInstanceOf[IllegalStateException], s"unexpected failure $e")
    assert(e.getMessage == closedMessage)
    assert(calls.get > 0)
    // closing a closed context does nothing
    ctx.close()
  }

  "ZstdCompressCtx" should "wait for a compression in progress on another thread when closed" in {
    val dict  = train(false, 512)
    val cdict = new ZstdDictCompress(dict, 1)
    val cctx  = new ZstdCompressCtx()
    cctx.loadDict(cdict)
    val dst  = new Array[Byte](Zstd.compressBound(input.length.toLong).toInt)
    val size = new java.util.concurrent.atomic.AtomicInteger()
    closeDuringNativeCall(cctx, "compressByteArray0", "Compression context is closed") { () =>
      size.set(cctx.compressByteArray(dst, 0, dst.length, input, 0, input.length))
    }
    assert(cctx.getNativePtr == 0)
    // closing the context released the dictionary
    cdict.close()
    // the compression that was in progress produced a complete frame
    val compressed = java.util.Arrays.copyOfRange(dst, 0, size.get)
    assert(Zstd.getDictIdFromFrame(compressed) == Zstd.getDictIdFromDict(dict))
    assert(input.toSeq == Zstd.decompress(compressed, dict, input.length).toSeq)
  }

  "ZstdDecompressCtx" should "wait for a decompression in progress on another thread when closed" in {
    val dict       = train(false, 512)
    val ddict      = new ZstdDictDecompress(dict)
    val compressed = Zstd.compressUsingDict(input, dict, 1)
    val dctx       = new ZstdDecompressCtx()
    dctx.loadDict(ddict)
    val output = new Array[Byte](input.length)
    closeDuringNativeCall(dctx, "decompressByteArray0", "Decompression context is closed") { () =>
      assert(dctx.decompressByteArray(output, 0, output.length, compressed, 0, compressed.length) == input.length)
    }
    // closing the context released the dictionary
    ddict.close()
    assert(input.toSeq == output.toSeq)
  }

  // Holding the lock of a context stands for an operation in progress on another thread:
  // every call has to wait for it, so none can run concurrently with close() freeing the
  // native context.
  def waitForContextLock(ctx: AnyRef, calls: List[(String, () => Any)]): Unit = {
    for ((name, call) <- calls) {
      withClue(s"$name: ") {
        var blocked: BlockedCall = null
        ctx.synchronized {
          blocked = new BlockedCall(call)
        }
        blocked.join()
      }
    }
  }

  "ZstdCompressCtx" should "not run an operation concurrently with another one or with close()" in {
    val dict      = train(false, 512)
    val cdict     = new ZstdDictCompress(dict, 1)
    val cctx      = new ZstdCompressCtx()
    val dst       = new Array[Byte](Zstd.compressBound(input.length.toLong).toInt)
    val directSrc = ByteBuffer.allocateDirect(input.length)
    directSrc.put(input)
    directSrc.flip()
    val directDst = ByteBuffer.allocateDirect(dst.length)
    waitForContextLock(cctx, List(
      "setLevel"                       -> (() => cctx.setLevel(1)),
      "setMagicless"                   -> (() => cctx.setMagicless(false)),
      "setChecksum"                    -> (() => cctx.setChecksum(true)),
      "setWorkers"                     -> (() => cctx.setWorkers(0)),
      "setOverlapLog"                  -> (() => cctx.setOverlapLog(0)),
      "setJobSize"                     -> (() => cctx.setJobSize(0)),
      "setTargetLength"                -> (() => cctx.setTargetLength(0)),
      "setMinMatch"                    -> (() => cctx.setMinMatch(4)),
      "setSearchLog"                   -> (() => cctx.setSearchLog(1)),
      "setChainLog"                    -> (() => cctx.setChainLog(10)),
      "setHashLog"                     -> (() => cctx.setHashLog(10)),
      "setWindowLog"                   -> (() => cctx.setWindowLog(20)),
      "setStrategy"                    -> (() => cctx.setStrategy(1)),
      "setContentSize"                 -> (() => cctx.setContentSize(true)),
      "setDictID"                      -> (() => cctx.setDictID(true)),
      "setLong"                        -> (() => cctx.setLong(0)),
      "registerSequenceProducer"       -> (() => cctx.registerSequenceProducer(null)),
      "setSequenceProducerFallback"    -> (() => cctx.setSequenceProducerFallback(false)),
      "setSearchForExternalRepcodes"   -> (() => cctx.setSearchForExternalRepcodes(Zstd.ParamSwitch.AUTO)),
      "setValidateSequences"           -> (() => cctx.setValidateSequences(Zstd.ParamSwitch.AUTO)),
      "setEnableLongDistanceMatching"  -> (() => cctx.setEnableLongDistanceMatching(Zstd.ParamSwitch.AUTO)),
      "loadDict(byte[])"               -> (() => cctx.loadDict(dict)),
      "loadDict(ZstdDictCompress)"     -> (() => cctx.loadDict(cdict)),
      "getFrameProgression"            -> (() => cctx.getFrameProgression()),
      "compressByteArray"              -> (() => assert(cctx.compressByteArray(dst, 0, dst.length, input, 0, input.length) > 0)),
      "compressDirectByteBuffer"       -> (() => assert(cctx.compressDirectByteBuffer(directDst, 0, directDst.capacity, directSrc, 0, directSrc.limit) > 0)),
      "compressDirectByteBufferStream" -> (() => cctx.compressDirectByteBufferStream(directDst, directSrc, EndDirective.END)),
      "reset"                          -> (() => cctx.reset()),
      "setPledgedSrcSize"              -> (() => cctx.setPledgedSrcSize(input.length)),
      "close"                          -> (() => cctx.close())
    ))
    assert(cctx.getNativePtr == 0)
    // reset released the dictionary
    cdict.close()
    val e = intercept[IllegalStateException] {
      cctx.compress(input)
    }
    assert(e.getMessage == "Compression context is closed")
  }

  "ZstdDecompressCtx" should "not run an operation concurrently with another one or with close()" in {
    val dict             = train(false, 512)
    val ddict            = new ZstdDictDecompress(dict)
    val compressed       = Zstd.compressUsingDict(input, dict, 1)
    val directCompressed = ByteBuffer.allocateDirect(compressed.length)
    directCompressed.put(compressed)
    directCompressed.flip()
    val output       = new Array[Byte](input.length)
    val directOutput = ByteBuffer.allocateDirect(input.length)
    val dctx         = new ZstdDecompressCtx()
    waitForContextLock(dctx, List(
      "setMagicless"                          -> (() => dctx.setMagicless(false)),
      "loadDict(byte[])"                      -> (() => dctx.loadDict(dict)),
      "loadDict(ZstdDictDecompress)"          -> (() => dctx.loadDict(ddict)),
      "decompressByteArray"                   -> (() => assert(dctx.decompressByteArray(output, 0, output.length, compressed, 0, compressed.length) == input.length)),
      "decompressDirectByteBuffer"            -> (() => assert(dctx.decompressDirectByteBuffer(directOutput, 0, directOutput.capacity, directCompressed, 0, directCompressed.limit) == input.length)),
      "decompressByteArrayToDirectByteBuffer" -> (() => assert(dctx.decompressByteArrayToDirectByteBuffer(directOutput, 0, directOutput.capacity, compressed, 0, compressed.length) == input.length)),
      "decompressDirectByteBufferToByteArray" -> (() => assert(dctx.decompressDirectByteBufferToByteArray(output, 0, output.length, directCompressed, 0, directCompressed.limit) == input.length)),
      "decompressDirectByteBufferStream"      -> (() => dctx.decompressDirectByteBufferStream(directOutput, directCompressed)),
      "reset"                                 -> (() => dctx.reset()),
      "close"                                 -> (() => dctx.close())
    ))
    // reset released the dictionary
    ddict.close()
    assert(input.toSeq == output.toSeq)
    val e = intercept[IllegalStateException] {
      dctx.decompress(compressed, input.length)
    }
    assert(e.getMessage == "Decompression context is closed")
  }
}
