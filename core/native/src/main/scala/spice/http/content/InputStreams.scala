package spice.http.content

import rapid.Task

import java.io.InputStream

/** rapid's `Stream.fromInputStream`, which Scala Native's rapid does not have. */
private[spice] object InputStreams {
  /** The bytes of `input`, read as they are pulled and closed at the end. */
  def stream(input: Task[InputStream], bufferSize: Int = 8192): rapid.Stream[Byte] = new rapid.Stream[Byte](input.map { is =>
    val buffer = new Array[Byte](bufferSize)
    var position = 0
    var length = 0
    rapid.Pull.fromFunction[Byte](() => {
      if (position >= length && length >= 0) {
        length = is.read(buffer)
        position = 0
      }
      if (length < 0) {
        rapid.Step.Stop
      } else if (position >= length) {
        rapid.Step.Skip
      } else {
        val b = buffer(position)
        position += 1
        rapid.Step.Emit(b)
      }
    }, Task(is.close()))
  })
}
