package io.forge.jam.pvm.engine

/** Bounded, thread-safe LRU cache of compiled modules keyed by code hash, meant to be shared by every executor in the
  * process so a module is compiled once rather than once per importer.
  *
  * The key is only the hash the caller looked the code up by, so each entry also keeps the code it was built from and
  * a lookup with different code builds a new module instead of returning one for other code. The cache keeps a
  * reference to `code`: callers must not modify it afterwards.
  *
  * Keys with byte-identical code share one entry, so a module is built once however many keys name its code.
  *
  * The cache holds at most `maxEntries` keys and, as far as it can, at most `maxBytes` of retained memory: an entry
  * weighs its code plus [[InterpretedModule.retainedBytes]]. A module's weight grows while it runs (blocks are
  * compiled on first use), so the weights are re-read on every insertion and every [[ModuleCache.ReweighEvery]]
  * lookups, and least recently used keys are dropped until both bounds hold. The most recently used key always
  * stays, even when its entry alone is over `maxBytes`: dropping it would only rebuild it on the next call.
  */
final class ModuleCache[K](maxEntries: Int, maxBytes: Long = Long.MaxValue, maxNativeBytes: Long = Long.MaxValue):

  private final class Entry(val content: ModuleCache.Code, val module: InterpretedModule):
    def code: Array[Byte] = content.bytes
    def bytes: Long = code.length.toLong + module.retainedBytes
    def nativeBytes: Long = module.nativeBytes
    val sources = new java.util.concurrent.ConcurrentHashMap[ModuleCache.Source, java.lang.Long]()
    var keys = 0

  // Access-ordered: iteration starts at the least recently used entry. Guarded by its own monitor.
  private val entries = new java.util.LinkedHashMap[K, Entry](16, 0.75f, true)
  private val byCode = new java.util.HashMap[ModuleCache.Code, Entry]()
  private var lookups = 0

  private def totalBytes(): Long =
    var total = 0L
    val it = byCode.values().iterator()
    while it.hasNext do total += it.next().bytes
    total

  private def totalNativeBytes(): Long =
    var total = 0L
    val it = byCode.values().iterator()
    while it.hasNext do total += it.next().nativeBytes
    total

  private def unbind(entry: Entry): Boolean =
    entry.keys -= 1
    if entry.keys > 0 then false
    else
      byCode.remove(entry.content)
      true

  private def bind(key: K, entry: Entry): Unit =
    val before = entries.put(key, entry)
    if before ne entry then
      entry.keys += 1
      if before != null then unbind(before): Unit
      trim()

  private def trim(): Unit =
    var total = totalBytes()
    var native = totalNativeBytes()
    val it = entries.values().iterator()
    while entries.size() > 1 && (entries.size() > maxEntries || total > maxBytes || native > maxNativeBytes) do
      val dropped = it.next()
      it.remove()
      if unbind(dropped) then
        total -= dropped.bytes
        native -= dropped.nativeBytes

  private def lookup(key: K, code: Array[Byte]): Option[InterpretedModule] =
    val entry = entries.synchronized {
      val e = entries.get(key)
      lookups += 1
      if (lookups & (ModuleCache.ReweighEvery - 1)) == 0 then trim()
      e
    }
    if entry != null && java.util.Arrays.equals(entry.code, code) then Some(entry.module) else None

  private def shared(key: K, content: ModuleCache.Code): Option[InterpretedModule] =
    entries.synchronized {
      val entry = byCode.get(content)
      if entry == null then None
      else
        bind(key, entry)
        Some(entry.module)
    }

  private def store(key: K, content: ModuleCache.Code, module: InterpretedModule): InterpretedModule =
    entries.synchronized {
      val raced = byCode.get(content)
      val entry =
        if raced != null then raced
        else
          val fresh = Entry(content, module)
          byCode.put(content, fresh)
          fresh
      bind(key, entry)
      entry.module
    }

  /** The cached module for `key` and `code`, or the result of `create`, cached when defined. `create` runs outside
    * the lock; if two threads miss together, the first module stored wins and both return it.
    */
  def getOrCreate(key: K, code: Array[Byte], source: ModuleCache.Source | Null = null, sourceSize: Long = -1L)(
      create: => Option[InterpretedModule]
  ): Option[InterpretedModule] =
    val found = lookup(key, code).orElse {
      val content = ModuleCache.Code(code)
      shared(key, content).orElse(create.map(store(key, content, _)))
    }
    if source != null && found.isDefined then
      val entry = entries.synchronized(entries.get(key))
      if entry != null && (entry.module eq found.get) then
        entry.sources.merge(source, sourceSize, (had, sized) => if sized >= 0 then sized else had): Unit
    found

  def lookupBySource(key: K, source: ModuleCache.Source): Option[InterpretedModule] =
    val entry = entries.synchronized {
      val e = entries.get(key)
      lookups += 1
      if (lookups & (ModuleCache.ReweighEvery - 1)) == 0 then trim()
      e
    }
    if entry != null && entry.sources.containsKey(source) then Some(entry.module) else None

  def storedBySource(key: K, source: ModuleCache.Source): Option[ModuleCache.Stored] =
    val entry = entries.synchronized {
      val e = entries.get(key)
      lookups += 1
      if (lookups & (ModuleCache.ReweighEvery - 1)) == 0 then trim()
      e
    }
    if entry == null then None
    else
      val size = entry.sources.get(source)
      if size == null || size < 0 then None else Some(ModuleCache.Stored(entry.module, entry.code.length, size))

  def size: Int = entries.synchronized(entries.size())

  /** Current estimate of the bytes the cached entries retain. */
  def retainedBytes: Long = entries.synchronized(totalBytes())

  def retainedNativeBytes: Long = entries.synchronized(totalNativeBytes())

object ModuleCache:
  final case class Stored(module: InterpretedModule, codeLength: Int, sourceSize: Long)

  final case class Source(bytes: java.nio.ByteBuffer)

  object Source:
    def of(bytes: Array[Byte]): Source = Source(java.nio.ByteBuffer.wrap(bytes.clone()).asReadOnlyBuffer())

  private final class Code(val bytes: Array[Byte]):
    private val hash = java.util.Arrays.hashCode(bytes)
    override def hashCode: Int = hash
    override def equals(other: Any): Boolean = other match
      case that: Code => hash == that.hash && java.util.Arrays.equals(bytes, that.bytes)
      case _          => false

  /** A power of two: every this many lookups the entries are weighed again, as running modules grow. */
  private final val ReweighEvery = 256
