package spice

import scala.scalanative.reflect.Reflect

/** Scala Native has no Moduload to find an implementation on the classpath, so a manager names the modules one may be
  * in: the first of them linked into the program (each is annotated `@EnableReflectiveInstantiation`) is loaded, and
  * registers itself as it starts, as a Moduload module does on the JVM. */
trait ImplementationManager[Implementation, Config] {
  private var creator: Option[Config => Implementation] = None

  /** The fully-qualified names of the objects that may implement this manager, in order of preference. */
  protected def implementations: List[String] = Nil

  def apply(config: Config): Implementation = synchronized {
    if (creator.isEmpty) {
      implementations.iterator
        .flatMap(name => Reflect.lookupLoadableModuleClass(s"$name$$").orElse(Reflect.lookupLoadableModuleClass(name)))
        .nextOption()
        .foreach(_.loadModule())
    }
    creator
  }.getOrElse(throw new NoImplementationException).apply(config)

  def register(creator: Config => Implementation): Unit = synchronized {
    require(this.creator.isEmpty, "An implementation manager is already registered!")
    this.creator = Some(creator)
  }
}
