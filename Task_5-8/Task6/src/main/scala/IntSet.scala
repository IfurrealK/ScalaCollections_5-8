import scala.collection.mutable
import scala.collection.immutable.LazyList

/**
 * Класс для работы с множеством целых чисел
 * с использованием Stream API (LazyList)
 */
class IntSet {
  // Приватное поле для инкапсуляции
  private val elements = mutable.Set[Int]()

  /**
   * Добавить элемент в множество
   * @param element элемент для добавления
   */
  def add(element: Int): Unit = {
    elements.add(element)
  }

  /**
   * Добавить несколько элементов в множество
   * @param elements элементы для добавления (не может быть null)
   * @throws IllegalArgumentException если elements is null
   */
  def addAll(elements: Iterable[Int]): Unit = {
    checkNotNull(elements, "Elements collection cannot be null")
    elements.foreach(this.elements.add)
  }

  /**
   * Получить все элементы множества (защищенная копия)
   */
  def getElements: Set[Int] = elements.toSet

  /**
   * Проверить, содержится ли элемент в множестве
   * @param element элемент для проверки
   */
  def contains(element: Int): Boolean = elements.contains(element)

  /**
   * Пересечение множеств с использованием Stream API
   * @param other другое множество (не может быть null)
   * @throws IllegalArgumentException если other is null
   */
  def intersection(other: IntSet): IntSet = {
    checkNotNull(other, "Other set cannot be null")

    val result = new IntSet()

    // Используем LazyList для ленивых вычислений
    val thisLazy = LazyList.from(elements)
    val otherSet = other.elements

    // Фильтруем элементы, которые есть в обоих множествах
    val intersectionLazy = thisLazy.filter(otherSet.contains)

    // Добавляем результат
    intersectionLazy.foreach(result.add)

    result
  }

  /**
   * Объединение множеств с использованием Stream API
   * @param other другое множество (не может быть null)
   * @throws IllegalArgumentException если other is null
   */
  def union(other: IntSet): IntSet = {
    checkNotNull(other, "Other set cannot be null")

    val result = new IntSet()

    // Используем LazyList для обоих множеств
    val thisLazy = LazyList.from(elements)
    val otherLazy = LazyList.from(other.elements)

    // Добавляем все элементы из первого множества
    thisLazy.foreach(result.add)

    // Добавляем элементы из второго множества (дубли автоматически удалятся)
    otherLazy.foreach(result.add)

    result
  }

  /**
   * Разность множеств (элементы этого множества, которых нет в другом)
   * @param other другое множество (не может быть null)
   * @throws IllegalArgumentException если other is null
   */
  def difference(other: IntSet): IntSet = {
    checkNotNull(other, "Other set cannot be null")

    val result = new IntSet()

    val thisLazy = LazyList.from(elements)
    val otherSet = other.elements

    // Фильтруем элементы, которых нет в другом множестве
    val differenceLazy = thisLazy.filter(!otherSet.contains(_))

    differenceLazy.foreach(result.add)

    result
  }

  /**
   * Симметрическая разность множеств
   * @param other другое множество (не может быть null)
   * @throws IllegalArgumentException если other is null
   */
  def symmetricDifference(other: IntSet): IntSet = {
    checkNotNull(other, "Other set cannot be null")

    val unionSet = this.union(other)
    val intersectionSet = this.intersection(other)

    unionSet.difference(intersectionSet)
  }

  /**
   * Проверить, является ли текущее множество подмножеством другого
   * @param other другое множество (не может быть null)
   * @throws IllegalArgumentException если other is null
   */
  def isSubsetOf(other: IntSet): Boolean = {
    checkNotNull(other, "Other set cannot be null")

    val thisLazy = LazyList.from(elements)
    val otherSet = other.elements

    // Все элементы этого множества должны содержаться в другом
    thisLazy.forall(otherSet.contains)
  }

  /**
   * Проверить, является ли текущее множество надмножеством другого
   * @param other другое множество (не может быть null)
   * @throws IllegalArgumentException если other is null
   */
  def isSupersetOf(other: IntSet): Boolean = {
    checkNotNull(other, "Other set cannot be null")
    other.isSubsetOf(this)
  }

  /**
   * Получить размер множества
   */
  def size: Int = elements.size

  /**
   * Проверить, пусто ли множество
   */
  def isEmpty: Boolean = elements.isEmpty

  /**
   * Очистить множество
   */
  def clear(): Unit = elements.clear()

  /**
   * Удалить элемент из множества
   * @param element элемент для удаления
   */
  def remove(element: Int): Boolean = elements.remove(element)

  // Приватный метод для проверки на null
  private def checkNotNull(obj: Any, message: String): Unit = {
    if (obj == null) {
      throw new IllegalArgumentException(message)
    }
  }

  override def toString: String = {
    elements.mkString("{", ", ", "}")
  }

  override def equals(obj: Any): Boolean = obj match {
    case other: IntSet => this.elements == other.elements
    case _ => false
  }

  override def hashCode(): Int = elements.hashCode()
}

/**
 * Companion object для статических методов IntSet
 */
object IntSet {

  /**
   * Статические методы для работы с множествами
   */
  object SetOperations {

    /**
     * Пересечение нескольких множеств
     * @param sets множества для пересечения (не может быть null или содержать null)
     * @throws IllegalArgumentException если sets is null или содержит null
     */
    def intersectionAll(sets: IntSet*): IntSet = {
      checkNotNullStatic(sets, "Sets cannot be null")
      sets.foreach(set => checkNotNullStatic(set, "Set in collection cannot be null"))

      if (sets.isEmpty) return new IntSet()

      val firstSet = sets.head
      val result = new IntSet()

      // Фильтруем элементы, которые есть во всех множествах
      // Используем доступ к приватному полю через методы класса
      val commonElements = LazyList.from(firstSet.getElements)
        .filter(element => sets.tail.forall(_.contains(element)))

      commonElements.foreach(result.add)
      result
    }

    /**
     * Объединение нескольких множеств
     * @param sets множества для объединения (не может быть null или содержать null)
     * @throws IllegalArgumentException если sets is null или содержит null
     */
    def unionAll(sets: IntSet*): IntSet = {
      checkNotNullStatic(sets, "Sets cannot be null")
      sets.foreach(set => checkNotNullStatic(set, "Set in collection cannot be null"))

      val result = new IntSet()

      sets.foreach { set =>
        LazyList.from(set.getElements).foreach(result.add)
      }

      result
    }

    /**
     * Создать множество из диапазона чисел
     * @param start начало диапазона (включительно)
     * @param end конец диапазона (включительно)
     * @throws IllegalArgumentException если start > end
     */
    def fromRange(start: Int, end: Int): IntSet = {
      if (start > end) {
        throw new IllegalArgumentException(s"Start ($start) cannot be greater than end ($end)")
      }

      val result = new IntSet()
      LazyList.range(start, end + 1).foreach(result.add)
      result
    }

    /**
     * Создать множество из последовательности чисел
     * @param seq последовательность чисел (не может быть null)
     * @throws IllegalArgumentException если seq is null
     */
    def fromSequence(seq: Seq[Int]): IntSet = {
      checkNotNullStatic(seq, "Sequence cannot be null")

      val result = new IntSet()
      LazyList.from(seq).foreach(result.add)
      result
    }

    // Приватный метод для статических проверок
    private def checkNotNullStatic(obj: Any, message: String): Unit = {
      if (obj == null) {
        throw new IllegalArgumentException(message)
      }
    }
  }
}