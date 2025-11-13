import scala.collection.mutable
import scala.collection.immutable.LazyList

class StackExchange[T] {
  private val stack1 = mutable.Stack[T]()
  private val stack2 = mutable.Stack[T]()

  def pushToStack1(element: T): Unit = {
    checkNotNull(element, "Element cannot be null")
    stack1.push(element)
  }

  def pushToStack2(element: T): Unit = {
    checkNotNull(element, "Element cannot be null")
    stack2.push(element)
  }

  def getStack1: List[T] = stack1.toList
  def getStack2: List[T] = stack2.toList

  def stack1Size: Int = stack1.size
  def stack2Size: Int = stack2.size
  def isStack1Empty: Boolean = stack1.isEmpty
  def isStack2Empty: Boolean = stack2.isEmpty

  def exchangeStacks(): Unit = {
    val temp1 = stack1.toList
    val temp2 = stack2.toList

    stack1.clear()
    stack2.clear()

    // Просто меняем местами содержимое
    temp2.foreach(stack1.push)
    temp1.foreach(stack2.push)
  }

  def exchangeWithTransformation(): Unit = {
    exchangeStacks() // используем ту же логику
  }

  def exchangeWithFilterAndMap(filterCondition: T => Boolean, mapFunction: T => T): Unit = {
    checkNotNull(filterCondition, "Filter condition cannot be null")
    checkNotNull(mapFunction, "Map function cannot be null")

    // Применяем фильтрацию и преобразование к текущим стекам
    val filtered1 = stack1.toList.filter(filterCondition).map(mapFunction)
    val filtered2 = stack2.toList.filter(filterCondition).map(mapFunction)

    stack1.clear()
    stack2.clear()

    // Обмениваем обработанные данные
    filtered2.foreach(stack1.push)
    filtered1.foreach(stack2.push)
  }

  private def checkNotNull[T](obj: T, message: String): Unit = {
    if (obj == null) {
      throw new IllegalArgumentException(message)
    }
  }

  object StackProcessor {
    def exchangeStacks[T](stack1: List[T], stack2: List[T]): (List[T], List[T]) = {
      checkNotNullStatic(stack1, "First stack cannot be null")
      checkNotNullStatic(stack2, "Second stack cannot be null")
      (stack2, stack1)
    }

    def processAndExchange[T](stack1: List[T], stack2: List[T], processor: T => T): (List[T], List[T]) = {
      checkNotNullStatic(stack1, "First stack cannot be null")
      checkNotNullStatic(stack2, "Second stack cannot be null")
      checkNotNullStatic(processor, "Processor function cannot be null")
      (stack2.map(processor), stack1.map(processor))
    }

    def filterExchange[T](stack1: List[T], stack2: List[T], predicate: T => Boolean): (List[T], List[T]) = {
      checkNotNullStatic(stack1, "First stack cannot be null")
      checkNotNullStatic(stack2, "Second stack cannot be null")
      checkNotNullStatic(predicate, "Predicate function cannot be null")
      (stack2.filter(predicate), stack1.filter(predicate))
    }

    private def checkNotNullStatic[T](obj: T, message: String): Unit = {
      if (obj == null) throw new IllegalArgumentException(message)
    }
  }

  override def toString: String = {
    s"Stack1: ${stack1.mkString("[", ", ", "]")}, Stack2: ${stack2.mkString("[", ", ", "]")}"
  }
}