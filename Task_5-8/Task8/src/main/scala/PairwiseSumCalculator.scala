import scala.collection.immutable.LazyList
import scala.collection.mutable

/**
 * Класс для попарного суммирования ряда чисел через множества
 */
class PairwiseSumCalculator {
  private var numbers: List[Double] = List.empty

  /**
   * Добавить число в ряд
   * @param number число для добавления (не может быть null)
   * @throws IllegalArgumentException если number is null
   */
  def addNumber(number: Double): Unit = {
    checkNotNull(number, "Number cannot be null")
    numbers = numbers :+ number
  }

  /**
   * Добавить несколько чисел в ряд
   * @param numbers числа для добавления (не может быть null)
   * @throws IllegalArgumentException если numbers is null
   */
  def addNumbers(numbers: Iterable[Double]): Unit = {
    checkNotNull(numbers, "Numbers collection cannot be null")
    numbers.foreach(this.addNumber)
  }

  /**
   * Выполнить попарное суммирование ряда
   * @return итоговое число после всех этапов суммирования
   * @throws IllegalStateException если ряд пуст
   */
  def calculatePairwiseSum(): Double = {
    if (numbers.isEmpty) {
      throw new IllegalStateException("No numbers available for calculation")
    }

    var currentList = numbers

    // Выполняем попарное суммирование пока не останется одно число
    while (currentList.size > 1) {
      currentList = performPairwiseSummation(currentList)
    }

    currentList.head
  }

  /**
   * Выполнить попарное суммирование с использованием LazyList
   * @return итоговое число
   */
  def calculatePairwiseSumLazy(): Double = {
    if (numbers.isEmpty) {
      throw new IllegalStateException("No numbers available for calculation")
    }

    var currentList = numbers

    // Выполняем попарное суммирование через LazyList
    while (currentList.size > 1) {
      currentList = performLazyPairwiseSummation(currentList)
    }

    currentList.head
  }

  /**
   * Получить историю попарного суммирования
   * @return список этапов суммирования
   */
  def getSummationHistory(): List[List[Double]] = {
    if (numbers.isEmpty) {
      return List.empty
    }

    var history = List.empty[List[Double]]
    var currentList = numbers
    history = history :+ currentList

    while (currentList.size > 1) {
      currentList = performLazyPairwiseSummation(currentList)
      history = history :+ currentList
    }

    history
  }

  /**
   * Выполнить попарное суммирование и вернуть количество этапов
   * @return кортеж (результат, количество этапов)
   */
  def calculateWithStageCount(): (Double, Int) = {
    if (numbers.isEmpty) {
      throw new IllegalStateException("No numbers available for calculation")
    }

    var currentList = numbers
    var stageCount = 0

    while (currentList.size > 1) {
      currentList = performLazyPairwiseSummation(currentList)
      stageCount += 1
    }

    (currentList.head, stageCount)
  }

  /**
   * Проверить, является ли ряд степенью двойки по длине
   * @return true если длина ряда является степенью двойки
   */
  def isPowerOfTwoLength(): Boolean = {
    val n = numbers.length
    n > 0 && (n & (n - 1)) == 0
  }

  /**
   * Получить ожидаемое количество этапов суммирования
   * @return количество этапов
   */
  def getExpectedStageCount(): Int = {
    if (numbers.isEmpty) return 0

    var n = numbers.length
    var stages = 0
    while (n > 1) {
      n = (n + 1) / 2 // Округляем вверх для нечетных
      stages += 1
    }
    stages
  }

  /**
   * Получить текущие числа (защищенная копия)
   */
  def getNumbers: List[Double] = numbers

  /**
   * Получить количество чисел в ряде
   */
  def getNumberCount: Int = numbers.length

  /**
   * Очистить ряд чисел
   */
  def clearNumbers(): Unit = {
    numbers = List.empty
  }

  /**
   * Проверить, есть ли числа в ряде
   */
  def hasNumbers: Boolean = numbers.nonEmpty

  // Приватные методы
  private def checkNotNull(value: Any, message: String): Unit = {
    if (value == null) {
      throw new IllegalArgumentException(message)
    }
  }

  /**
   * Выполнить один этап попарного суммирования для списка
   */
  private def performPairwiseSummation(list: List[Double]): List[Double] = {
    val result = mutable.ListBuffer.empty[Double]

    var i = 0
    while (i < list.size) {
      if (i + 1 < list.size) {
        // Суммируем пару рядом стоящих чисел
        result += (list(i) + list(i + 1))
        i += 2
      } else {
        // Если осталось одно число без пары - добавляем его
        result += list(i)
        i += 1
      }
    }

    result.toList
  }

  /**
   * Выполнить один этап попарного суммирования для списка с использованием LazyList
   */
  private def performLazyPairwiseSummation(list: List[Double]): List[Double] = {
    val lazyList = LazyList.from(list)

    // Группируем по 2 элемента и суммируем пары
    val result = lazyList
      .grouped(2)
      .map { pair =>
        if (pair.size == 2) {
          pair(0) + pair(1) // Суммируем два числа
        } else {
          pair.head // Если остался один элемент
        }
      }
      .toList

    result
  }

  override def toString: String = {
    if (numbers.isEmpty) {
      "No numbers"
    } else {
      s"Numbers: [${numbers.mkString(", ")}], Count: ${numbers.length}"
    }
  }
}

/**
 * Companion object со статическими методами
 */
object PairwiseSumCalculator {

  /**
   * Статические методы для попарного суммирования
   */
  object SumOperations {

    /**
     * Выполнить попарное суммирование для готового списка чисел
     * @param numbers список чисел (не может быть null)
     * @return итоговое число
     * @throws IllegalArgumentException если numbers is null или пуст
     */
    def calculatePairwiseSum(numbers: List[Double]): Double = {
      checkNotNullStatic(numbers, "Numbers cannot be null")

      if (numbers.isEmpty) {
        throw new IllegalArgumentException("Numbers list cannot be empty")
      }

      var currentList = numbers

      while (currentList.size > 1) {
        currentList = performStaticPairwiseSummation(currentList)
      }

      currentList.head
    }

    /**
     * Выполнить попарное суммирование и вернуть историю
     * @param numbers список чисел
     * @return история этапов суммирования
     */
    def calculateWithHistory(numbers: List[Double]): List[List[Double]] = {
      checkNotNullStatic(numbers, "Numbers cannot be null")

      if (numbers.isEmpty) {
        return List.empty
      }

      var history = List.empty[List[Double]]
      var currentList = numbers
      history = history :+ currentList

      while (currentList.size > 1) {
        currentList = performStaticPairwiseSummation(currentList)
        history = history :+ currentList
      }

      history
    }

    /**
     * Создать калькулятор с начальными числами
     * @param numbers начальные числа
     * @return готовый калькулятор
     */
    def fromNumbers(numbers: List[Double]): PairwiseSumCalculator = {
      checkNotNullStatic(numbers, "Numbers cannot be null")

      val calculator = new PairwiseSumCalculator()
      calculator.addNumbers(numbers)
      calculator
    }

    /**
     * Создать ряд чисел заданной длины
     * @param length длина ряда
     * @param generator функция генерации чисел
     * @return калькулятор с сгенерированными числами
     */
    def generateNumbers(length: Int, generator: Int => Double): PairwiseSumCalculator = {
      if (length <= 0) {
        throw new IllegalArgumentException("Length must be positive")
      }
      checkNotNullStatic(generator, "Generator function cannot be null")

      val numbers = (1 to length).map(generator).toList
      fromNumbers(numbers)
    }

    // Приватный метод для статического попарного суммирования
    private def performStaticPairwiseSummation(list: List[Double]): List[Double] = {
      val result = mutable.ListBuffer.empty[Double]

      var i = 0
      while (i < list.size) {
        if (i + 1 < list.size) {
          result += (list(i) + list(i + 1))
          i += 2
        } else {
          result += list(i)
          i += 1
        }
      }

      result.toList
    }

    // Приватный метод для статических проверок
    private def checkNotNullStatic(obj: Any, message: String): Unit = {
      if (obj == null) {
        throw new IllegalArgumentException(message)
      }
    }
  }
}