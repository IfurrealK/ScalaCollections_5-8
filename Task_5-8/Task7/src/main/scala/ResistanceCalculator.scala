import scala.collection.immutable.LazyList
import scala.math.sqrt

/**
 * Класс для расчета сопротивления R методом наименьших квадратов
 * по измерениям тока и напряжения
 */
class ResistanceCalculator {
  private var currents: List[Double] = List.empty
  private var voltages: List[Double] = List.empty

  /**
   * Добавить одно измерение (ток и напряжение)
   * @param current значение тока (не может быть null, должно быть > 0)
   * @param voltage значение напряжения (не может быть null)
   * @throws IllegalArgumentException если параметры невалидны
   */
  def addMeasurement(current: Double, voltage: Double): Unit = {
    checkNotNull(current, "Current cannot be null")
    checkNotNull(voltage, "Voltage cannot be null")

    if (current <= 0) {
      throw new IllegalArgumentException("Current must be positive")
    }

    currents = currents :+ current
    voltages = voltages :+ voltage
  }

  /**
   * Добавить несколько измерений
   * @param measurements последовательность измерений (ток, напряжение)
   * @throws IllegalArgumentException если параметры невалидны
   */
  def addMeasurements(measurements: Seq[(Double, Double)]): Unit = {
    checkNotNull(measurements, "Measurements cannot be null")

    measurements.foreach { case (current, voltage) =>
      addMeasurement(current, voltage)
    }
  }

  /**
   * Рассчитать сопротивление R методом наименьших квадратов
   * @return приближенное значение сопротивления R
   * @throws IllegalStateException если недостаточно измерений
   */
  def calculateResistance(): Double = {
    if (currents.isEmpty || voltages.isEmpty) {
      throw new IllegalStateException("No measurements available")
    }

    if (currents.length != voltages.length) {
      throw new IllegalStateException("Currents and voltages lists have different sizes")
    }

    if (currents.length < 2) {
      throw new IllegalStateException("At least 2 measurements are required")
    }

    // Используем LazyList для ленивых вычислений
    val currentsLazy = LazyList.from(currents)
    val voltagesLazy = LazyList.from(voltages)

    // Сумма произведений токов и напряжений: Σ(I * U)
    val sumIU = currentsLazy.zip(voltagesLazy)
      .map { case (i, u) => i * u }
      .sum

    // Сумма квадратов токов: Σ(I²)
    val sumI2 = currentsLazy.map(i => i * i).sum

    // Метод наименьших квадратов: R = Σ(I * U) / Σ(I²)
    sumIU / sumI2
  }

  /**
   * Рассчитать сопротивление R с использованием альтернативной формулы
   * R = Σ(U) / Σ(I)
   * @return приближенное значение сопротивления R
   */
  def calculateResistanceAlternative(): Double = {
    validateMeasurements()

    val currentsLazy = LazyList.from(currents)
    val voltagesLazy = LazyList.from(voltages)

    val sumU = voltagesLazy.sum
    val sumI = currentsLazy.sum

    sumU / sumI
  }

  /**
   * Рассчитать среднеквадратичную ошибку (RMSE) для текущих измерений
   * @return значение RMSE
   */
  def calculateRMSE(): Double = {
    validateMeasurements()

    val r = calculateResistance()
    val currentsLazy = LazyList.from(currents)
    val voltagesLazy = LazyList.from(voltages)

    val squaredErrors = currentsLazy.zip(voltagesLazy)
      .map { case (i, u) =>
        val predictedU = i * r
        val error = u - predictedU
        error * error
      }

    val mse = squaredErrors.sum / currents.length
    sqrt(mse)
  }

  /**
   * Получить коэффициент детерминации (R²)
   * @return значение R²
   */
  def calculateRSquared(): Double = {
    validateMeasurements()

    val r = calculateResistance()
    val currentsLazy = LazyList.from(currents)
    val voltagesLazy = LazyList.from(voltages)

    val meanU = voltagesLazy.sum / voltages.length

    val totalSumSquares = voltagesLazy
      .map(u => (u - meanU) * (u - meanU))
      .sum

    val residualSumSquares = currentsLazy.zip(voltagesLazy)
      .map { case (i, u) =>
        val predictedU = i * r
        val error = u - predictedU
        error * error
      }
      .sum

    1 - (residualSumSquares / totalSumSquares)
  }

  /**
   * Получить количество измерений
   */
  def getMeasurementCount: Int = currents.length

  /**
   * Получить список токов (защищенная копия)
   */
  def getCurrents: List[Double] = currents

  /**
   * Получить список напряжений (защищенная копия)
   */
  def getVoltages: List[Double] = voltages

  /**
   * Очистить все измерения
   */
  def clearMeasurements(): Unit = {
    currents = List.empty
    voltages = List.empty
  }

  /**
   * Проверить, есть ли измерения
   */
  def hasMeasurements: Boolean = currents.nonEmpty

  // Приватные методы
  private def checkNotNull(value: Any, message: String): Unit = {
    if (value == null) {
      throw new IllegalArgumentException(message)
    }
  }

  private def validateMeasurements(): Unit = {
    if (currents.isEmpty || voltages.isEmpty) {
      throw new IllegalStateException("No measurements available")
    }

    if (currents.length != voltages.length) {
      throw new IllegalStateException("Currents and voltages lists have different sizes")
    }

    if (currents.length < 2) {
      throw new IllegalStateException("At least 2 measurements are required")
    }
  }

  override def toString: String = {
    if (currents.isEmpty) {
      "No measurements"
    } else {
      s"Measurements: ${currents.length}, " +
        s"Currents: [${currents.mkString(", ")}], " +
        s"Voltages: [${voltages.mkString(", ")}]"
    }
  }
}

/**
 * Companion object со статическими методами
 */
object ResistanceCalculator {

  /**
   * Статические методы для расчетов
   */
  object CalculatorOperations {

    /**
     * Рассчитать сопротивление по готовым данным
     * @param currents список токов (не может быть null)
     * @param voltages список напряжений (не может быть null)
     * @return сопротивление R
     * @throws IllegalArgumentException если параметры невалидны
     */
    def calculateResistance(currents: List[Double], voltages: List[Double]): Double = {
      checkNotNullStatic(currents, "Currents cannot be null")
      checkNotNullStatic(voltages, "Voltages cannot be null")

      if (currents.isEmpty || voltages.isEmpty) {
        throw new IllegalArgumentException("Lists cannot be empty")
      }

      if (currents.length != voltages.length) {
        throw new IllegalArgumentException("Lists must have same size")
      }

      if (currents.length < 2) {
        throw new IllegalArgumentException("At least 2 measurements required")
      }

      val currentsLazy = LazyList.from(currents)
      val voltagesLazy = LazyList.from(voltages)

      val sumIU = currentsLazy.zip(voltagesLazy)
        .map { case (i, u) => i * u }
        .sum

      val sumI2 = currentsLazy.map(i => i * i).sum

      sumIU / sumI2
    }

    /**
     * Создать калькулятор с начальными измерениями
     * @param measurements последовательность измерений
     * @return готовый калькулятор
     */
    def fromMeasurements(measurements: Seq[(Double, Double)]): ResistanceCalculator = {
      checkNotNullStatic(measurements, "Measurements cannot be null")

      val calculator = new ResistanceCalculator()
      calculator.addMeasurements(measurements)
      calculator
    }

    /**
     * Создать калькулятор с идеальными измерениями для заданного R
     * @param resistance значение сопротивления
     * @param currents список токов
     * @return калькулятор с идеальными измерениями
     */
    def createIdealMeasurements(resistance: Double, currents: List[Double]): ResistanceCalculator = {
      checkNotNullStatic(currents, "Currents cannot be null")

      val calculator = new ResistanceCalculator()
      currents.foreach { current =>
        val voltage = current * resistance
        calculator.addMeasurement(current, voltage)
      }
      calculator
    }

    // Приватный метод для статических проверок
    private def checkNotNullStatic(obj: Any, message: String): Unit = {
      if (obj == null) {
        throw new IllegalArgumentException(message)
      }
    }
  }
}