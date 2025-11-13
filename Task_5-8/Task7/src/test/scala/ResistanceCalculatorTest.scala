import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class ResistanceCalculatorTest extends AnyFlatSpec with Matchers {

  "ResistanceCalculator" should "initialize with no measurements" in {
    val calculator = new ResistanceCalculator()
    calculator.hasMeasurements shouldBe false
    calculator.getMeasurementCount shouldBe 0
    calculator.getCurrents shouldBe empty
    calculator.getVoltages shouldBe empty
  }

  it should "add single measurement correctly" in {
    val calculator = new ResistanceCalculator()
    calculator.addMeasurement(1.0, 5.0)

    calculator.hasMeasurements shouldBe true
    calculator.getMeasurementCount shouldBe 1
    calculator.getCurrents shouldBe List(1.0)
    calculator.getVoltages shouldBe List(5.0)
  }

  it should "add multiple measurements correctly" in {
    val calculator = new ResistanceCalculator()
    val measurements = List(
      (1.0, 5.0),
      (2.0, 10.0),
      (3.0, 15.0)
    )
    calculator.addMeasurements(measurements)

    calculator.getMeasurementCount shouldBe 3
    calculator.getCurrents shouldBe List(1.0, 2.0, 3.0)
    calculator.getVoltages shouldBe List(5.0, 10.0, 15.0)
  }

  it should "calculate resistance correctly for ideal measurements" in {
    val calculator = new ResistanceCalculator()
    // Идеальные измерения для R = 5 Ом
    calculator.addMeasurement(1.0, 5.0)  // U = I * R = 1 * 5 = 5
    calculator.addMeasurement(2.0, 10.0) // U = I * R = 2 * 5 = 10
    calculator.addMeasurement(3.0, 15.0) // U = I * R = 3 * 5 = 15

    val resistance = calculator.calculateResistance()
    resistance shouldBe 5.0 +- 0.0001
  }

  it should "calculate resistance correctly with measurement errors" in {
    val calculator = new ResistanceCalculator()
    // Измерения с небольшими ошибками для R ≈ 5 Ом
    calculator.addMeasurement(1.0, 5.1)
    calculator.addMeasurement(2.0, 9.9)
    calculator.addMeasurement(3.0, 15.2)

    val resistance = calculator.calculateResistance()
    resistance shouldBe 5.0 +- 0.5 // допуск 0.5 Ом
  }

  it should "calculate resistance using alternative method" in {
    val calculator = new ResistanceCalculator()
    calculator.addMeasurement(1.0, 5.0)
    calculator.addMeasurement(2.0, 10.0)
    calculator.addMeasurement(3.0, 15.0)

    val resistance = calculator.calculateResistanceAlternative()
    resistance shouldBe 5.0 +- 0.0001
  }

  it should "calculate RMSE correctly" in {
    val calculator = new ResistanceCalculator()
    // Идеальные измерения - ошибка должна быть 0
    calculator.addMeasurement(1.0, 5.0)
    calculator.addMeasurement(2.0, 10.0)
    calculator.addMeasurement(3.0, 15.0)

    val rmse = calculator.calculateRMSE()
    rmse shouldBe 0.0 +- 0.0001
  }

  it should "calculate R-squared correctly for perfect fit" in {
    val calculator = new ResistanceCalculator()
    calculator.addMeasurement(1.0, 5.0)
    calculator.addMeasurement(2.0, 10.0)
    calculator.addMeasurement(3.0, 15.0)

    val rSquared = calculator.calculateRSquared()
    rSquared shouldBe 1.0 +- 0.0001
  }

  it should "clear measurements correctly" in {
    val calculator = new ResistanceCalculator()
    calculator.addMeasurement(1.0, 5.0)
    calculator.addMeasurement(2.0, 10.0)

    calculator.clearMeasurements()

    calculator.hasMeasurements shouldBe false
    calculator.getMeasurementCount shouldBe 0
    calculator.getCurrents shouldBe empty
    calculator.getVoltages shouldBe empty
  }

  it should "throw exception when adding measurement with non-positive current" in {
    val calculator = new ResistanceCalculator()

    an[IllegalArgumentException] should be thrownBy {
      calculator.addMeasurement(0.0, 5.0)
    }

    an[IllegalArgumentException] should be thrownBy {
      calculator.addMeasurement(-1.0, 5.0)
    }
  }

  it should "throw exception when calculating resistance with no measurements" in {
    val calculator = new ResistanceCalculator()

    an[IllegalStateException] should be thrownBy {
      calculator.calculateResistance()
    }
  }

  it should "throw exception when calculating resistance with only one measurement" in {
    val calculator = new ResistanceCalculator()
    calculator.addMeasurement(1.0, 5.0)

    an[IllegalStateException] should be thrownBy {
      calculator.calculateResistance()
    }
  }

  // Тесты для статических методов
  "CalculatorOperations" should "calculate resistance from lists" in {
    val currents = List(1.0, 2.0, 3.0)
    val voltages = List(5.0, 10.0, 15.0)

    val resistance = ResistanceCalculator.CalculatorOperations.calculateResistance(currents, voltages)
    resistance shouldBe 5.0 +- 0.0001
  }

  it should "create calculator from measurements" in {
    val measurements = List(
      (1.0, 5.0),
      (2.0, 10.0),
      (3.0, 15.0)
    )

    val calculator = ResistanceCalculator.CalculatorOperations.fromMeasurements(measurements)
    calculator.getMeasurementCount shouldBe 3
    calculator.calculateResistance() shouldBe 5.0 +- 0.0001
  }

  it should "create ideal measurements calculator" in {
    val calculator = ResistanceCalculator.CalculatorOperations.createIdealMeasurements(10.0, List(1.0, 2.0, 3.0))

    calculator.getMeasurementCount shouldBe 3
    calculator.calculateResistance() shouldBe 10.0 +- 0.0001
    calculator.calculateRMSE() shouldBe 0.0 +- 0.0001
    calculator.calculateRSquared() shouldBe 1.0 +- 0.0001
  }

  it should "throw exception for invalid parameters in static methods" in {
    an[IllegalArgumentException] should be thrownBy {
      ResistanceCalculator.CalculatorOperations.calculateResistance(null, List(1.0))
    }

    an[IllegalArgumentException] should be thrownBy {
      ResistanceCalculator.CalculatorOperations.fromMeasurements(null)
    }
  }

  // Интеграционные тесты
  "ResistanceCalculator integration" should "work with real-world scenario" in {
    val calculator = new ResistanceCalculator()

    // Реальные измерения с шумом для R = 100 Ом
    val measurements = List(
      (0.1, 10.2),
      (0.2, 19.8),
      (0.3, 30.1),
      (0.4, 39.9),
      (0.5, 50.3)
    )

    calculator.addMeasurements(measurements)

    val resistance = calculator.calculateResistance()
    resistance shouldBe 100.0 +- 2.0 // допуск 2 Ома

    val rmse = calculator.calculateRMSE()
    rmse should be < 1.0 // RMSE должен быть небольшим

    val rSquared = calculator.calculateRSquared()
    rSquared should be > 0.95 // Хорошее соответствие
  }

  it should "handle large number of measurements" in {
    val calculator = new ResistanceCalculator()
    val n = 1000

    // Генерируем 1000 идеальных измерений
    (1 to n).foreach { i =>
      val current = i * 0.01
      val voltage = current * 50.0 // R = 50 Ом
      calculator.addMeasurement(current, voltage)
    }

    calculator.getMeasurementCount shouldBe n
    calculator.calculateResistance() shouldBe 50.0 +- 0.001
    calculator.calculateRMSE() shouldBe 0.0 +- 0.0001
  }
}