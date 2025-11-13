import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class PairwiseSumCalculatorTest extends AnyFlatSpec with Matchers {

  "PairwiseSumCalculator" should "initialize with no numbers" in {
    val calculator = new PairwiseSumCalculator()
    calculator.hasNumbers shouldBe false
    calculator.getNumberCount shouldBe 0
    calculator.getNumbers shouldBe empty
  }

  it should "add single number correctly" in {
    val calculator = new PairwiseSumCalculator()
    calculator.addNumber(5.0)

    calculator.hasNumbers shouldBe true
    calculator.getNumberCount shouldBe 1
    calculator.getNumbers shouldBe List(5.0)
  }

  it should "add multiple numbers correctly" in {
    val calculator = new PairwiseSumCalculator()
    calculator.addNumbers(List(1.0, 2.0, 3.0, 4.0))

    calculator.getNumberCount shouldBe 4
    calculator.getNumbers shouldBe List(1.0, 2.0, 3.0, 4.0)
  }

  it should "calculate pairwise sum for power of two length" in {
    val calculator = new PairwiseSumCalculator()
    calculator.addNumbers(List(1.0, 2.0, 3.0, 4.0)) // 4 элемента

    val result = calculator.calculatePairwiseSum()
    result shouldBe 10.0 // 1+2+3+4 = 10

    val (result2, stages) = calculator.calculateWithStageCount()
    result2 shouldBe 10.0
    stages shouldBe 2 // 4 -> 2 -> 1
  }

  it should "calculate pairwise sum for non-power-of-two length" in {
    val calculator = new PairwiseSumCalculator()
    calculator.addNumbers(List(1.0, 2.0, 3.0)) // 3 элемента

    val result = calculator.calculatePairwiseSum()
    result shouldBe 6.0 // 1+2+3 = 6

    val (result2, stages) = calculator.calculateWithStageCount()
    result2 shouldBe 6.0
    stages shouldBe 2 // Этапы: [1,2,3] -> [3,3] -> [6]
  }

  it should "calculate pairwise sum for single number" in {
    val calculator = new PairwiseSumCalculator()
    calculator.addNumber(42.0)

    val result = calculator.calculatePairwiseSum()
    result shouldBe 42.0

    val (result2, stages) = calculator.calculateWithStageCount()
    result2 shouldBe 42.0
    stages shouldBe 0
  }

  it should "calculate pairwise sum using lazy method" in {
    val calculator = new PairwiseSumCalculator()
    calculator.addNumbers(List(1.0, 1.0, 1.0, 1.0, 1.0)) // 5 элементов

    val result = calculator.calculatePairwiseSumLazy()
    result shouldBe 5.0 // 1+1+1+1+1 = 5
  }

  it should "return correct summation history" in {
    val calculator = new PairwiseSumCalculator()
    calculator.addNumbers(List(1.0, 2.0, 3.0, 4.0))

    val history = calculator.getSummationHistory()
    history should have size 3
    history(0) shouldBe List(1.0, 2.0, 3.0, 4.0) // начальный ряд
    history(1) shouldBe List(3.0, 7.0)            // 1+2=3, 3+4=7
    history(2) shouldBe List(10.0)                // 3+7=10
  }

  it should "check power of two length correctly" in {
    val calculator2 = new PairwiseSumCalculator()
    calculator2.addNumbers(List(1.0, 2.0)) // 2 - степень двойки
    calculator2.isPowerOfTwoLength() shouldBe true

    val calculator4 = new PairwiseSumCalculator()
    calculator4.addNumbers(List(1.0, 2.0, 3.0, 4.0)) // 4 - степень двойки
    calculator4.isPowerOfTwoLength() shouldBe true

    val calculator3 = new PairwiseSumCalculator()
    calculator3.addNumbers(List(1.0, 2.0, 3.0)) // 3 - не степень двойки
    calculator3.isPowerOfTwoLength() shouldBe false
  }

  it should "calculate expected stage count correctly" in {
    val calculator1 = new PairwiseSumCalculator()
    calculator1.addNumbers(List(1.0))
    calculator1.getExpectedStageCount() shouldBe 0

    val calculator2 = new PairwiseSumCalculator()
    calculator2.addNumbers(List(1.0, 2.0))
    calculator2.getExpectedStageCount() shouldBe 1

    val calculator4 = new PairwiseSumCalculator()
    calculator4.addNumbers(List(1.0, 2.0, 3.0, 4.0))
    calculator4.getExpectedStageCount() shouldBe 2

    val calculator5 = new PairwiseSumCalculator()
    calculator5.addNumbers(List(1.0, 2.0, 3.0, 4.0, 5.0))
    calculator5.getExpectedStageCount() shouldBe 3 // 5 -> 3 -> 2 -> 1
  }

  it should "clear numbers correctly" in {
    val calculator = new PairwiseSumCalculator()
    calculator.addNumbers(List(1.0, 2.0, 3.0))

    calculator.clearNumbers()

    calculator.hasNumbers shouldBe false
    calculator.getNumberCount shouldBe 0
    calculator.getNumbers shouldBe empty
  }

  it should "throw exception when calculating with no numbers" in {
    val calculator = new PairwiseSumCalculator()

    an[IllegalStateException] should be thrownBy {
      calculator.calculatePairwiseSum()
    }
  }

  // Тесты для статических методов
  "SumOperations" should "calculate pairwise sum from list" in {
    val numbers = List(1.0, 2.0, 3.0, 4.0)

    val result = PairwiseSumCalculator.SumOperations.calculatePairwiseSum(numbers)
    result shouldBe 10.0
  }

  it should "calculate with history from list" in {
    val numbers = List(1.0, 2.0, 3.0)

    val history = PairwiseSumCalculator.SumOperations.calculateWithHistory(numbers)
    history should have size 3
    history(0) shouldBe List(1.0, 2.0, 3.0)
    history(1) shouldBe List(3.0, 3.0) // 1+2=3, 3 остается
    history(2) shouldBe List(6.0) // 3+3=6
  }
  it should "create calculator from numbers" in {
    val numbers = List(1.0, 2.0, 3.0)

    val calculator = PairwiseSumCalculator.SumOperations.fromNumbers(numbers)
    calculator.getNumberCount shouldBe 3
    calculator.calculatePairwiseSum() shouldBe 6.0
  }

  it should "generate numbers calculator" in {
    val calculator = PairwiseSumCalculator.SumOperations.generateNumbers(4, i => i * 1.0)

    calculator.getNumberCount shouldBe 4
    calculator.getNumbers shouldBe List(1.0, 2.0, 3.0, 4.0)
    calculator.calculatePairwiseSum() shouldBe 10.0
  }

  it should "throw exception for invalid parameters in static methods" in {
    an[IllegalArgumentException] should be thrownBy {
      PairwiseSumCalculator.SumOperations.calculatePairwiseSum(null)
    }

    an[IllegalArgumentException] should be thrownBy {
      PairwiseSumCalculator.SumOperations.generateNumbers(0, i => i * 1.0)
    }
  }

  // Интеграционные тесты
  "PairwiseSumCalculator integration" should "work with large series" in {
    val calculator = new PairwiseSumCalculator()
    val largeSeries = (1 to 100).map(_.toDouble).toList

    calculator.addNumbers(largeSeries)

    val expectedSum = largeSeries.sum
    val result = calculator.calculatePairwiseSum()

    result shouldBe expectedSum +- 0.0001

    val (result2, stages) = calculator.calculateWithStageCount()
    result2 shouldBe expectedSum +- 0.0001
    stages shouldBe calculator.getExpectedStageCount()
  }

  it should "work with decimal numbers" in {
    val calculator = new PairwiseSumCalculator()
    calculator.addNumbers(List(1.5, 2.5, 3.5, 4.5))

    val result = calculator.calculatePairwiseSum()
    result shouldBe 12.0 // 1.5+2.5+3.5+4.5 = 12.0
  }

  it should "handle identical numbers correctly" in {
    val calculator = new PairwiseSumCalculator()
    calculator.addNumbers(List(5.0, 5.0, 5.0, 5.0, 5.0, 5.0, 5.0, 5.0)) // 8 элементов

    val result = calculator.calculatePairwiseSum()
    result shouldBe 40.0 // 8 * 5.0 = 40.0
  }

  it should "produce same result with both methods" in {
    val calculator = new PairwiseSumCalculator()
    val numbers = List(1.0, 3.0, 5.0, 7.0, 9.0, 11.0)
    calculator.addNumbers(numbers)

    val result1 = calculator.calculatePairwiseSum()
    val result2 = calculator.calculatePairwiseSumLazy()

    result1 shouldBe result2 +- 0.0001
    result1 shouldBe numbers.sum +- 0.0001
  }
}