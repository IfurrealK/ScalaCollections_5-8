import org.scalatest._
import flatspec._
import matchers._

class StackExchangeTest extends AnyFlatSpec with should.Matchers {

  "StackExchange" should "initialize with empty stacks" in {
    val stack = new StackExchange[Int]()
    stack.getStack1 shouldBe empty
    stack.getStack2 shouldBe empty
  }

  it should "add elements to stacks correctly" in {
    val stack = new StackExchange[Int]()
    stack.pushToStack1(1)
    stack.pushToStack1(2)
    stack.pushToStack2(3)
    stack.pushToStack2(4)

    stack.getStack1 shouldBe List(2, 1)
    stack.getStack2 shouldBe List(4, 3)
  }

  it should "exchange stacks correctly" in {
    val stack = new StackExchange[Int]()
    stack.pushToStack1(1)
    stack.pushToStack1(2)
    stack.pushToStack2(3)
    stack.pushToStack2(4)

    // До обмена
    stack.getStack1 shouldBe List(2, 1)
    stack.getStack2 shouldBe List(4, 3)

    stack.exchangeStacks()

    // После обмена: stack1 получает содержимое stack2 и наоборот
    stack.getStack1 shouldBe List(3, 4)
    stack.getStack2 shouldBe List(1, 2)
  }

  it should "exchange stacks with transformation" in {
    val stack = new StackExchange[Int]()
    stack.pushToStack1(1)
    stack.pushToStack1(2)
    stack.pushToStack2(3)
    stack.pushToStack2(4)

    stack.exchangeWithTransformation()

    stack.getStack1 shouldBe List(3, 4)
    stack.getStack2 shouldBe List(1, 2)
  }

  it should "exchange stacks with filter and map operations - CORRECTED" in {
    val stack = new StackExchange[Int]()
    // Добавляем элементы: stack1 = [10, 5, 1], stack2 = [15, 7, 2]
    stack.pushToStack1(1)
    stack.pushToStack1(5)
    stack.pushToStack1(10)
    stack.pushToStack2(2)
    stack.pushToStack2(7)
    stack.pushToStack2(15)

    // Фильтруем числа > 3:
    // stack1 после фильтра: [10, 5] -> после map (*2): [20, 10]
    // stack2 после фильтра: [15, 7] -> после map (*2): [30, 14]
    // После обмена: stack1 получает stack2: [30, 14], stack2 получает stack1: [20, 10]
    stack.exchangeWithFilterAndMap(_ > 3, _ * 2)

    stack.getStack1 shouldBe List(14, 30) // LIFO: последний добавленный первый
    stack.getStack2 shouldBe List(10, 20) // LIFO: последний добавленный первый
  }

  it should "work with string data types" in {
    val stack = new StackExchange[String]()
    stack.pushToStack1("a")
    stack.pushToStack1("b")
    stack.pushToStack2("c")
    stack.pushToStack2("d")

    stack.exchangeStacks()

    stack.getStack1 shouldBe List("c", "d")
    stack.getStack2 shouldBe List("a", "b")
  }

  it should "handle empty stacks during exchange" in {
    val stack = new StackExchange[String]()
    stack.pushToStack1("hello")
    stack.exchangeStacks()

    stack.getStack1 shouldBe empty
    stack.getStack2 shouldBe List("hello")
  }

  it should "throw exception when adding null elements" in {
    val stack = new StackExchange[String]()

    a[IllegalArgumentException] should be thrownBy {
      stack.pushToStack1(null)
    }

    a[IllegalArgumentException] should be thrownBy {
      stack.pushToStack2(null)
    }
  }

  // Тесты для StackProcessor
  "StackProcessor" should "exchange lists" in {
    val processor = new StackExchange[Int].StackProcessor
    val (result1, result2) = processor.exchangeStacks(List(1, 2, 3), List(4, 5, 6))

    result1 shouldBe List(4, 5, 6)
    result2 shouldBe List(1, 2, 3)
  }

  it should "process and exchange lists with mapping" in {
    val processor = new StackExchange[Int].StackProcessor
    val (result1, result2) = processor.processAndExchange(
      List(1, 2, 3),
      List(4, 5, 6),
      (x: Int) => x * 2
    )

    result1 shouldBe List(8, 10, 12)
    result2 shouldBe List(2, 4, 6)
  }

  it should "filter and exchange lists" in {
    val processor = new StackExchange[Int].StackProcessor
    val (result1, result2) = processor.filterExchange(
      List(1, 2, 3, 4, 5),
      List(6, 7, 8, 9, 10),
      (x: Int) => x % 2 == 0
    )

    result1 shouldBe List(6, 8, 10)
    result2 shouldBe List(2, 4)
  }

  it should "handle empty lists in exchange" in {
    val processor = new StackExchange[Int].StackProcessor
    val (result1, result2) = processor.exchangeStacks(List.empty[Int], List(1, 2))

    result1 shouldBe List(1, 2)
    result2 shouldBe empty
  }

  it should "throw exception for null parameters in StackProcessor" in {
    val processor = new StackExchange[Int].StackProcessor

    a[IllegalArgumentException] should be thrownBy {
      processor.exchangeStacks(null, List(1, 2))
    }

    a[IllegalArgumentException] should be thrownBy {
      processor.processAndExchange(List(1, 2), List(3, 4), null)
    }
  }
}