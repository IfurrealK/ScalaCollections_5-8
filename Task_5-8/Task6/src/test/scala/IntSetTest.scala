import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class IntSetTest extends AnyFlatSpec with Matchers {

  "IntSet" should "initialize as empty set" in {
    val set = new IntSet()
    set.isEmpty shouldBe true
    set.size shouldBe 0
  }

  it should "add elements correctly" in {
    val set = new IntSet()
    set.add(1)
    set.add(2)
    set.add(3)

    set.size shouldBe 3
    set.contains(1) shouldBe true
    set.contains(2) shouldBe true
    set.contains(3) shouldBe true
    set.contains(4) shouldBe false
  }

  it should "not add duplicate elements" in {
    val set = new IntSet()
    set.add(1)
    set.add(1)
    set.add(1)

    set.size shouldBe 1
    set.getElements shouldBe Set(1)
  }

  it should "add multiple elements at once" in {
    val set = new IntSet()
    set.addAll(List(1, 2, 3, 4, 5))

    set.size shouldBe 5
    set.getElements shouldBe Set(1, 2, 3, 4, 5)
  }

  "IntSet intersection" should "return common elements" in {
    val set1 = new IntSet()
    set1.addAll(Set(1, 2, 3, 4, 5))

    val set2 = new IntSet()
    set2.addAll(Set(3, 4, 5, 6, 7))

    val intersection = set1.intersection(set2)

    intersection.getElements shouldBe Set(3, 4, 5)
    intersection.size shouldBe 3
  }

  it should "return empty set for disjoint sets" in {
    val set1 = new IntSet()
    set1.addAll(Set(1, 2, 3))

    val set2 = new IntSet()
    set2.addAll(Set(4, 5, 6))

    val intersection = set1.intersection(set2)

    intersection.isEmpty shouldBe true
  }

  "IntSet union" should "combine elements from both sets" in {
    val set1 = new IntSet()
    set1.addAll(Set(1, 2, 3))

    val set2 = new IntSet()
    set2.addAll(Set(3, 4, 5))

    val union = set1.union(set2)

    union.getElements shouldBe Set(1, 2, 3, 4, 5)
    union.size shouldBe 5
  }

  it should "handle empty sets in union" in {
    val set1 = new IntSet()
    set1.addAll(Set(1, 2, 3))

    val set2 = new IntSet()

    val union = set1.union(set2)

    union.getElements shouldBe Set(1, 2, 3)
  }

  "IntSet difference" should "return elements only in first set" in {
    val set1 = new IntSet()
    set1.addAll(Set(1, 2, 3, 4, 5))

    val set2 = new IntSet()
    set2.addAll(Set(3, 4, 5, 6, 7))

    val difference = set1.difference(set2)

    difference.getElements shouldBe Set(1, 2)
    difference.size shouldBe 2
  }

  "IntSet symmetricDifference" should "return elements in either set but not both" in {
    val set1 = new IntSet()
    set1.addAll(Set(1, 2, 3, 4))

    val set2 = new IntSet()
    set2.addAll(Set(3, 4, 5, 6))

    val symDiff = set1.symmetricDifference(set2)

    symDiff.getElements shouldBe Set(1, 2, 5, 6)
    symDiff.size shouldBe 4
  }

  "IntSet subset/superset" should "correctly identify subset relations" in {
    val set1 = new IntSet()
    set1.addAll(Set(1, 2, 3))

    val set2 = new IntSet()
    set2.addAll(Set(1, 2, 3, 4, 5))

    set1.isSubsetOf(set2) shouldBe true
    set2.isSupersetOf(set1) shouldBe true
    set1.isSupersetOf(set2) shouldBe false
  }

  it should "consider equal sets as subsets of each other" in {
    val set1 = new IntSet()
    set1.addAll(Set(1, 2, 3))

    val set2 = new IntSet()
    set2.addAll(Set(1, 2, 3))

    set1.isSubsetOf(set2) shouldBe true
    set2.isSubsetOf(set1) shouldBe true
  }

  "SetOperations" should "compute intersection of multiple sets" in {
    val set1 = new IntSet()
    set1.addAll(Set(1, 2, 3, 4, 5))

    val set2 = new IntSet()
    set2.addAll(Set(2, 3, 4, 6, 7))

    val set3 = new IntSet()
    set3.addAll(Set(3, 4, 5, 8, 9))

    val intersection = IntSet.SetOperations.intersectionAll(set1, set2, set3)

    intersection.getElements shouldBe Set(3, 4)
  }

  it should "compute union of multiple sets" in {
    val set1 = new IntSet()
    set1.addAll(Set(1, 2, 3))

    val set2 = new IntSet()
    set2.addAll(Set(3, 4, 5))

    val set3 = new IntSet()
    set3.addAll(Set(5, 6, 7))

    val union = IntSet.SetOperations.unionAll(set1, set2, set3)

    union.getElements shouldBe Set(1, 2, 3, 4, 5, 6, 7)
  }

  it should "create set from range" in {
    val set = IntSet.SetOperations.fromRange(1, 5)

    set.getElements shouldBe Set(1, 2, 3, 4, 5)
    set.size shouldBe 5
  }

  it should "create set from sequence" in {
    val set = IntSet.SetOperations.fromSequence(List(1, 2, 2, 3, 3, 3))

    set.getElements shouldBe Set(1, 2, 3)
    set.size shouldBe 3
  }

  "IntSet complex operations" should "work correctly in chain" in {
    val setA = new IntSet()
    setA.addAll(Set(1, 2, 3, 4, 5))

    val setB = new IntSet()
    setB.addAll(Set(4, 5, 6, 7, 8))

    val setC = new IntSet()
    setC.addAll(Set(5, 6, 9, 10))

    // (A ∩ B) ∪ C
    val intersectionAB = setA.intersection(setB) // {4, 5}
    val unionWithC = intersectionAB.union(setC)  // {4, 5, 6, 9, 10}

    unionWithC.getElements shouldBe Set(4, 5, 6, 9, 10)
  }

  it should "throw exception for null parameters" in {
    val set = new IntSet()

    an[IllegalArgumentException] should be thrownBy {
      set.addAll(null)
    }

    an[IllegalArgumentException] should be thrownBy {
      set.intersection(null)
    }

    an[IllegalArgumentException] should be thrownBy {
      set.union(null)
    }
  }

  it should "throw exception for invalid range" in {
    an[IllegalArgumentException] should be thrownBy {
      IntSet.SetOperations.fromRange(5, 1)
    }
  }
}