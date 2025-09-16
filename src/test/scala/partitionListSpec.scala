import org.scalatest.funsuite.AnyFunSuite

class partitionListSpec extends AnyFunSuite:

  def fromList(xs: List[Int]): ListNode =
    if xs.isEmpty then null
    else
      val head = new ListNode(xs.head)
      var curr = head
      for x <- xs.tail do
        curr.next = new ListNode(x)
        curr = curr.next
      head

  def toList(node: ListNode): List[Int] =
    var out = List.empty[Int]
    var curr = node
    while curr != null do
      out = out :+ curr.value
      curr = curr.next
    out

  test("Partition with mixed values") {
    val input = fromList(List(1,4,3,2,5,2))
    val result = partitionList.partition(input, 3)
    assert(toList(result) == List(1,2,2,4,3,5))
  }

  test("Partition when all less than x") {
    val input = fromList(List(1,2,2))
    val result = partitionList.partition(input, 3)
    assert(toList(result) == List(1,2,2))
  }

  test("Partition when all greater or equal to x") {
    val input = fromList(List(4,5,6))
    val result = partitionList.partition(input, 3)
    assert(toList(result) == List(4,5,6))
  }

  test("Partition with empty list") {
    val input = fromList(List())
    val result = partitionList.partition(input, 0)
    assert(result == null)
  }

  test("Partition keeps original relative order") {
    val input = fromList(List(3,1,2,3,4,2))
    val result = partitionList.partition(input, 3)
    assert(toList(result) == List(1, 2, 2, 3, 3, 4))
  }
