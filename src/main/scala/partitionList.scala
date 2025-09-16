class ListNode(var value: Int = 0, var next: ListNode = null)

object partitionList {
  def partition(head: ListNode, x: Int): ListNode = {
    var beforeHead: ListNode = new ListNode(0)
    var before: ListNode = beforeHead
    var afterHead: ListNode = new ListNode(0)
    var after: ListNode = afterHead
    var current: ListNode = head

    while (current != null) {
      if (current.value < x) {
        before.next = current
        before = before.next
      } else {
        after.next = current
        after = after.next
      }
      current = current.next
    }

    after.next = null
    before.next = afterHead.next
    beforeHead.next
  }
}