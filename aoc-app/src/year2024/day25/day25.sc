val lock = List(0, 5, 3, 4, 3)
val key = List(3, 0, 2, 0, 1)

assert(lock.zip(key).forall((a, b) => a + b <= 5))
