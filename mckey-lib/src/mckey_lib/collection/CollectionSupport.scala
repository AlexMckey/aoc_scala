package mckey_lib.collection

private[collection] def foldDefined[A, B, S](
    acc: S,
    a: A,
    pf: PartialFunction[A, B]
)(f: (S, B) => S): S =
  var result = acc
  pf.runWith(b => result = f(result, b))(a)
  result
