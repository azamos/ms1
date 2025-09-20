class Line(ps:Array[Point]) {

	// read only values a and b
  val X = ps.map(P=>P.x)
  val Y = ps.map(P=>P.y)

  val a = Util.cov(X,Y)/Util.sampleVariance(X)
  val b = Util.mu(Y)-a*Util.mu(X)
	// f
  def f(x:Double):Double = a*x+b
	// dist
  def dist(p:Point):Double = math.abs(f(p.x)-p.y)
}
