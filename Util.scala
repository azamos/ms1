import scala.annotation.tailrec

object Util {

	// max

  def max[A](list: List[A], comp: (A, A ) => Int): A = {
    @tailrec
    def help(leftover: List[A], curr: A): A = leftover match {
      case Nil=> curr
      case head::tail=> help(tail,if (comp(head,curr) > 0) head else curr)
    }
    help(list.tail,list.head)
  }
	// map
  def map[A,B,C](list: List[A],mapper1: A=>B, mapper2: B=>C ): List[C] = list match {
    case Nil =>Nil
    case head :: tail => mapper2(mapper1(head)) :: map(tail,mapper1,mapper2)
  }

	// isSorted
  @tailrec
  def isSorted[A](list:List[A], f:(A,A)=>Boolean):Boolean = list match {
    case Nil => true
    case head::Nil => true
    case first::second::tail =>
      if (f(first,second)) isSorted(second::tail,f)
      else false
  }


	// probs
  def probs(xs:Array[Double]): Array[Double] = {
    val totals = xs.groupBy(identity)
    xs.map(d=>totals(d).length.toDouble/xs.length)
  }

	// entropy
  def entropy(xs:Array[Double]):Double = {
    val uniques = xs.groupBy(identity).values.map(_.length.toDouble/xs.length)
    -uniques.map(p=>p*math.log(p)/math.log(2)).sum
  }

	// mu
  def mu(xs:Array[Double]):Double = {
    val counts = xs.groupBy(identity)
    counts.map { case (value, occurrences) =>
      value * (occurrences.length.toDouble / xs.length)
    }.sum
  }

	// variance
  // variance - using unique values and their probabilities
  def variance(xs:Array[Double]):Double = {
    val mean = mu(xs)
    val counts = xs.groupBy(identity)
    counts.map { case (value, occurrences) =>
      (value - mean) * (value - mean) * (occurrences.length.toDouble / xs.length)
    }.sum
  }

	// zscore
  def zscore(xs:Array[Double],x:Double):Double = (x-mu(xs))/math.sqrt(variance(xs))

	// cov
  def cov(xs:Array[Double],ys:Array[Double]): Double = {
//    val eX = mu(xs)
//    val eY = mu(ys)
    val eX = xs.sum/xs.length
    val eY = ys.sum/ys.length
    val len = xs.length
    xs.zip(ys).map { case (x, y) => (x - eX) * (y - eY) }.sum / (if (len > 1) len - 1 else 1)
  }

  def sampleVariance(xs: Array[Double]): Double = {
    val mean = xs.sum / xs.length
    xs.map(x => (x - mean) * (x - mean)).sum / (xs.length - 1)
  }
	// pearson
  def pearson(xs: Array[Double],ys: Array[Double]): Double = {
    cov(xs,ys)/(math.sqrt(sampleVariance(xs))*math.sqrt(sampleVariance(ys)))
  }
}
