import scala.collection.mutable.ArrayBuffer
import scala.annotation.tailrec
import scala.collection.immutable.List

def applyTwice(f: Int => Int, x: Int): Int =
  f(f(x))

def testApplyTwice(): Unit =
  val double = (x: Int) => x * 2
  val square = (x: Int) => x * x
  val addThree = (x: Int) => x + 3

  println(applyTwice(double, 5)) // 20
  println(applyTwice(square, 3)) // 81
  println(applyTwice(addThree, 2)) // 8

def createMultiplier(n: Int): Int => Int =
  (x: Int) => x * n

def runCreateMultiplier():Unit=
  val double= createMultiplier(2)
  val triple = createMultiplier(3)
  val timesFive=createMultiplier(5)

  println(double(10))
  println(triple(10))
  println(timesFive(10))

def squareList(numbers:List[Int]):List[Int]=
  numbers.map(x=>x*x)

def runSquareList():Unit=
  val number11=List(40,66,23,12,25)
  val result14=println(squareList(number11))
  println(result14)

def createMultiplierRec(n:Int):Int=>Int = // bunu eklediğimiz +4 e mesela  bi +4 daha eklemek için yaparız
  (x:Int)=> //Bir Int parametre al ve sağındaki ifadeyi geri döndür.
    @tailrec
    def loop(count:Int,acc:Int):Int= //kaç kere toplama yapmamız lazım ona bakar ve acc birikmiş toplam
      if count==0 then acc
      else
        loop(count -1,acc + x) //her toplama yaptığında count ı bir azalt acc+x te birikmiş toplama ekle
    loop(n, 0)  // n kaç kere toplama yapılacak 0 da başlangıçta toplam sıfır

def runCreateMultiplierRec():Unit=
  val triple = createMultiplier(3)
  val timesFive=createMultiplier(5)
  val zeroTimes = createMultiplierRec(0)

  println(triple(4))
  println(timesFive(6))
  println(zeroTimes(7))

def compose(f:Int => Int, g:Int =>Int):Int=> Int =
  (x:Int)=>g(f(x))

def runCompose():Unit=
  val addOne = (x: Int) => x + 1
  val double = (x: Int) => x * 2
  val square = (x: Int) => x * x

  val addThenDouble = compose(addOne, double)
  val doubleThenSquare = compose(double, square)
  val addThenSquare = compose(addOne, square)

  println(addThenDouble(5))    // (5 + 1) * 2 = 12
  println(doubleThenSquare(3)) // (3 * 2)^2 = 36
  println(addThenSquare(4))    // (4 + 1)^2 = 25

def splitAtPivot(xs:List[Int],p:Int=>Boolean):(List[Int],List[Int])=
  @tailrec
  def loop(rem: List[Int], accPrefixRev: List[Int]): (List[Int], List[Int]) =
    rem match
      case Nil =>
        // pivot hiç bulunmazsa: tümü prefix, ikinci liste boş
        (accPrefixRev.reverse, Nil)
      case h :: t =>
        if p(h) then
          // pivotu bulduk: birinci liste (acc tersini düzelt), ikinci liste pivot dahil kalan
          (accPrefixRev.reverse, rem)
        else
          // henüz pivot yok: h'yi prefix'e ekle (başına koyarak O(1)), devam et
          loop(t, h :: accPrefixRev)

  loop(xs, Nil)

def testSplit(): Unit =
  val isEven: Int => Boolean = _ % 2 == 0

  println(splitAtPivot(List(1, 3, 5, 6, 7), isEven)) // (List(1, 3, 5), List(6, 7))
  println(splitAtPivot(List(2, 3, 4), isEven)) // (List(),            List(2, 3, 4))
  println(splitAtPivot(List(1, 3, 5), isEven)) // (List(1, 3, 5),     List())


@main
def main(): Unit = {
  println("Hello world!")

    testApplyTwice()

  runCreateMultiplier()

  runSquareList()

  runCreateMultiplierRec()

  runCompose()

  testSplit()
}

