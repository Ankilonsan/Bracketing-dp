/** Import is for readLine so that we can write input directly to the program */
import scala.io.StdIn

object Brack{
	// Maximum length of word so we can define our arrays for dynamic programming
	val MAXWORD = 30

	// Map letters A, B, C to integers 0, 1, 2
  def LetterToInt(a: Char) : Int = {
		if(a == 'A' || a == 'B' || a == 'C'){
			return (a.toInt - 'A'.toInt);
		} else{
			println("Please only Letters from A,B,C.")
			sys.exit
		}
	}

  // The op table defines the binary operation: op(x)(y) gives the result of combining x and y
  val op = Array.ofDim[Int](3,3)
  op(0)(0) = 1; op(0)(1) = 1; op(0)(2) = 0
	op(1)(0) = 2; op(1)(1) = 1; op(1)(2) = 0
	op(2)(0) = 0; op(2)(1) = 2; op(2)(2) = 2

  /** Read file into array (discarding the EOF character) */
  def readFile(fname: String) : Array[Char] =
    scala.io.Source.fromFile(fname).toArray.init



	// TASK 1
	// PossibleRec — recursive check of whether substring w(i..j) can be bracketed to produce z
	// Complexity: O(7^n) in the worst case (each call fans out up to 7 sub-problems)
	// Benchmark: AAAAAAAAAAAA took ~8s; for short inputs it is acceptably fast

	def PossibleRec(w: Array[Int], i: Int, j: Int, z:Int): Boolean = {
		// Base case: single character — check if it equals the target
		if (j - 1 == i) {
			return (z == w(i))
		}
		else {
			// Try every split point k and every (x, y) pair that combines to z
			for (k <- i+1 until j) {
				for (x <- 0 until 3) {
					for (y <- 0 until 3) {
						if (op(x)(y) == z) {
							if (PossibleRec(w, i, k, x) && PossibleRec(w, k, j, y)) {
								return true
							}
						}
					}
				}
			}
			return false
		}
	}


	// TASK 2
	// NumberRec — counts how many distinct bracketings of w(i..j) produce z
	// Complexity: related to the Catalan numbers; grows as O(7^n) empirically
	// Benchmark: AAAAAAAAAAAA took ~79s; impractical for long inputs

	def NumberRec(w: Array[Int], i: Int, j: Int, z:Int): Int = {
		var total = 0
		if (j - 1 == i) {
			if (z == w(i)) return 1 else return 0
		}
		else {
			for (k <- i+1 until j) {
				for (x <- 0 until 3) {
					for (y <- 0 until 3) {
						if (op(x)(y) == z) {
							total += NumberRec(w, i, k, x) * NumberRec(w, k, j, y)
						}
					}
				}
			}
			return total
		}
	}


	// Binary tree used for printing example bracketings (optional Task 7)
	abstract class BinaryTree
	case class Node (left : BinaryTree, right : BinaryTree) extends BinaryTree
	case class Leaf (value : Char) extends BinaryTree

	def print_tree(t : BinaryTree) {
		//TODO(optional)
	}

	// TASK 4 / 5 / 6
	// DP tables: poss(i)(j)(z) = can w(i..j) bracket to z?
	//             ways(i)(j)(z) = how many ways?
	// Filling these bottom-up reduces complexity from O(7^n) to O(n^3).
	var poss = Array.ofDim[Boolean](MAXWORD, MAXWORD, 3)
	var ways = Array.ofDim[Int](MAXWORD, MAXWORD, 3)
	var exp  = Array.ofDim[BinaryTree](MAXWORD, MAXWORD, 3)


	def TabulatePoss(w: Array[Int], n: Int): Unit = {
		// Base case: single-character substrings
		for (i <- 0 until n) {
			for (value <- 0 to 3) {
				if (w(i) == value) { poss(i)(i+1)(value) = true }
			}
		}
		// Fill by increasing substring length k
		for (k <- 1 until n) {
			for (i <- 0 until n-k) {
				for (p <- 1 until k+1) {
					for (value <- 0 until 3) {
						for (x <- 0 until 3) {
							for (y <- 0 until 3) {
								if (op(x)(y) == value) {
									if (poss(i)(i+p)(x) && poss(i+p)(i+k+1)(y)) {
										poss(i)(i+k+1)(value) = true
									}
								}
							}
						}
					}
				}
			}
		}
	}

	def TabulateWays(w: Array[Int], n: Int): Unit = {
		// Base case: single-character substrings
		for (i <- 0 until n) {
			for (value <- 0 to 3) {
				if (w(i) == value) { ways(i)(i+1)(value) = 1 }
			}
		}
		// Fill by increasing substring length — each entry sums over all valid split points
		// Note: counts can overflow Int for n > ~20 (Catalan-number growth)
		for (k <- 1 until n) {
			for (i <- 0 until n-k) {
				for (p <- 1 until k+1) {
					for (value <- 0 until 3) {
						for (x <- 0 until 3) {
							for (y <- 0 until 3) {
								if (op(x)(y) == value) {
									ways(i)(i+k+1)(value) += (ways(i)(i+p)(x) * ways(i+p)(i+k+1)(y))
								}
							}
						}
					}
				}
			}
		}
	}


/** The main method selects which piece of functionality to run */
  def main(args: Array[String]) = {

    val errString =
      "Usage: scala Brack -PossibleRec [file]\n"+
      "     | scala Brack -NumberRec [file]\n"+
      "     | scala Brack -Tabulate [file]\n"

		if (args.length > 2){
			println(errString)
			sys.exit
		}

    def getPlain(pos: Int) =
      if(args.length==pos+1) readFile(args(pos)) else StdIn.readLine.toArray

    def checkNumArgs(n: Int) = if(args.length<n){println(errString); sys.exit}

    checkNumArgs(1)
		val plain = getPlain(1)
    val command = args(0)

		val len = plain.length
		var plainInt = new Array[Int](len)
		if (len > MAXWORD){
			println("Word Too Long! Change MAXWORD")
			sys.exit;
		} else {
    	for (i <- 0 until len){
				plainInt(i) = LetterToInt(plain(i))
			}
		}

    if(command=="-PossibleRec"){
		println("Bracketing values for "+ plain.mkString(""))
		for(i<-0 to 2){
			if(PossibleRec(plainInt, 0, len, i)){
				println(('A'.toInt + i).toChar + " is Possible");
			}
			else{
				println(('A'.toInt + i).toChar + " is not Possible");
			}
		}
    }
    else if(command=="-NumberRec"){
		var z: Int = 0
		println("Bracketing values for "+ plain.mkString(""))
		for(i<-0 to 2){
			z = NumberRec(plainInt, 0, len, i)
			if(z == 1){
				printf(('A'.toInt + i).toChar+ " can be achieved in %d way\n", z)
			}
			else{
				printf(('A'.toInt + i).toChar+ " can be achieved in %d ways\n", z)
			}
		}
    }
    else if(command=="-TabulateWays"){
		TabulateWays(plainInt,len)
		println("Bracketing values for "+ plain.mkString(""))
		for(v<-0 to 2){
		var z: Int = ways(0)(len)(v)
			if(z==0){
			println(('A'.toInt + v).toChar+ " cannot be achieved")
			}
			else if(z==1){
				printf(('A'.toInt + v).toChar+ " can be achieved %d way\n", z)
				printf("For example:")
				print_tree(exp(0)(len)(v))
				printf("\n")
			}
			else if (z > 1){
				printf(('A'.toInt + v).toChar+ " can be achieved %d ways\n", z)
				printf("For example:")
				print_tree(exp(0)(len)(v))
				printf("\n")
			}
			else if (z < 0) {
				println(('A'.toInt + v).toChar + " can be achieved in too many ways")
			}
		}
    }
	    else if(command=="-TabulatePoss"){
			TabulatePoss(plainInt,len)
			println("Bracketing values for "+ plain.mkString(""))
			for(v<-0 to 2){
				var z: Boolean = poss(0)(len)(v)
				if (!z) {
					println(('A'.toInt + v).toChar+ " cannot be achieved")
				}
				else {
					println(('A'.toInt + v).toChar+ " can be achieved")
				}
			}
		}
    	else println(errString)
    }
}
