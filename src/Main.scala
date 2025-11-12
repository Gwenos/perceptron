import java.io.FileWriter
import scala.math.sin
import scala.util.Random
import scala.{Array => A}

case class X( value_ : Array[Double])
case class Y( value_ : Array[Double])

object Main{
	def main(args: A[String]): Unit = {

		val AND_data :List[(X, Y)] =
			(X(A(1.0, 0.0)), Y(A(0.0))) ::
			(X(A(1.0, 1.0)), Y(A(1.0))) ::
			(X(A(0.0, 1.0)), Y(A(0.0))) ::
			(X(A(0.0, 0.0)), Y(A(0.0))) :: Nil

		val OR_data :List[(X, Y)] =
			(X(A(1.0, 0.0)), Y(A(1.0))) ::
			(X(A(1.0, 1.0)), Y(A(1.0))) ::
			(X(A(0.0, 1.0)), Y(A(1.0))) ::
			(X(A(0.0, 0.0)), Y(A(0.0))) :: Nil

		val XOR_data :List[(X, Y)] =
			(X(A(1.0, 0.0)), Y(A(1.0))) ::
			(X(A(1.0, 1.0)), Y(A(0.0))) ::
			(X(A(0.0, 1.0)), Y(A(1.0))) ::
			(X(A(0.0, 0.0)), Y(A(0.0))) :: Nil


		var current_data :List[(X, Y)] = XOR_data

		args match {
			case Array("and") => current_data = AND_data
			case Array("or") => current_data = OR_data
			case Array("xor") => current_data = XOR_data
			case _ => current_data = AND_data
		}

		val network :Network = new Network(2, 2, 1)

		val file: FileWriter = new java.io.FileWriter("error.dat")
		for(i <- 0 until 10000){
			// ========== LEARNING ==========
			current_data = Random.shuffle(current_data)
			for(data <- current_data){
				data match {
					case (in, out) => network.backPropagation(in.value_, out.value_)
				}
			}

			// ========== GNUPLOT ==========
			var er :Double = 0.0
			for(data <- current_data){
				data match {
					case (in, out) => er += network.squared_error(network.output(in.value_), out.value_).head
				}
			}
			er /= current_data.length
			file.write(s"$i $er\n")
		}
		file.close()


		// ========== RESULT ==========
		for(data <- current_data){
			println(data._1.value_.mkString(", ") +
				" --> " + network.output(data._1.value_).mkString(", "))
		}
	}
}