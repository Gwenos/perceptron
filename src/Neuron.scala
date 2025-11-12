import scala.math.exp
import scala.util.Random
import scala.{Array => A, Double => D}
/*
	size_ : nombre de poid du neurone
 */
class Neuron(size_ :Int) {
	//==========ATTRIBUTS LOCAUX==========
	val weights :A[D] = A.fill(size_)(Random.nextDouble() * Math.sqrt(2.0 / size_))
	var biais: D = 1.0

	//==========FONCTION DE TRANSFERT==========
	def f(x_ :D) :D = 1 / (1 + exp(-x_))
	def fp(x_ :D) :D = f(x_) * (1 - f(x_))

	def tah(x_ :D) :D = (exp(x_) - exp(-x_)) / (exp(x_) + exp(-x_))
	def tahp(x_ :D) :D = (1+tah(x_))*(1-tah(x_))

	//==========ACTIVATION==========
	def output(input_ :A[D]) :D = {
		require(input_.length == weights.length, s"<Neuron> Error of sizes, ${input_.length} != ${weights.length}")
		f(input_.zip(weights).map(e =>e._1 * e._2).sum + biais)
	}

	//==========ACCES ET MODIFICATION DES POIDS==========
	def apply(i_ :Int) : D = weights(i_)
	def update(index_ :Int, value_ :D) :Unit = weights(index_) = value_

	//==========REPRESENTATION VISUELLE D'UN NEURONNE==========
	override def toString: String = {
		"- - - NEURON : w0=" + Console.YELLOW + biais + Console.RESET + ", " +
			weights.indices.map(e => s"w${e+1}=${Console.GREEN}${weights(e)}${Console.RESET}").mkString(", ")
	}
}