import scala.{Array => A, Double => D}

/*
	nbOfNeuron_ : nombre de neuron dans cette couche
	nbOfWeight_ : nombre de poids dans les neurones de cette couche
 */
class Layer(nbOfNeuron_ :Int, nbOfWeight_ :Int) {

	val neurons :A[Neuron] = A.fill(nbOfNeuron_)(new Neuron(nbOfWeight_))

	//==========ACTIVATION==========
	def output(inputs_ :A[D]) :A[D] = {
		neurons.map(n => n.output(inputs_))
	}

	//==========ACCES AUX NEURONNES==========
	def apply(i_ :Int) :Neuron = neurons(i_)

	//==========REPRESENTATIONI VISUELLE D'UNE COUCHE==========
	override def toString: String = {
		"\n- - LAYER :\n" + neurons.map(n => n.toString).mkString("\n")
	}
}
