import scala.math.pow
import scala.util.Random
import scala.{Array => A, Double => D}

/*
	neuronPerLayers_ : nombre de neurone pour chaque couche
 */
class Network(neuronPerLayers_ :Int*) {

	val layers :A[Layer] = A.tabulate(neuronPerLayers_.length)( i =>
		new Layer(neuronPerLayers_(i), if (i==0) 1 else neuronPerLayers_(i-1))
	)

	//==========ERREURS==========
	def squared_error(observed_ :A[D], wished_ :A[D]): A[D] = {
		require(observed_.length == wished_.length, "<Error in Network> observed and wished size aren't the same")
		observed_.zip(wished_).map(e => pow(e._1-e._2, 2))
	}

	def error(observed_ :D, wished_ :D): D = {
		2 * (observed_ - wished_)
	}

	//==========ACTIVATIONS==========
	def output(inputs_ :A[D]) :A[D] = {
		var outLayer = A[D]()
		for(i <- layers.indices){
			if (i==0){//couche d'entrée
				var outNeuron :A[D] = A()
				for(j <- layers(i).neurons.indices){
					outNeuron = outNeuron :+ layers(i)(j).output(A(inputs_(j)))
				}
				outLayer = outNeuron
			}else{//couche caché
				var outNeuron :A[D] = A()
				for(j <- layers(i).neurons.indices){
					outNeuron = outNeuron :+ layers(i)(j).output(outLayer)
				}
				outLayer = outNeuron
			}
		}
		outLayer
	}

	//==========SORTIE A LA COUCHE N==========
	def outputOf(inputs_ :A[D], n_ :Int) :A[D] = {
		require( n_ <= neuronPerLayers_.length, "<Error in Network> index isn't in layers")
		val n :Int = if (n_ <0) 0 else n_
		var hiddenLayerInput :A[D] = inputs_.clone()
		for(i <- 0 until n){
			if (i==0){//couche d'entrée
				var outNeuron :A[D] = A()
				for(j <- layers(0).neurons.indices){
					outNeuron = outNeuron :+ layers(0)(j).output(A(inputs_(j)))
				}
				hiddenLayerInput = outNeuron
			}else{//couche caché
				var outNeuron :A[D] = A()
				for(j <- layers(i).neurons.indices){
					outNeuron = outNeuron :+ layers(i)(j).output(hiddenLayerInput)
				}
				hiddenLayerInput = outNeuron
			}
		}
		hiddenLayerInput
	}

	/*
		inputs_ : entrée du réseaux
		wished_ : sortie souhaitée du réseau
		step_ : pas des modifications
	 */
	def backPropagation(inputs_ :A[D], wished_ :A[D], step_ :D = 0.1): Unit = {

		var outputs = A[A[D]]()	// entrée de toutes les couches + sortie final
		for (i <- layers.indices) {	// pour chaque couche
			outputs = outputs :+ outputOf(inputs_ , i)
		}
		outputs = outputs :+ output(inputs_)

		var dis :A[D] = A[D]()	// di / deltas de la couche de sortie
		for (i <- outputs.last.indices) {	// pour chaque neurone de la couche de sortie
			val di :D = error(wished_(i), outputs.last(i)) * layers.last.neurons(i).fp(outputs.last(i))	// di = 2(S-Y) * f'(Ii)
			dis = dis :+ di
		}

		var gradients :A[A[D]] = A(dis)
		for (i <- layers.length-2 to 0 by -1) {
			dis = A[D]()
			for (j <- layers(i).neurons.indices) {
				var sumDhWhi :D = 0.0
				for (k <- layers(i+1).neurons.indices) {
					sumDhWhi += gradients.head(k) * layers(i+1)(k)(j) // sum( dh * whi )
				}
				val di :D = sumDhWhi * layers(i)(j).fp(outputs(i+1)(j))	// di = sum( dh * whi ) * fp(Ii)
				dis = dis :+ di
			}
			gradients = dis +: gradients
		}

		for (i <- layers.indices; j <- layers(i).neurons.indices; k <- layers(i)(j).weights.indices) {
			layers(i)(j)(k) += step_ * gradients(i)(j) * outputs(i)(k)	//wij = wij - e(k) * di * Oj
		}
	}


	def train(data_ :List[(X, Y)], nbTrain :Int): Unit = {
		for(_ <- 0 until nbTrain){
			val data = Random.shuffle(data_)
			for(data <- data){
				data match {
					case (in, out) => backPropagation(in.value_, out.value_)
				}
			}
		}
	}

	//==========ACESSEUR DES COUCHES==========
	def apply(i_ :Int) :Layer = layers(i_)

	//==========REPRESENTATION VISUELLE DU RESEAU==========
	override def toString: String = {
		"- NETWORK" + layers.map(l => l.toString).mkString(" ")
	}
}