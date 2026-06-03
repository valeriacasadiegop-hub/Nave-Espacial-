Algoritmo NaveEspacial
	
	Definir NombrePiloto,NombreNave, FechaLanzamiento,HoraLanzamiento Como Caracter
	Definir velocidad,combustible,escudos Como Real 
	Definir VelocidadFinal,masa, FactorMotor Como Real
	Definir CombustibleRestante,empujeMaximo,PotenciaMotor Como Real
	Definir angulo, posX, posY, distancia Como Real
	Definir orbita Como Entero
	Definir residuoOrbita Como Entero
	Definir AnguloRetorno Como Real
	Definir posMeteorito Como Entero
	Definir danio Como Real
	Definir reporte,velocidadTexto,combustibleTexto,anioLanzamiento,horacierre,mesLanzamiento Como Caracter
	Definir masaVerificada Como Real
	
	
	
	Escribir "DATOS DE LA MISION"
	
	
	Escribir "ingrese nombre del piloto"
	Leer NombrePiloto
	Si Longitud(NombrePiloto)= 0 Entonces
		Escribir "Error: debes ingresar un nombre"
	SiNo
		NombrePiloto<-Mayusculas(NombrePiloto)
	 
	Fin Si
	
	

	Escribir "ingrese el nombre del nave"
	Leer NombreNave
	NombreNave<-Minusculas(NombreNave)

	combustible<-10000
	velocidad<-0
	escudos<-100
	
	FechaLanzamiento<-ConvertirATexto(FechaActual())
	HoraLanzamiento <- ConvertirATexto(HoraActual())
	Escribir "la fecha del lanzamiennto es", FechaLanzamiento
	Escribir "la hora del lanzamiento es", HoraLanzamiento
	
	
	Escribir "MOTOR DE LA NAVE"
	
	
	Escribir "ingrese la masa de la nave (toneladas)"
	Leer masa 
	Escribir "ingrese el factor motor (1a5)"
	Leer FactorMotor
	
	PotenciaMotor<-masa^FactorMotor
	VelocidadFinal<-redon(PotenciaMotor*0.5)
	
	Escribir "la velocidad alcanzada: ", VelocidadFinal,"km/s"
	CombustibleRestante<-combustible - redon(ln(VelocidadFinal)* masa)
	
	Escribir " el combustible restante : ", trunc(CombustibleRestante),"litros"
	
	
	Si CombustibleRestante<=20000 Entonces
		Escribir "ADVERTENCIA, combustible bajo"
	Fin Si
	
	Si VelocidadFinal>=5000 Entonces
		Escribir "ADVERTENCIA, velocidad critica"
	Fin Si
	
	Si CombustibleRestante>0 y VelocidadFinal>0 Entonces
		Escribir " Motor funcionando con normalidad"
	SiNo
		Escribir "ALERTA : fallo en el motor "
		
	Fin Si
	
	empujeMaximo<-redon(exp(FactorMotor)*Euler)
	Escribir "empuje maximo calculado :" , empujeMaximo
	
	
	Escribir "TRAYECTORIA ORBITAL"

	Escribir "ingrese el angulo de trayectoria (0 a 360)"
	Leer angulo
	
	posX<-redon(VelocidadFinal*cos(angulo))
	posY<-redon(VelocidadFinal*sen(angulo))
	
	Escribir "Posicion X:", posX, "km"
	Escribir "Posicion Y:", posY, "km"
	
	distancia<-raiz((posX^2) + (posY^2))
	Escribir "la distancia desde la base es:" , redon(distancia), "km"
	
	Escribir "Circuferencia Orbital :" ,redon(2*PI*distancia) , "km"
	
	AnguloRetorno<-atan(posY/posX)
	Escribir "el angulo de retorno es:", redon(AnguloRetorno), "grados"
	
	Escribir "ingresar el numero de orbitas completadas"
	Leer orbita
	residuoOrbita<-orbita MOD 2
	Si  residuoOrbita = 0 Entonces
		Escribir "Orbita par:sistemas en equilibrio"
	 
	SiNo
		Escribir "orbita impar:ajuste de trayectoria necesario"
	Fin Si
	
	Escribir "Desviacion de ruta calculada",abs(posX - posY), "km"
	
	Escribir "Angulos de entrada atmosferica:", redon(tan(angulo)) , "grados"
	AnguloRetorno <- atan(posY / posX)
	Escribir "Angulo de retorno calculado con atan:", redon(AnguloRetorno), "grados"
	
	Escribir "corrrecion vertical" ,  redon(asen(posY/distancia)),"grados"
	Escribir "correcion horizontal" , redon(acos(posX/distancia)) ,"grados"
	
	
	
	Escribir "ALERTA DE METEORITOS"
	
	
	
	
	posMeteorito<-Azar(100)
	danio<-Aleatorio(5,30)
	Escribir "meteorito detectado" , posMeteorito
	Escribir "Daño potencial: " ,redon(danio)
	
	Si posMeteorito <20 o posMeteorito >80 Entonces
		Escribir " ZONA DE PELIGRO :impacto inminente"
		escudos<-escudos - danio
	SiNo
		Escribir "Meteorito esquivado con exito"
	Fin Si
	
	Si No (escudos >0) Entonces 
		Escribir " ESTADO CRITICO : escudos destruidos , mision en peligro "
	SiNo
		Escribir " escudos operativos :" , redon(escudos),"%"
	 
	Fin Si
	Si escudos >0 y CombustibleRestante >0 y VelocidadFinal > 0 Entonces
		Escribir "Nave en condiciones de seguir la mision"
	SiNo
		Escribir "NAVE COMPROMETIDA , revisar sistemas"
	Fin Si
	
	
	
	Escribir "RESPORTE FINAL DE LA MISION" 
	
	
	anioLanzamiento<-SubCadena(FechaLanzamiento,1,4)
	Escribir "Año de la mision", anioLanzamiento
	mesLanzamiento <- SubCadena(FechaLanzamiento, 6, 7)
	Escribir "Mes de la mision:", mesLanzamiento
	horacierre<-ConvertirATexto(HoraActual())
	Escribir "Hora de cierre de la mision:", horacierre
	
	velocidadTexto<-ConvertirATexto(VelocidadFinal)
	combustibleTexto<-ConvertirATexto(trunc(CombustibleRestante))
	masaVerificada <- ConvertirANumero(ConvertirATexto(masa))
	Escribir "Verificacion de masa:", masaVerificada, "ton"
	
	
	reporte<-Concatenar("Piloto:" ,NombrePiloto)
	reporte<-Concatenar(reporte, " Nave" )
	reporte<-Concatenar(reporte, NombreNave )
	reporte<-Concatenar(reporte, "velocidad" )
	reporte<-Concatenar(reporte, velocidadTexto )
	reporte<-Concatenar(reporte, " km/s , combustible" )
	reporte<-Concatenar(reporte, combustibleTexto )
	reporte<-Concatenar(reporte, " litros " )
	Escribir reporte 
	
	
	Escribir " FIN DE LA MISION , FELICIDADES"
	
	
FinAlgoritmo
