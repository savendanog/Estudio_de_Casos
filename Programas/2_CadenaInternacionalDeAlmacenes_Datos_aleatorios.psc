// ARCHIVO 2 de PRUEBAS
// Es idéntico al archivo 1, con los siguientes cambios:
// Nota 1: Este programa MUESTRA la visualización de la Matriz A y del Vector B.
// Nota 2: Los datos del vector y la matriz SE GENERAN DE MANERA ALEATORIA.
//El propósito es hacer pruebas de escritorio más rápidas y evaluar diferentes escenarios.

// DEFINICIÓN DE FUNCIONES ANTES DEL ALGORITMO PRINCIPAL: Se crean por fuera del algoritmo principal para no saturarlo.
// Primera parte: Recolección de datos iniciales de la Matriz de empleados y el Vector de los salarios.
// PERMITE LEER LA INFORMACIÓN DE LA MATRIZ A Y EL VECTOR B
// Lectura de datos de la Matriz de 30 filas y 5 columnas. Cada fila representa un país y cada columna representa un tipo de almacen.
// La matriz almanena los datos del NUMERO DE EMPLEADOS en CADA PAÍS, POR TIPO DE ALMACÉN.
// Se usa "Por Referencia" para modificar la matriz principal que inicialmente se llena con ceros.
// La función recibe los datos "Por Referencia" de los nombres de los países y los almacenes.
Función LeerMatrizA(matriz_empleados Por Referencia,nombres_paises Por Referencia,nombres_almacenes Por Referencia)
	Definir fila, columna Como Entero
	Escribir 'Recopilación de datos de empleados en cada país por tipo de almacén'
	Para fila<-1 Hasta 30 Con Paso 1 Hacer
		Para columna<-1 Hasta 5 Con Paso 1 Hacer
			// Este bucle lee el dato ingresado por el usuario y verifica que sea igual o mayor a 0.
			// Si es diferente, no almacena el valor y solicita que el usuario ingrese nuevamente un dato correcto.
			Repetir
				//Escribir 'Ingrese el número de empleados del país ', fila, ' ', nombres_paises[fila], ', del almacén ', columna, ' ', nombres_almacenes[columna], ': 'Sin Saltar
				// Leer matriz_empleados[fila, columna]	//Datos ingresados por usuario.
				matriz_empleados[fila,columna]<-Aleatorio(17,38)
				//Escribir matriz_empleados[fila,columna] // Generación aleatoria de datos.
				Si matriz_empleados[fila,columna]<0 Entonces
					Escribir 'Error: La cantidad de empleados no puede ser negativa.'
				FinSi
			Hasta Que matriz_empleados[fila,columna]>=0
			// Escribir ""
		FinPara
	FinPara
FinFunción

// Lectura de datos del vector que almacena los SALARIOS de los empleados de cada país.
// Se asume que TODOS los empleados, de CADA PAÍS, ganan lo MISMO. Ejemplo:
// TODOS los empleados de Argentina ganan 1200 dolares, sin importar el tipo de almacén donde trabaja o el cargo que tenga.
// La Funcion Lee datos ingresados por el usuario, y recibe el nombre del país correspondiente a cada posición.
Función LeerVectorB(vector_salarios Por Referencia,nombres_paises Por Referencia)
	Definir posicion Como Entero
	Escribir 'INGRESO DE SALARIOS POR PAÍS (en USD)'
	Para posicion<-1 Hasta 30 Con Paso 1 Hacer
		Repetir
			// Escribir "Ingrese el salario mensual para el país ", posicion, " ", nombres_paises[posicion], ":"
			// Leer vector_salarios[posicion] //Datos ingresados por el usuario
			vector_salarios[posicion] <- Aleatorio(15,25)*50
			Si vector_salarios[posicion]<=0 Entonces // Generación de valores aleatorios.
				Escribir 'Error: El salario debe ser un valor real positivo.' // El salario no puede ser cero
			FinSi
		Hasta Que vector_salarios[posicion]>0
	FinPara
FinFunción

// VISUALIZACIÓN DE TODOS LOS DATOS INGRESADOS EN TABLAS
// Tabla 1. Salarios por país. Permite hacer análisis básicos.
// También permite identificar posibles anomalías.
Función ImprimirVectorSalarios(vector_salarios Por Referencia,nombres_paises Por Referencia)
	Definir posicion Como Entero
	Definir celda_pais, celda_salario Como Cadena
	Escribir '=========================================================='
	Escribir '      VECTOR B: TABLA DE SALARIOS MENSUALES POR PAÍS      '
	Escribir '=========================================================='
	Escribir '  PAÍS                  |  SALARIO (USD)           '
	Escribir '----------------------------------------------------------'
	Para posicion<-1 Hasta 30 Con Paso 1 Hacer
		// Forzamos a que la columna de países mida siempre 21 caracteres de ancho, así los datos quedan alineados.
		celda_pais <- FormatearCelda(nombres_paises[posicion],21)
		// Convertimos el salario a texto y le damos un ancho fijo
		celda_salario <- FormatearCelda(ConvertirATexto(vector_salarios[posicion]),15)
		Escribir '  ', celda_pais, ' |  $', celda_salario
	FinPara
FinFunción

// Tabla 2. Matriz de empleados por país y tipo de almacén.
Función ImprimirMatrizEmpleados(matriz_empleados Por Referencia,nombres_paises Por Referencia)
	Definir fila, columna, total_pais Como Entero
	Definir celda_pais, celda_numero Como Cadena
	Escribir ''
	Escribir '=================================================================================================='
	Escribir '                       MATRIZ A: CANTIDAD DE EMPLEADOS POR PAÍS Y ALMACÉN                         '
	Escribir '=================================================================================================='
	Escribir '  ', FormatearCelda('PAÍS',21), ' | T1(Com) | T2(Fer) | T3(Rop) | T4(Med) | T5(Dep) | TOTAL EMPL.'
	Escribir '--------------------------------------------------------------------------------------------------'
	Para fila<-1 Hasta 30 Con Paso 1 Hacer
		// Alineamos el país base a 21 espacios fijos
		celda_pais <- FormatearCelda(nombres_paises[fila],21)
		Escribir '  ', celda_pais, ' | 'Sin Saltar
		total_pais <- 0
		Para columna<-1 Hasta 5 Con Paso 1 Hacer
			// Convertimos el número de empleados a cadena y lo alineamos a 7 espacios
			celda_numero <- FormatearCelda(ConvertirATexto(matriz_empleados[fila,columna]),7)
			Escribir celda_numero, ' | 'Sin Saltar
			total_pais <- total_pais+matriz_empleados[fila,columna]
		FinPara
		Escribir FormatearCelda(ConvertirATexto(total_pais),10)Sin Saltar
		Escribir ''
	FinPara // Salto de línea limpio para avanzar al siguiente país
	Escribir '================================================================================================='
	Escribir '  * T1: Comestibles | T2: Ferretería | T3: Ropa | T4: Medicina | T5: Artículos Deportivos'
	Escribir '================================================================================================='
FinFunción

// Esta función es la que permite formatear la tabla a unos espacios fijos.
// Tenemos que el país con mayor longitud de nombre tiene 20 carácteres, por lo que se formatea
// al momento de imprimir, a una longitud de 21 carácteres todas las filas de los países.
Función texto_alineado <- FormatearCelda(texto_original,ancho_fijo)
	Definir texto_alineado Como Cadena
	Definir espacios_faltantes, i Como Entero
	texto_alineado <- texto_original
	espacios_faltantes <- ancho_fijo-Longitud(texto_original)
	// Si el texto es más corto que el ancho deseado, le sumamos espacios vacíos
	Si espacios_faltantes>0 Entonces
		Para i<-1 Hasta espacios_faltantes Con Paso 1 Hacer
			texto_alineado <- texto_alineado+' '
		FinPara
	FinSi
FinFunción

// CALCULO DE COSTOS DE NÓMINA
Función CalcularNominaPorTipo(matriz_empleados Por Referencia,vector_salarios Por Referencia,nombres_almacenes Por Referencia)
	// Definimos variables para los ciclos por país y tipo de almacén.
	// Además se usar variables que almacenan los datos del tipo de almacén con nómina más costosa y otro para la más económica.
	Definir pais, tipo, tipo_mayor, tipo_menor Como Entero
	Definir costo_actual Como Real
	Dimensionar total_nominas(5) // Más adelante se calcula una proyección de los costos, por lo que es importante calcular el costo actual.
	Dimensionar total_empleados(5) // Acumula información de las nóminas de cada tipo de almacén
	// Inicialización  en cero de los acumuladores para los 5 tipos de almacén
	Para tipo<-1 Hasta 5 Con Paso 1 Hacer // Acumula el número de empleados que hay en cada tipo de almacén
		total_nominas[tipo] <- 0
		total_empleados[tipo] <- 0
	FinPara
	// Calcula los costos acumulados cruzando la matriz y  el vector
	// Inicia tomando el primer país (Argentina) y hace las operaciones para calcular los costos de cada almacén en este país
	// Luego, hace lo mismo para cada el resto de los países y almacena los datos de acuerdo al tipo de almacén
	Para pais<-1 Hasta 30 Con Paso 1 Hacer
		Para tipo<-1 Hasta 5 Con Paso 1 Hacer
			// Multiplica el número de empleados por el salario de ese país
			costo_actual <- matriz_empleados[pais,tipo]*vector_salarios[pais]
			// Acumulación de los costos actuales por almacén en ese país determinado
			total_nominas[tipo] <- total_nominas[tipo]+costo_actual
			// Acumulación del número de empleados por almacén
			total_empleados[tipo] <- total_empleados[tipo]+matriz_empleados[pais,tipo]
		FinPara
	FinPara
	// Buscar el tipo de almacén con mayor y menor costo de nómina
	// Para poder comparar las nóminas, se asume que el primer tipo de almacen es el más costoso y también el más económico
	tipo_mayor <- 1
	tipo_menor <- 1
	// Se inicializa el ciclo con el 2, porque es innecesario comparar el almacén 1 con si mismo.
	Para tipo<-2 Hasta 5 Con Paso 1 Hacer
		// Busqueda del almacén con nómina más costosa
		Si total_nominas[tipo]>total_nominas[tipo_mayor] Entonces
			tipo_mayor <- tipo
		FinSi
		// Busqueda del almacén con nómina más económica
		Si total_nominas[tipo]<total_nominas[tipo_menor] Entonces
			tipo_menor <- tipo
		FinSi
	FinPara
	// IMPRESIÓN DE LOS RESULTADOS DE LAS NÓMINAS
	Escribir '========================================================================================='
	Escribir '--- Nómina Más Costosa ---'
	Escribir 'Tipo de Almacén: ', nombres_almacenes[tipo_mayor]
	Escribir 'Total Nómina: ', total_nominas[tipo_mayor], ' USD'
	Escribir 'Empleados: ', total_empleados[tipo_mayor]
	Escribir '---------------------------'
	Escribir '--- Nómina Más Económica ---'
	Escribir 'Tipo de Almacén: ', nombres_almacenes[tipo_menor]
	Escribir 'Total Nómina: ', total_nominas[tipo_menor], ' USD'
	Escribir 'Empleados: ', total_empleados[tipo_menor]
FinFunción

// COSTOS TOTALES DE LA EMPRESA
Función CalcularNominaTotalEmpresa(matriz_empleados Por Referencia,vector_salarios Por Referencia)
	Definir pais, tipo Como Entero
	Definir nomina_global Como Real
	nomina_global <- 0
	// Recorre cada país y acumula los costos de este. Y así con el resto de países, que se acumulan en el mismo lugar.
	Para pais<-1 Hasta 30 Con Paso 1 Hacer // Acumulador iniciado en cero
		Para tipo<-1 Hasta 5 Con Paso 1 Hacer
			nomina_global <- nomina_global+(matriz_empleados[pais,tipo]*vector_salarios[pais])
		FinPara
	FinPara
	Escribir '--- Total de la Nómina de la Empresa ---'
	Escribir 'Costo mensual TOTAL de la nómina en todos los países: ', nomina_global, ' USD'
FinFunción

// Es un código bastante similar al de la nómina total de la empresa.
// Solo que se hace un código aparte para dar mayor orden al ejercicio.
// Se recorre cada país y se ACUMULAN EL NUMERO DE EMPLEADOS.
Función CalcularTotalEmpleados(matriz_empleados Por Referencia)
	Definir pais, tipo, empleados_global Como Entero
	empleados_global <- 0
	Para pais<-1 Hasta 30 Con Paso 1 Hacer
		Para tipo<-1 Hasta 5 Con Paso 1 Hacer
			empleados_global <- empleados_global+matriz_empleados[pais,tipo]
		FinPara
	FinPara
	Escribir 'Cantidad total de empleados en la cadena internacional de almacenes: ', empleados_global, ' trabajadores.'
FinFunción

// PROYECCIONES DE CRECIMIENTO A 5 AÑOS
// Cada año el salario aumenta un 3 MOD  en cada país y un 2 MOD  el número de empleados.
// La proyección se realiza año a año
Función ProyectarCrecimiento(matriz_empleados Por Referencia,vector_salarios Por Referencia,nombres_paises Por Referencia)
	Definir pais, tipo, anio, pais_mayor_crecimiento Como Entero
	Definir costo_actual, costo_final, crecimiento_absoluto, mayor_crecimiento Como Real
	Definir empleados_temp, salario_temp, sal_actual Como Real
	Definir emp_actual, emp_final Como Entero
	// Variables para formatear la tabla
	Definir celda_pais, celda_sa, celda_sf, celda_ea, celda_ef, celda_ca, celda_cf Como Cadena
	mayor_crecimiento <- -1
	pais_mayor_crecimiento <- 1
	// Dibujamos el encabezado de la tabla (Resumen Completo)
	Escribir '============================================================================================================='
	Escribir '                                  RESUMEN COMPLETO DE PROYECCIÓN A 5 AÑOS                                    '
	Escribir '============================================================================================================='
	Escribir '  ', FormatearCelda('PAÍS',22), ' | ', FormatearCelda('SAL. ACT.',10), ' | ', FormatearCelda('EMP. ACT.',9), ' | ', FormatearCelda('COSTO ACT.',13), ' | ', FormatearCelda('SAL. AÑO 5',11), ' | ', FormatearCelda('EMP. AÑO 5',10), ' | ', FormatearCelda('COSTO AÑO 5',14)
	Escribir '-------------------------------------------------------------------------------------------------------------'
	Para pais<-1 Hasta 30 Con Paso 1 Hacer
		// --- CÁLCULO DE DATOS ACTUALES (AÑO 0) ---
		sal_actual <- vector_salarios[pais]
		emp_actual <- 0
		Para tipo<-1 Hasta 5 Con Paso 1 Hacer
			emp_actual <- emp_actual+matriz_empleados[pais,tipo]
		FinPara
		costo_actual <- emp_actual*sal_actual
		// --- CÁLCULO DE DATOS PROYECTADOS (AÑO 5) ---
		costo_final <- 0
		emp_final <- 0
		salario_temp <- vector_salarios[pais]
		Para anio<-1 Hasta 5 Con Paso 1 Hacer
			salario_temp <- (salario_temp*1.03)
		FinPara // Incremento salarial del 3 MOD 
		salario_temp <- TRUNC(salario_temp)
		Para tipo<-1 Hasta 5 Con Paso 1 Hacer
			empleados_temp <- matriz_empleados[pais,tipo]
			Para anio<-1 Hasta 5 Con Paso 1 Hacer
				empleados_temp <- (empleados_temp*1.02)
			FinPara // Incremento empleados del 2 MOD 
			empleados_temp <- TRUNC(empleados_temp)+1
			emp_final <- emp_final+empleados_temp // Redondeo hacia arriba
			costo_final <- costo_final+(empleados_temp*salario_temp) // Acumulamos para la columna "EMP. AÑO 5"
		FinPara
		// --- EVALUAR EL PAÍS CON MAYOR CRECIMIENTO ---
		crecimiento_absoluto <- costo_final-costo_actual
		Si crecimiento_absoluto>mayor_crecimiento Entonces
			mayor_crecimiento <- crecimiento_absoluto
			pais_mayor_crecimiento <- pais
		FinSi
		// --- IMPRIMIR LA FILA EN LA TABLA ---
		celda_pais <- FormatearCelda(nombres_paises[pais],22)
		celda_sa <- FormatearCelda('$'+ConvertirATexto(TRUNC(sal_actual)),10)
		celda_ea <- FormatearCelda(ConvertirATexto(emp_actual),9)
		celda_ca <- FormatearCelda('$'+ConvertirATexto(TRUNC(costo_actual)),13)
		celda_sf <- FormatearCelda('$'+ConvertirATexto(TRUNC(salario_temp)),11)
		celda_ef <- FormatearCelda(ConvertirATexto(emp_final),10)
		celda_cf <- FormatearCelda('$'+ConvertirATexto(TRUNC(costo_final)),14)
		Escribir '  ', celda_pais, ' | ', celda_sa, ' | ', celda_ea, ' | ', celda_ca, ' | ', celda_sf, ' | ', celda_ef, ' | ', celda_cf
	FinPara
	// Cerramos la tabla
	Escribir '============================================================================================================='
	// Imprimimos el resultado de la pregunta final en una línea
	Escribir 'El país con mayor incremento en costos de nómina al finalizar los 5 años es el País: '
	Escribir '--- ', nombres_paises[pais_mayor_crecimiento], ' ---'
	Escribir 'Incremento absoluto estimado de gastos: $', TRUNC(mayor_crecimiento), ' USD'
FinFunción

// ANOMALÍAS: Se integran los cálculos y la visualización
// Se considera una cuando el numero de empleados de un país y un tipo de almacén, esté por encima o por debajo del 30 MOD 
// Ejemplo, si el promedio de empleados del almacén 1 es de 100. El país 10 tiene 140 empleados y el país 15 tiene 60
// Ambos casos se consideran anomalias, debido a que el numero de empleados debería estar entre 70 y 130
Función IdentificarAnomalias(matriz_empleados Por Referencia,nombres_paises Por Referencia,nombres_almacenes Por Referencia)
	Definir pais, tipo Como Entero
	Definir suma_empleados Como Entero
	Definir promedio_global Como Real
	Definir limite_superior, limite_inferior Como Real
	Definir celda_pais, celda_alm, celda_prom, celda_emp, celda_alerta, tipo_alerta Como Cadena
	Dimensionar promedios_tipos(5)
	// Calcular el promedio global de empleados para cada uno de los 5 tipos
	Para tipo<-1 Hasta 5 Con Paso 1 Hacer // Almacena el promedio para cada tipo de almacén
		suma_empleados <- 0
		Para pais<-1 Hasta 30 Con Paso 1 Hacer
			suma_empleados <- suma_empleados+matriz_empleados[pais,tipo]
		FinPara
		// Suma el total de empleados por almacen y los divide en los 30 países
		promedios_tipos[tipo] <- suma_empleados/30
	FinPara
	Escribir '--- Identificación de Posibles Anomalías ---'
	Escribir 'Buscando desviaciones mayores al 30 por ciento respecto al promedio global...'
	// Imprimir el encabezado
	Escribir '====================================================================================================='
	Escribir '                 ALERTAS POR NÚMERO DE EMPLEADOS INFERIORES O SUPERIORES AL PROMEDIO                   '
	Escribir '====================================================================================================='
	Escribir '  ', FormatearCelda('PAÍS',20), ' | ', FormatearCelda('ALMACÉN',22), ' | ', FormatearCelda('PROM. EMPLEADOS',15), ' | ', FormatearCelda('EMP. REGISTRADOS',16), ' | ', FormatearCelda('TIPO ALERTA',12)
	// Evaluar cada almacén en cada país frente al promedio correspondiente
	Para pais<-1 Hasta 30 Con Paso 1 Hacer
		Para tipo<-1 Hasta 5 Con Paso 1 Hacer
			promedio_global <- promedios_tipos[tipo]
			limite_superior <- promedio_global*1.30
			limite_inferior <- promedio_global*0.70 // +30 MOD  del promedio
			// Si la cantidad se sale del límite superior O del límite inferior, hay anomalía
			Si matriz_empleados[pais,tipo]>limite_superior O matriz_empleados[pais,tipo]<limite_inferior Entonces // -30 MOD  del promedio
				// Determinar la palabra exacta para la columna de alerta
				Si matriz_empleados[pais,tipo]>limite_superior Entonces
					tipo_alerta <- 'Superior'
				SiNo
					tipo_alerta <- 'Inferior'
				FinSi
				// Formatear las celdas para mantener la tabla perfectamente alineada
				celda_pais <- FormatearCelda(nombres_paises[pais],20)
				celda_alm <- FormatearCelda(nombres_almacenes[tipo],22)
				// Se usa TRUNC en el promedio para no mostrar decimales infinitos en la tabla
				celda_prom <- FormatearCelda(ConvertirATexto(TRUNC(promedio_global)),15)
				celda_emp <- FormatearCelda(ConvertirATexto(matriz_empleados[pais,tipo]),16)
				celda_alerta <- FormatearCelda(tipo_alerta,12)
				// Imprimir la fila consolidada
				Escribir '  ', celda_pais, ' | ', celda_alm, ' | ', celda_prom, ' | ', celda_emp, ' | ', celda_alerta
			FinSi
		FinPara
	FinPara
	Escribir '====================================================================================================='
	Escribir ' [*] Alerta Inferior: Dotación de personal deficiente. Evaluar riesgos en la continuidad y cumplimiento de objetivos.'
	Escribir ' [*] Alerta Superior: Personal por encima del promedio. Monitorear eficiencia operativa para optimizar costos de nómina.'
	Escribir '====================================================================================================='
	Escribir ''
FinFunción

Algoritmo CadenaInternacionalDeAlmacenes
	// Definición de las estructuras principales de datos
	Dimensionar matriz_empleados(30,5)
	Dimensionar vector_salarios(30) // 30 países (filas) y 5 tipos de almacén (columnas)
	Dimensionar nombres_paises(30) // Salario mensual por cada uno de los 30 países
	Dimensionar nombres_almacenes(5) // Vector que almacena el nombre de cada país
	// Asignación de nombres a los 5 tipos de almacenes:
	nombres_almacenes[1] <- 'Comestibles' // Vector que almacena los nombres de los almacenes
	nombres_almacenes[2] <- 'Ferreteria'
	nombres_almacenes[3] <- 'Ropa'
	nombres_almacenes[4] <- 'Medicina'
	nombres_almacenes[5] <- 'Articulos Deportivos'
	// Asignación de nombres a los 30 países en donde opera la empresa:
	nombres_paises[1] <- 'Argentina'
	nombres_paises[2] <- 'Bolivia'
	nombres_paises[3] <- 'Brasil'
	nombres_paises[4] <- 'Chile'
	nombres_paises[5] <- 'Colombia'
	nombres_paises[6] <- 'Costa Rica'
	nombres_paises[7] <- 'Cuba'
	nombres_paises[8] <- 'Ecuador'
	nombres_paises[9] <- 'El Salvador'
	nombres_paises[10] <- 'Guatemala'
	nombres_paises[11] <- 'Honduras'
	nombres_paises[12] <- 'México'
	nombres_paises[13] <- 'Nicaragua'
	nombres_paises[14] <- 'Panama'
	nombres_paises[15] <- 'Paraguay'
	nombres_paises[16] <- 'Perú'
	nombres_paises[17] <- 'Puerto Rico'
	nombres_paises[18] <- 'Republica Dominicana'
	nombres_paises[19] <- 'Uruguay'
	nombres_paises[20] <- 'Venezuela'
	nombres_paises[21] <- 'España'
	nombres_paises[22] <- 'Estados Unidos'
	nombres_paises[23] <- 'Canadá'
	nombres_paises[24] <- 'Francia'
	nombres_paises[25] <- 'Alemania'
	nombres_paises[26] <- 'Italia'
	nombres_paises[27] <- 'Reino Unido'
	nombres_paises[28] <- 'Japón'
	nombres_paises[29] <- 'Australia'
	nombres_paises[30] <- 'Corea del Sur'
	Escribir '=== SISTEMA DE ANÁLISIS Y OPTIMIZACIÓN DE NÓMINA ==='
	// 1. Lectura y carga de datos
	LeerMatrizA(matriz_empleados,nombres_paises,nombres_almacenes)
	LeerVectorB(vector_salarios,nombres_paises) // No es la instrucción Leer, es el nombre de la función.
	Escribir '=========================================================='
	Escribir '--- VISUALIZACIÓN DE DATOS DEL VECTOR B Y LA MATRIZ A ---'
	ImprimirVectorSalarios(vector_salarios,nombres_paises)
	ImprimirMatrizEmpleados(matriz_empleados,nombres_paises)
	Escribir '--- PROCESAMIENTO DE DATOS Y RESULTADOS ---'
	// 2. Análisis de nóminas por tipo de almacén (Máxima y Mínima)
	CalcularNominaPorTipo(matriz_empleados,vector_salarios,nombres_almacenes)
	Escribir '-------------------------------------------'
	// 3. Totales consolidados de la empresa
	CalcularNominaTotalEmpresa(matriz_empleados,vector_salarios)
	CalcularTotalEmpleados(matriz_empleados)
	// 4. Proyección de crecimiento a futuros periodos
	ProyectarCrecimiento(matriz_empleados,vector_salarios,nombres_paises)
	Escribir '====================================================================================================='
	// 5. Auditoría y detección de desviaciones
	IdentificarAnomalias(matriz_empleados,nombres_paises,nombres_almacenes)
FinAlgoritmo
