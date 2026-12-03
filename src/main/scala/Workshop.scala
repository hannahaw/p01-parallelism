import scala.collection.parallel.CollectionConverters._

object Workshop:

  // =========================================================================
  // ЗАВДАННЯ 2: РЕФАКТОРИНГ В ЧИСТЕ ФП (EXPRESSION-ORIENTED)
  // =========================================================================
  
  // 1. Готові рівні ризику бізнес-домену:
  sealed trait RiskLevel
  case object HighRisk extends RiskLevel
  case object MediumRisk extends RiskLevel
  case object LowRisk extends RiskLevel

  // 2. Ваше завдання: реалізувати чисту функцію класифікації як ВИРАЗ (без var).
  // У Scala звичайний `if-else` повертає значення (як тернарний оператор у C++/Java).
  // Умова:
  // - Якщо amount > 80.0 -> HighRisk
  // - Якщо amount > 50.0 -> MediumRisk
  // - Інакше -> LowRisk
  def categorize(amount: Double): RiskLevel =
    // if-else — це вираз: функція повертає результат гілки, що спрацювала
    if amount > 80.0 then HighRisk
    else if amount > 50.0 then MediumRisk
    else LowRisk

  // 3. Реалізуйте чисту функцію для отримання коефіцієнта (як вираз):
  // HighRisk -> 1.5, MediumRisk -> 1.2, LowRisk -> 1.0
  def getMultiplier(level: RiskLevel): Double =
    // Коефіцієнт для кожного рівня ризику, теж як вираз
    if level == HighRisk then 1.5
    else if level == MediumRisk then 1.2
    else 1.0

  @main def runWorkshop(): Unit =
    println("=== Практика 00: Вмикаємо мозок ===")

    // Генеруємо 100 транзакцій для швидких тестів (від 1 до 100)
    val data: Vector[Double] = (1 to 100).toVector.map(_.toDouble)

    // =========================================================================
    // ЗАВДАННЯ 1: ПАСТКА НА RACE CONDITION
    // =========================================================================
    // Студенте! Розкоментуй блок коду нижче і запусти програму (sbt "runMain Workshop") 3 рази підряд.
    // Чому результат кожного разу різний, хоча вхідні дані однакові?

    var totalRisk = 0.0 // Зовнішній мутабельний стан (var)

    data.par.foreach { transactionId =>
      // Симуляція якогось обчислення (взято з Main.scala)
      val risk = math.sin(transactionId) * math.cos(transactionId) + math.tan(transactionId % 1.0)

      // Кілька потоків одночасно намагаються перезаписати totalRisk!
      totalRisk += risk
    }

    println(s"Сумарний ризик (через var): $totalRisk")

    // Чому з var результат щоразу різний:
    // `totalRisk += risk` — це не одна дія, а три: прочитати totalRisk, додати risk, записати назад.
    // Потоки виконують ці кроки впереміш: два потоки читають однакове старе значення,
    // і запис одного затирає запис іншого (втрачене оновлення). Який саме доданок
    // загубиться і в якому порядку складуться числа, залежить від планувальника потоків,
    // тому сума змінюється від запуску до запуску.

    // Потокобезпечне рішення у ФП-стилі: без спільного var.
    // Кожен потік рахує ризик своїх елементів (map) і повертає результат, а не змінює
    // спільну змінну; потім результати складаються (sum), тож змагатися потокам нема за що.
    def transactionRisk(transactionId: Double): Double =
      math.sin(transactionId) * math.cos(transactionId) + math.tan(transactionId % 1.0)

    // map виконується паралельно, а суму рахуємо у фіксованому порядку (.seq),
    // бо додавання Double не асоціативне: інакше могли б відрізнятися останні знаки.
    val safeTotalRisk = data.par.map(transactionRisk).seq.sum

    println(s"Сумарний ризик (map + sum, без var): $safeTotalRisk")

    // 4. Побудуйте чистий конвеєр обчислень. 
    // Відфільтруйте транзакції (наприклад, залишіть лише > 50.0), 
    // розрахуйте для них фінальний ризик (transactionId * multiplier) і знайдіть суму.
    
    // Чистий конвеєр без var: кожен потік працює зі своєю частиною даних
    val finalRiskSum = data.par
      .filter(_ > 50.0)                                // лишаємо транзакції > 50.0
      .map(t => t * getMultiplier(categorize(t)))      // множимо на коефіцієнт ризику
      .sum                                             // безпечно складаємо результати

    println(s"Сумарний ризик (чистий ФП): $finalRiskSum")

  def main(args: Array[String]): Unit = runWorkshop()
