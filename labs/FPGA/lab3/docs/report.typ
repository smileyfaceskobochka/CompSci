// Отчёт по лабораторной работе №3 (вариант 19)
// «Проектирование и реализация на ПЛИС процессорного элемента
//  на основе матричной структуры однородных логических вычислительных ячеек»
//
// Сборка (из корня репозитория CompSci):
//   typst compile --root . labs/FPGA/lab3/docs/report.typ

#import "/labs/style/lab-template.typ": lab, tabcap, mono
#import "@preview/cetz:0.4.2"

#let student = "Черкасов А. А."
#let group = "ИВТб-3301-05-00"
#let teacher = "Крутиков А. К."

#show: lab.with(
  student: student,
  checker: teacher,
  role: "преподаватель",
  subject: "Проектирование систем на ПЛИС",
  theme: "Проектирование и реализация на ПЛИС процессорного элемента на основе матричной структуры однородных логических вычислительных ячеек (вариант 19)",
  num: 3,
  group: group,
  year: 2026,
)

// Нумерация разделов: «1 Цель работы», «2 Постановка задачи» и т. д.
#set heading(numbering: "1")

#let ind(body) = body

// Имена сигналов в формулах: в математике Typst многосимвольные
// идентификаторы нужно объявить, иначе они считаются неизвестными переменными.
#let ZF = "ZF"
#let CF = "CF"
#let regX = "regX"
#let regY = "regY"
#let regA = "regA"
#let regB = "regB"
#let reg_op = "reg_op"
#let op = "op"
#let FF = "FF"
#let DOY = "DOY"
#let OClk = "OClk"
#let A5 = "A5"
#let start = "start"
#let done = "done"
#let busy = "busy"
#let load_a = "load_a"
#let load_b = "load_b"
#let load_out = "load_out"
#let out0 = "out0"
#let out1 = "out1"

// --- листинги исходного кода ------------------------------------------------
// Код не дублируется в отчёте: Typst читает его прямо из файлов проекта,
// поэтому приложение всегда совпадает с собранной версией исходника.
#let sv-listing(path) = {
  show raw.where(block: true): it => block(
    width: 100%,
    fill: luma(245),
    inset: 8pt,
    radius: 3pt,
    above: 0.7em,
    below: 0.7em,
  )[
    #set text(font: mono, size: 9pt, lang: "en")
    #set par(justify: false, leading: 2pt)
    #it
  ]
  raw(read(path), lang: "systemverilog", block: true)
}

#let lscap(number, body) = block(above: 0.9em, below: 0.3em, width: 100%)[
  #set text(size: 12pt)
  *Листинг #number* --- #body
]

// --- векторные схемы, нарисованные средствами Typst/CeTZ ---------------------
#let ink = rgb("#111111")
#let faint = rgb("#808080")
#let green = rgb("#0b6")
#let wire-stroke = (paint: ink, thickness: 0.8pt)
#let dashed-green = (paint: green, thickness: 0.8pt, dash: "dashed")
#let dashed-ink = (paint: ink, thickness: 0.8pt, dash: "dashed")

#let ctxt(x, y, body, size: 7pt, anchor: "center", weight: "regular",
          fill: ink, mono: false) = {
  let f = if mono { "DejaVu Sans Mono" } else { "DejaVu Sans" }
  cetz.draw.content((x, y), text(size: size, weight: weight, fill: fill,
    font: f, body), anchor: anchor)
}

#let wline(..pts, stroke: wire-stroke) = {
  cetz.draw.line(..pts, stroke: stroke)
}

#let warrow(x1, y1, x2, y2, label: none, lx: none, ly: none,
            dashed: false, color: ink) = {
  let st = if dashed {
    (paint: color, thickness: 0.8pt, dash: "dashed")
  } else {
    (paint: color, thickness: 0.8pt)
  }
  cetz.draw.line((x1, y1), (x2, y2), stroke: st,
    mark: (end: "stealth", fill: color))
  if label != none {
    let mx = if lx == none { (x1 + x2) / 2 } else { lx }
    let my = if ly == none { (y1 + y2) / 2 + 0.15 } else { ly }
    ctxt(mx, my, text(size: 6pt, fill: rgb("#333333"), label))
  }
}

#let wpath(..pts, stroke: wire-stroke, arrow: true, color: ink) = {
  if arrow {
    cetz.draw.line(..pts, stroke: stroke, mark: (end: "stealth", fill: color))
  } else {
    cetz.draw.line(..pts, stroke: stroke)
  }
}

#let wdot(x, y) = cetz.draw.circle((x, y), radius: 0.07, fill: ink, stroke: none)

#let gate-and(x, y, w: 1.0, h: 0.85) = {
  let r = h / 2
  let cx = x + w - r
  let cy = y + r
  let pts = ((x, y), (x, y + h), (cx, y + h))
  // правая полуокружность вентиля И
  for (dx, dy) in (
    (0.3827, 0.9239), (0.7071, 0.7071), (0.9239, 0.3827),
    (1.0, 0.0), (0.9239, -0.3827), (0.7071, -0.7071),
    (0.3827, -0.9239), (0.0, -1.0),
  ) {
    pts.push((cx + dx * r, cy + dy * r))
  }
  pts.push((cx, y))
  cetz.draw.line(..pts, close: true, stroke: wire-stroke)
}

#let gate-or(x, y, w: 1.4, h: 3.2) = {
  let pts = ()
  let n = 10
  // вогнутая задняя кромка
  for k in range(0, n + 1) {
    let t = k / n
    let u = 1 - t
    pts.push((
      u * u * x + 2 * u * t * (x + 0.32 * w) + t * t * x,
      u * u * y + 2 * u * t * (y + h / 2) + t * t * (y + h),
    ))
  }
  // верхняя дуга к острию
  for k in range(1, n + 1) {
    let t = k / n
    let u = 1 - t
    pts.push((
      u * u * x + 2 * u * t * (x + 0.55 * w) + t * t * (x + w),
      u * u * (y + h) + 2 * u * t * (y + h) + t * t * (y + h / 2),
    ))
  }
  // нижняя дуга обратно
  for k in range(1, n + 1) {
    let t = k / n
    let u = 1 - t
    pts.push((
      u * u * (x + w) + 2 * u * t * (x + 0.55 * w) + t * t * x,
      u * u * (y + h / 2) + 2 * u * t * y + t * t * y,
    ))
  }
  cetz.draw.line(..pts, close: true, stroke: wire-stroke)
}

#let gate-or-down(x, y, w: 0.55, h: 0.5) = {
  // Вентиль ИЛИ, повёрнутый остриём вниз; (x, y) — середина входной кромки.
  let pts = ()
  let n = 10
  for k in range(0, n + 1) {
    let t = k / n
    let u = 1 - t
    let f = 2 * u * t * 0.32
    let c = u * u * (-1) + t * t
    pts.push((x + c * w / 2, y - f * h))
  }
  for k in range(1, n + 1) {
    let t = k / n
    let u = 1 - t
    let f = 2 * u * t * 0.55 + t * t
    let c = u * u + 2 * u * t
    pts.push((x + c * w / 2, y - f * h))
  }
  for k in range(1, n + 1) {
    let t = k / n
    let u = 1 - t
    let f = u * u + 2 * u * t * 0.55
    let c = -(2 * u * t + t * t)
    pts.push((x + c * w / 2, y - f * h))
  }
  cetz.draw.line(..pts, close: true, stroke: wire-stroke)
}

#let gate-not(x, y, s: 0.68) = {
  cetz.draw.line((x, y), (x, y + s), (x + s, y + s / 2),
    close: true, stroke: wire-stroke)
  cetz.draw.circle((x + s + 0.14, y + s / 2), radius: 0.11, stroke: wire-stroke)
}

#let scheme-box(x, y, w, h, title, sub: none, dashed: false,
                title-size: 8pt, sub-size: 6pt) = {
  cetz.draw.rect((x, y), (x + w, y + h), radius: 0.18, fill: white,
    stroke: if dashed { dashed-ink } else { wire-stroke })
  if sub == none {
    ctxt(x + w / 2, y + h / 2, text(size: title-size, weight: "bold", title))
  } else {
    ctxt(x + w / 2, y + h / 2 + 0.16,
      text(size: title-size, weight: "bold", title))
    ctxt(x + w / 2, y + h / 2 - 0.17,
      text(size: sub-size, fill: rgb("#444444"), font: "DejaVu Sans Mono", sub))
  }
}

= Цель работы
#ind[Получить и закрепить знания и навыки проектирования цифровых устройств
на базе ПЛИС: спроектировать процессорный элемент (ПЭ) на основе матричной
структуры 8×8 однородных логических вычислительных ячеек по индивидуальному
заданию, реализовать его на ПЛИС, проверить моделированием, сборкой в Quartus II
и на стенде miniDiLaB-CIII, оформить результаты в виде отчёта.]

= Постановка задачи
#ind[В соответствии с вариантом 19 требуется спроектировать процессорный 
элемент на основе матрицы 8×8 однородных логических вычислительных ячеек.
Каждая ячейка вычисляет функцию четырёх переменных

$ F(A, B, C, D) = D ∨ (¬C) ∧ (¬D) ∨ A ∨ B ∨ B ∧ D ∨ B ∧ B ∧ ¬C . $]

#ind[Принято соответствие переменных задания и сигналов ячейки:
$A arrow.r a$, $B arrow.r b$, $C arrow.r x$, $D arrow.r y$. Тогда ячейка
выполняет две операции, выбираемые управляющими сигналами:

$ c = x ∧ F, quad d = y ∧ F . $]

#ind[Матрица имеет размерность 8×8. Ячейка $(i,j)$ получает
$a = A[i]$, $b = B[j]$, а также общие для всей матрицы сигналы $x = X$ и
$y = Y$. Выходы матрицы формируются свёрткой по строкам и столбцам:

$ "out0"[i] = limits(⋁)_(j=0)^7 c_(i j), quad
  "out1"[j] = limits(⋁)_(i=0)^7 d_(i j) . $]

#ind[Процессорный элемент должен содержать входные регистры операндов,
комбинационную матрицу, выходные регистры результата, управляющий автомат и
триггеры признаков $ZF$ и $CF$. Дополнительно требуется:

+ реализовать управляющий автомат с состояниями
  `IDLE → LOAD → CALC → DONE` (и служебным состоянием `WAIT`);
+ обеспечить две операции, выбираемые кодом `op[1:0]`;
+ выработать импульс `done` длительностью один такт и сигнал `busy`;
+ встроить ПЭ в проект с лабораторным USB-мостом `USBBridge` и `PLL1`;
+ проверить ПЭ моделированием, собрать проект в Quartus II и прошить ПЛИС;
+ оформить отчёт.]

= Краткие теоретические сведения
#ind[Процессорный элемент — функциональный узел, который принимает операнды,
выполняет заданную операцию и фиксирует результат вместе с признаками.
Операционная часть ПЭ построена на матрице однородных логических ячеек:
каждая ячейка реализует одну булеву функцию, а операция выбирается общими
управляющими сигналами. Матрица комбинационная, поэтому результат
фиксируется в выходных регистрах. Управляющая часть — конечный автомат
`pe_ctrl` (автомат Мура): выходные сигналы зависят только от состояния, а
переходы — от состояния и входа `start`.]

#ind[Входные регистры `regA`, `regB` и регистр кода операции `reg_op`
фиксируют исходные данные на такте `LOAD`, выходные регистры `regX`, `regY`
— результат на такте `CALC`. Признак нуля $ZF = 1$, если $regX = 0$. Признак
$CF = regX[7]$ трактуется как признак знака: матрица выполняет только
логические операции, арифметический перенос в ней не формируется.]

#tabcap(1, [Законы булевой алгебры, использованные при упрощении])

#table(
  columns: (auto, 1fr),
  align: (left + top, left + top),
  table.header([*Закон*], [*Формула*]),
  [Идемпотентность], [$X ∨ X = X; quad X ∧ X = X$],
  [Противоречие], [$X ∧ ¬X = 0$],
  [Исключённое третье], [$X ∨ ¬X = 1$],
  [Поглощение], [$X ∨ X ∧ Y = X; quad X ∧ (X ∨ Y) = X$],
  [Нейтральный элемент], [$X ∨ 0 = X; quad X ∧ 1 = X$],
)

= Упрощение функции варианта 19
#ind[Исходная формула варианта 19 с учётом соответствия переменных:]

$ F = y ∨ (¬x) ∧ (¬y) ∨ a ∨ b ∨ b ∧ y ∨ b ∧ b ∧ ¬x . $

#ind[Упрощение выполняется последовательно:]

+ $b ∨ b ∧ y = b$ — поглощение;
+ $b ∨ b ∧ b ∧ ¬x = b$ — поглощение, так как $b ∧ b ∧ ¬x = b ∧ ¬x$;
+ $y ∨ (¬x ∧ ¬y) = (y ∨ ¬x) ∧ (y ∨ ¬y) = y ∨ ¬x$ — раскрытие по
  дистрибутивности и закон исключённого третьего.

#ind[Окончательно: $F = a ∨ b ∨ ¬x ∨ y$. Для матрицы 8×8 функция ячейки
$(i,j)$ равна $F_(i j) = A[i] ∨ B[j] ∨ ¬X ∨ Y$, а выходы матрицы —]

$ "out0"[i] = limits(⋁)_(j=0)^7 (X ∧ F_(i j)), quad
  "out1"[j] = limits(⋁)_(i=0)^7 (Y ∧ F_(i j)) . $

= Ручной расчёт контрольного примера
#ind[Контрольный пример: $A = "A5"_16$, $B = 00_16$, операция $op = 0$
($X = 1$, $Y = 0$). Для каждой ячейки $F_(i j) = A[i]$, поэтому
$c_(i j) = A[i]$, $d_(i j) = 0$. Свёртка даёт $regX = "A5"_16$, $regY = 00_16$;
признаки: $ZF = 0$, $CF = regX[7] = 1$.]

#ind[Второй пример: $A = 00_16$, $B = "5A"_16$, $op = 1$ ($X = 0$, $Y = 1$).
Тогда $F_(i j) = 1$, $c_(i j) = 0$, $d_(i j) = 1$, поэтому
$regX = 00_16$, $regY = "FF"_16$, $ZF = 1$, $CF = 0$.]

#ind[Третий пример: $A = "0F"_16$, $B = "F0"_16$, $op = 2$ ($X = Y = 1$).
Тогда $F_(i j) = 1$, $regX = regY = "FF"_16$, $ZF = 0$, $CF = 1$.]

= Коды операций и результаты процессорного элемента
#ind[Выбор операции выполняется кодом `op[1:0]`. В таблице 2 сведены
управляющие сигналы матрицы и результаты для произвольных $A$ и $B$; запись
$limits(⋁) B$ означает дизъюнкцию всех разрядов $B$.]

#tabcap(2, [Коды операций и результаты процессорного элемента])

#table(
  columns: (auto, auto, auto, 1fr, 1fr, auto, auto),
  align: (center + horizon, center + horizon, center + horizon,
          left + horizon, left + horizon, center + horizon, center + horizon),
  table.header(
    [*op*], [*X*], [*Y*], [*regX*], [*regY*], [*ZF*], [*CF*],
  ),
  [0 (00)], [1], [0], [$A ∨ (limits(⋁) B)$], [$00$],
    [по $regX$], [$regX[7]$],
  [1 (01)], [0], [1], [$00$], [$FF$], [1], [0],
  [2 (10)], [1], [1], [$FF$], [$FF$], [0], [1],
  [3 (11)], [1], [1], [$FF$], [$FF$], [0], [1],
)

#ind[При $Y = 1$ функция каждой ячейки равна единице, поэтому $d = 1$ и
`out1 = FF`. При $op = 0$ сигнал $Y = 0$, поэтому `regY = 00`, а `regX` зависит
от $A$ и $B$; при $B = 00$ получаем $regX = A$.]

= Функциональная и принципиальная схемы ПЭ
#ind[На рисунке 1 приведена функциональная схема ячейки после минимизации:
$F = a ∨ b ∨ ¬x ∨ y$, $c = x ∧ F$, $d = y ∧ F$.]

#figure(
  cetz.canvas(length: 1cm, {
    // входные клеммы
    for (name, y) in (("a", 6.2), ("b", 5.5), ("x", 2.4), ("y", 1.2)) {
      ctxt(0.4, y, text(size: 9pt, weight: "bold", name))
      wline((0.9, y), (3.6, y))
    }
    wdot(3.6, 2.4)
    wdot(4.6, 1.2)
    // инвертор x
    wline((3.6, 2.4), (4.6, 2.4))
    gate-not(4.6, 2.06, s: 0.68)
    wline((5.52, 2.4), (5.9, 2.4), (5.9, 4.8), (6.4, 4.8))
    ctxt(4.95, 3.0, text(size: 6pt, fill: rgb("#444444"), [¬x]))
    // четырёхвходовый ИЛИ
    gate-or(6.4, 3.5, w: 1.5, h: 3.4)
    wline((3.6, 6.2), (6.4, 6.2))
    wline((3.6, 5.5), (6.4, 5.5))
    wline((3.6, 1.2), (5.4, 1.2), (5.4, 4.1), (6.4, 4.1))
    ctxt(6.3, 6.42, text(size: 5.5pt, fill: rgb("#555555"), font: "DejaVu Sans Mono", [a]), anchor: "east")
    ctxt(6.3, 5.72, text(size: 5.5pt, fill: rgb("#555555"), font: "DejaVu Sans Mono", [b]), anchor: "east")
    ctxt(6.3, 5.02, text(size: 5.5pt, fill: rgb("#555555"), font: "DejaVu Sans Mono", [¬x]), anchor: "east")
    ctxt(6.3, 4.32, text(size: 5.5pt, fill: rgb("#555555"), font: "DejaVu Sans Mono", [y]), anchor: "east")
    ctxt(6.4, 7.45, text(size: 7.5pt, weight: "bold", [F = a ∨ b ∨ ¬x ∨ y]), anchor: "west")
    // ветвление F к двум вентилям И
    wline((7.9, 5.2), (8.8, 5.2))
    wdot(8.8, 5.2)
    wline((8.8, 2.045), (8.8, 6.055))
    ctxt(9.0, 5.35, text(size: 8pt, weight: "bold", [F]), anchor: "west")
    // x и y к двум входам вентилей операций
    wline((4.1, 2.4), (4.1, 7.05), (10.6, 7.05), (10.6, 6.445), (11.2, 6.445))
    wline((4.6, 1.2), (4.6, 1.655), (11.2, 1.655))
    gate-and(11.2, 5.825, w: 1.0, h: 0.85)
    gate-and(11.2, 1.425, w: 1.0, h: 0.85)
    wline((8.8, 6.055), (11.2, 6.055))
    wline((8.8, 2.045), (11.2, 2.045))
    wline((12.2, 6.25), (13.0, 6.25))
    wline((12.2, 1.85), (13.0, 1.85))
    ctxt(13.1, 6.25, text(size: 8pt, weight: "bold", [c = x ∧ F]), anchor: "west")
    ctxt(13.1, 1.85, text(size: 8pt, weight: "bold", [d = y ∧ F]), anchor: "west")
  }),
  caption: [Функциональная и принципиальная схема ячейки варианта 19 после минимизации],
)

#ind[Матричная структура (рисунок 2) содержит 64 одинаковые ячейки. По строкам
передаются разряды операнда $A$, по столбцам — разряды $B$; сигналы $X$ и $Y$
являются общими. Выходы $c$ собираются по строкам, выходы $d$ — по столбцам.]

#figure(
  cetz.canvas(length: 1cm, {
    let n = 8
    let gx = 2.6
    let gy = 1.5
    let cw = 1.05
    let ch = 0.95
    let gw = n * cw
    let gh = n * ch
    // заголовок и пояснения
    ctxt(0.2, 11.15, text(size: 9pt, weight: "bold", [Матричная структура 8×8 (вариант 19)]), anchor: "west")
    ctxt(0.2, 10.9, text(size: 6pt, fill: rgb("#444444"), [в каждой ячейке: a = A[i], b = B[j], x = X, y = Y]), anchor: "west")
    ctxt(0.2, 10.65, text(size: 6pt, fill: rgb("#444444"), [out0[i] = ∨ⱼ c(i,j),  out1[j] = ∨ᵢ d(i,j)]), anchor: "west")
    // шины A и B
    wline((2.0, gy + ch / 2), (2.0, gy + gh - ch / 2))
    ctxt(0.25, 5.3, text(size: 7pt, weight: "bold", [A[0..7]]), anchor: "west")
    wline((gx + cw / 2, 9.55), (gx + gw - cw / 2, 9.55))
    ctxt(gx + gw / 2, 9.98, text(size: 7pt, weight: "bold", [B[7:0]]))
    for i in range(n) {
      let y = gy + (n - 1 - i) * ch + ch / 2
      wline((2.0, y), (gx, y))
      ctxt(1.8, y, text(size: 5pt, fill: faint, font: "DejaVu Sans Mono", str(i)), anchor: "east")
    }
    for j in range(n) {
      let x = gx + j * cw + cw / 2
      wline((x, 9.55), (x, gy + gh))
      ctxt(x, 9.72, text(size: 5pt, fill: faint, font: "DejaVu Sans Mono", str(j)))
    }
    // сетка одинаковых ячеек ОА
    for i in range(n) {
      for j in range(n) {
        let x = gx + j * cw
        let y = gy + (n - 1 - i) * ch
        let w = cw - 0.14
        let h = ch - 0.14
        cetz.draw.rect((x + 0.07, y + 0.07), (x + 0.07 + w, y + 0.07 + h),
          radius: 0.09, fill: white, stroke: (paint: ink, thickness: 0.6pt))
        ctxt(x + cw / 2, y + ch / 2 + 0.09,
          text(size: 5pt, weight: "bold", [ОА]))
        ctxt(x + cw / 2, y + ch / 2 - 0.16,
          text(size: 3.6pt, fill: faint, font: "DejaVu Sans Mono", [#i#j]))
      }
    }
    // выходы строк: c(i,0..7) -> OR -> out0[i]
    for i in range(n) {
      let y = gy + (n - 1 - i) * ch + ch / 2
      wline((gx + gw, y), (gx + gw + 0.15, y))
      gate-or(gx + gw + 0.15, y - 0.29, w: 0.7, h: 0.58)
      wline((gx + gw + 0.85, y), (gx + gw + 1.05, y))
      ctxt(gx + gw + 1.15, y,
        text(size: 4.8pt, font: "DejaVu Sans Mono", fill: rgb("#333333"), [out0[#i]]),
        anchor: "west")
    }
    // выходы столбцов: d(0..7,j) -> OR -> out1[j]
    for j in range(n) {
      let x = gx + j * cw + cw / 2
      wline((x, gy), (x, 0.98))
      gate-or-down(x, 0.98, w: 0.6, h: 0.55)
      wline((x, 0.43), (x, 0.30))
      ctxt(x, 0.12,
        text(size: 4.8pt, font: "DejaVu Sans Mono", fill: rgb("#333333"), [out1[#j]]))
    }
  }),
  caption: [Матричная структура 8×8 однородных логических вычислительных ячеек],
)

#ind[Структурная схема процессорного элемента приведена на рисунке 3. Входные
регистры отделяют комбинационную матрицу от источника данных, выходные
регистры фиксируют результат, а автомат `pe_ctrl` управляет разрешениями
записи. Признаки $ZF$ и $CF$ формируются из `regX` комбинационно.]

#figure(
  cetz.canvas(length: 1cm, {
    // внешняя рамка ПЭ
    cetz.draw.rect((2.0, 1.0), (14.9, 7.5), radius: 0.2, fill: none,
      stroke: dashed-ink)
    ctxt(2.15, 7.24, text(size: 8pt, weight: "bold", fill: rgb("#555555"),
      [pe_core — процессорный элемент]), anchor: "west")
    // функциональные блоки
    scheme-box(2.3, 5.7, 2.0, 1.0, [regA], sub: [8 бит])
    scheme-box(2.3, 4.3, 2.0, 1.0, [regB], sub: [8 бит])
    scheme-box(5.0, 4.2, 3.0, 2.7, [oa_matrix], sub: [8×8 ОА], title-size: 10pt)
    ctxt(6.5, 4.58, text(size: 5.5pt, fill: rgb("#555555"), [комбинационная]))
    ctxt(6.5, 4.31, text(size: 5.5pt, fill: rgb("#555555"), [логическая матрица]))
    scheme-box(8.8, 5.7, 1.9, 1.0, [regX], sub: [8 бит])
    scheme-box(8.8, 4.3, 1.9, 1.0, [regY], sub: [8 бит])
    cetz.draw.rect((11.2, 5.6), (13.0, 6.9), radius: 0.18, fill: white,
      stroke: wire-stroke)
    ctxt(12.1, 6.63, text(size: 8pt, weight: "bold", [признаки]))
    ctxt(12.1, 6.28, text(size: 4.8pt, font: "DejaVu Sans Mono",
      fill: rgb("#444444"), [ZF = (regX = 0)]))
    ctxt(12.1, 5.93, text(size: 4.8pt, font: "DejaVu Sans Mono",
      fill: rgb("#444444"), [CF = regX[7]]))
    scheme-box(5.0, 1.7, 3.0, 1.2, [pe_ctrl], sub: [автомат Мура])
    // внешние входы
    ctxt(0.15, 6.2, text(size: 7pt, weight: "bold", font: "DejaVu Sans Mono", [A[7:0]]), anchor: "west")
    warrow(1.4, 6.2, 2.3, 6.2)
    ctxt(0.15, 4.8, text(size: 7pt, weight: "bold", font: "DejaVu Sans Mono", [B[7:0]]), anchor: "west")
    warrow(1.4, 4.8, 2.3, 4.8)
    ctxt(0.15, 2.75, text(size: 7pt, weight: "bold", font: "DejaVu Sans Mono", [op[1:0]]), anchor: "west")
    warrow(1.4, 2.75, 5.0, 2.75)
    ctxt(0.15, 2.25, text(size: 7pt, weight: "bold", font: "DejaVu Sans Mono", [start]), anchor: "west")
    warrow(1.4, 2.25, 5.0, 2.25)
    ctxt(0.15, 0.45, text(size: 7pt, weight: "bold", font: "DejaVu Sans Mono", [clk, reset]), anchor: "west")
    warrow(1.4, 0.45, 5.0, 0.45)
    ctxt(3.2, 0.68, text(size: 5.5pt, fill: rgb("#555555"), [тактирование регистров и автомата]))
    // поток данных
    warrow(4.3, 6.2, 5.0, 6.2)
    ctxt(4.65, 6.36, text(size: 5.5pt, font: "DejaVu Sans Mono", [A]))
    warrow(4.3, 4.8, 5.0, 4.8)
    ctxt(4.65, 4.96, text(size: 5.5pt, font: "DejaVu Sans Mono", [B]))
    warrow(8.0, 6.2, 8.8, 6.2)
    ctxt(8.4, 6.36, text(size: 5.5pt, font: "DejaVu Sans Mono", [out0]))
    warrow(8.0, 4.8, 8.8, 4.8)
    ctxt(8.4, 4.96, text(size: 5.5pt, font: "DejaVu Sans Mono", [out1]))
    warrow(10.7, 6.2, 11.2, 6.2)
    warrow(13.0, 6.2, 14.0, 6.2)
    ctxt(14.05, 6.2, text(size: 6pt, font: "DejaVu Sans Mono", [P[0:1]]), anchor: "west")
    // управляющие сигналы автомата (ортогональная разводка)
    wpath((5.0, 2.6), (4.55, 2.6), (4.55, 5.5), (3.3, 5.5), (3.3, 5.7),
      stroke: dashed-green, color: green)
    ctxt(4.45, 3.95, text(size: 5.5pt, font: "DejaVu Sans Mono", fill: green, [load_a]), anchor: "east")
    wpath((5.0, 2.2), (4.75, 2.2), (4.75, 4.15), (3.9, 4.15), (3.9, 4.3),
      stroke: dashed-green, color: green)
    ctxt(4.9, 3.55, text(size: 5.5pt, font: "DejaVu Sans Mono", fill: green, [load_b]), anchor: "west")
    wpath((8.0, 2.65), (8.35, 2.65), (8.35, 4.05), (9.2, 4.05), (9.2, 4.3),
      stroke: dashed-green, color: green)
    ctxt(8.5, 3.55, text(size: 5.5pt, font: "DejaVu Sans Mono", fill: green, [load_out]), anchor: "west")
    // служебные выходы автомата
    ctxt(8.55, 2.65, text(size: 5.5pt, font: "DejaVu Sans Mono", [busy → P[2]]), anchor: "west")
    ctxt(8.55, 2.30, text(size: 5.5pt, font: "DejaVu Sans Mono", [done → P[3]]), anchor: "west")
  }),
  caption: [Структурная схема процессорного элемента `pe_core`],
)

= Граф и таблица переходов управляющего автомата
#ind[Управляющий автомат `pe_ctrl` имеет пять состояний; граф переходов
показан на рисунке 4. Состояние `WAIT` защищает от повторного запуска при
удержании `start`.]

#figure(
  cetz.canvas(length: 1cm, {
    scheme-box(0.4, 4.3, 2.8, 1.2, [IDLE], sub: [busy=0 done=0],
      title-size: 9pt, sub-size: 5pt)
    scheme-box(4.0, 4.3, 2.8, 1.2, [LOAD], sub: [load_a=load_b=1],
      title-size: 9pt, sub-size: 5pt)
    scheme-box(7.6, 4.3, 2.8, 1.2, [CALC], sub: [load_out=1 busy=1],
      title-size: 9pt, sub-size: 5pt)
    scheme-box(11.2, 4.3, 2.8, 1.2, [DONE], sub: [done=1 busy=1],
      title-size: 9pt, sub-size: 5pt)
    scheme-box(7.6, 1.2, 2.8, 1.2, [WAIT], sub: [busy=0 done=0],
      title-size: 9pt, sub-size: 5pt)
    // переходы
    warrow(3.2, 4.9, 4.0, 4.9)
    ctxt(3.6, 5.08, text(size: 6pt, fill: rgb("#333333"), [start=1]))
    wpath((1.0, 5.5), (1.0, 6.1), (2.2, 6.1), (2.2, 5.5))
    ctxt(1.6, 6.3, text(size: 6pt, fill: rgb("#333333"), [start=0]))
    warrow(6.8, 4.9, 7.6, 4.9)
    warrow(10.4, 4.9, 11.2, 4.9)
    warrow(12.2, 4.3, 9.2, 2.4)
    ctxt(11.35, 3.62, text(size: 6pt, fill: rgb("#333333"), [start=1]), anchor: "west")
    wpath((12.6, 5.5), (12.6, 6.95), (2.7, 6.95), (2.7, 5.5))
    ctxt(7.65, 7.15, text(size: 6pt, fill: rgb("#333333"), [start=0 (результат принят)]))
    wpath((7.6, 1.8), (1.0, 1.8), (1.0, 4.3))
    ctxt(4.3, 1.55, text(size: 6pt, fill: rgb("#333333"), [!start]))
    wpath((8.3, 1.2), (8.3, 0.45), (9.7, 0.45), (9.7, 1.2))
    ctxt(10.05, 0.70, text(size: 6pt, fill: rgb("#333333"), [start=1]), anchor: "west")
  }),
  caption: [Граф переходов управляющего автомата `pe_ctrl`],
)

#tabcap(3, [Таблица переходов и выходов управляющего автомата])

#table(
  columns: (auto, auto, auto, auto, auto, auto, auto, auto),
  align: center + horizon,
  table.header(
    [*Состояние*], [*Условие*], [*Следующее*],
    [*load_a*], [*load_b*], [*load_out*], [*done*], [*busy*],
  ),
  [IDLE], [start = 1], [LOAD], [0], [0], [0], [0], [0],
  [IDLE], [start = 0], [IDLE], [0], [0], [0], [0], [0],
  [LOAD], [—], [CALC], [1], [1], [0], [0], [1],
  [CALC], [—], [DONE], [0], [0], [1], [0], [1],
  [DONE], [start = 1], [WAIT], [0], [0], [0], [1], [1],
  [DONE], [start = 0], [IDLE], [0], [0], [0], [1], [1],
  [WAIT], [start = 1], [WAIT], [0], [0], [0], [0], [0],
  [WAIT], [start = 0], [IDLE], [0], [0], [0], [0], [0],
)

#ind[Кодирование состояний: `IDLE = 000`, `LOAD = 001`, `CALC = 010`,
`DONE = 011`, `WAIT = 100`. Импульс `done` длится один такт — только в
состоянии `DONE`; `busy` высок в состояниях `LOAD`, `CALC` и `DONE`.]

= Временные диаграммы
#ind[Диаграммы (рисунок 5) получены моделированием ПЭ в Icarus Verilog; трасса
`build/pe_trace.csv` автоматически преобразуется в SVG скриптом
`scripts/wave_svg.py`, поэтому диаграмма соответствует текущему исходнику.]

#figure(
  image("waveform.svg", width: 100%),
  caption: [Временные диаграммы работы процессорного элемента],
)

#ind[На диаграмме показаны сброс, операции $op = 0, 1, 2, 3$ и удержание
`start`: `busy` поднимается на такте `LOAD`, `done` появляется на один такт в
`DONE`, повторного запуска при удержании `start` нет, а `regX` и `regY`
меняются только по разрешению `load_out`.]

= Реализация на ПЛИС
#ind[Проект собран в САПР Quartus II 13.1 для ПЛИС Cyclone III
EP3C5E144C8N. Верхний уровень `lr3_top` использует библиотечные модули стенда
`USBBridge.vhd`, вспомогательные модули USB и `PLL1.tdf` без изменений;
тактирование 25 МГц делится до 1 МГц. Результаты компиляции приведены в
таблице 4.]

#block(breakable: false)[
#tabcap(4, [Результаты компиляции проекта в Quartus II 13.1])

#table(
  columns: (1fr, auto),
  align: (left + horizon, right + horizon),
  table.header([*Параметр*], [*Значение*]),
  [Семейство / ПЛИС], [Cyclone III / EP3C5E144C8N],
  [Тактирование], [PLL1: 25 МГц / 25 = 1 МГц],
  [Логических элементов], [257 / 5136 (5 %)],
  [Триггеров], [173 / 5560 (3 %)],
  [Выводов], [22 / 95 (23 %)],
  [Ошибок компиляции], [0],
)
]

#ind[Сборка и прошивка выполняются командами:]

```bash
source ../.env
cd fpga && quartus_sh --flow compile lr3
quartus_pgm -c "USB-Blaster [3-1]" -m JTAG \
  -o "p;output_files/lr3.sof"
```

#ind[Карта подключения ПЭ к шинам лабораторного интерфейса приведена в
таблице 5. Шина `Y` внутри `USBBridge` стробируется сигналом `OClk`
($Y = "DOY" ∧ "OClk"$), поэтому `start = Y[2]` действует только при
$OClk = 1$.]

#block(breakable: false)[
#tabcap(5, [Подключение процессорного элемента к шинам проекта])

#table(
  columns: (auto, auto, 1fr),
  align: (center + horizon, left + horizon, left + top),
  table.header([*Сигнал ПЭ*], [*Источник / приёмник*], [*Назначение*]),
  [`a[7:0]`], [`BusIn[7:0]`], [операнд A],
  [`b[7:0]`], [`BusIn[15:8]`], [операнд B],
  [`op[0]`], [`Y[0]`], [младший разряд кода операции],
  [`op[1]`], [`Y[1]`], [старший разряд кода операции],
  [`start`], [`Y[2]`], [запуск (стробируется `OClk`)],
  [`regX[7:0]`], [`BusOut[7:0]`], [результат операции 1],
  [`regY[7:0]`], [`BusOut[15:8]`], [результат операции 2],
  [`ZF`], [`P[0]`], [признак нуля],
  [`CF`], [`P[1]`], [признак знака, `regX[7]`],
  [`busy`], [`P[2]`], [ПЭ занят],
  [`done`], [`P[3]`], [импульс готовности],
)
]

#ind[Светодиодная индикация (светодиоды стенда активны низким уровнем):
`led0 = regX[0]`, `led1 = regY[0]`, `led2 = ZF`, `led3 = CF`,
`led4 = busy`, `led5 = done`, `led6 = OClk`, `led7 = Mode`. Выходные регистры
`regX` и `regY` сохраняют результат до следующей операции, поэтому шина
`BusOut` устойчива к моменту строба `Z`, защёлкивающего результат в мосте.]

= Лабораторный интерфейс
#ind[Проверка выполнена на стенде miniDiLaB-CIII. Перемычки в положении (а)
«BLASTER»: `TYPE` замкнут, `MODE` — на паре, ближайшей к USB-разъёму. Прошивка
`lr3.sof` завершилась сообщением `Configuration succeeded -- 1 device(s)
configured`, JTAG ID `0x020F10DD`, checksum `0x000BDF08`, 0 ошибок; журнал —
`docs/evidence/program.log`. После прошивки перемычки переведены в положение
(б) без отключения USB и без нажатия `RESET`: мост `USBBridge` доступен
программе SchemKP, JTAG-цепочка при этом не отвечает, что для режима (б)
штатно.]

#figure(
  image("evidence/program_terminal_lab3.png", width: 100%),
  caption: [Прошивка ПЛИС: вывод `quartus_pgm` (JTAG ID `0x020F10DD`,
    `Configuration succeeded`)],
)

#ind[Через SchemKP/CLI выполнено 544 проверки: для `op = 0` перебраны все 256
значений $A$ при $B = 00$ и все 256 значений $B$ при $A = 00$, а для восьми
граничных пар $(A,B)$ — все четыре кода операции. Сверялись `BusOut`
(`regX`/`regY`), `ZF` и `CF`. Получено `PASS: 544/544 lab3 CLI checks`
(`docs/evidence/cli_test.log`); типичные результаты приведены в таблице 6 и
совпадают с ручным расчётом и моделированием. Импульс `done` и `busy`
подтверждены моделированием и временными диаграммами.]

#tabcap(6, [Результаты проверки ЛР3 на прошитой ПЛИС])

#table(
  columns: (auto, auto, auto, auto, auto, auto, auto, auto),
  align: center + horizon,
  table.header(
    [*op*], [*A*], [*B*], [*regX*], [*regY*], [*ZF*], [*CF*], [*BusOut*],
  ),
  [00], [`00`], [`00`], [`00`], [`00`], [1], [0], [`00000000`],
  [00], [`A5`], [`00`], [`A5`], [`00`], [0], [1], [`000000A5`],
  [00], [`00`], [`5A`], [`FF`], [`00`], [0], [1], [`000000FF`],
  [01], [`A5`], [`00`], [`00`], [`FF`], [1], [0], [`0000FF00`],
  [10], [`00`], [`5A`], [`FF`], [`FF`], [0], [1], [`0000FFFF`],
  [11], [`0F`], [`F0`], [`FF`], [`FF`], [0], [1], [`0000FFFF`],
)

#figure(
  image("evidence/interface_lab3.png", width: 100%),
  caption: [Окно SchemKP после операции `op = 0`, `A = A5`, `B = 00`:
    `ШиВых = 000000A5`, `P1 = 1` (CF)],
)

= Выводы
#ind[В ходе лабораторной работы спроектирован процессорный элемент на основе
матричной структуры 8×8 однородных логических вычислительных ячеек по
варианту 19. Функция задания после минимизации имеет вид
$F = a ∨ b ∨ ¬x ∨ y$; матрица формирует результаты
$"out0"[i] = limits(⋁)_j (X ∧ F_(i j))$ и
$"out1"[j] = limits(⋁)_i (Y ∧ F_(i j))$. Разработан управляющий автомат с
состояниями `IDLE → LOAD → CALC → DONE` и служебным `WAIT`, вырабатывающий
разрешения записи `load_a`, `load_b`, `load_out`, сигналы `busy`, `done` и
признаки $ZF = (regX = 0)$, $CF = regX[7]$.]

#ind[Самопроверяющийся тест-бенч выполнил 657335 проверок и дал
`PASS: 657335/657335 checks`. Проект собран в Quartus II 13.1 без ошибок:
257 логических элементов (5 %), 173 триггера, 22 вывода. Битстрим `lr3.sof`
прошит на стенде miniDiLaB-CIII (`Configuration succeeded`, JTAG ID
`0x020F10DD`, checksum `0x000BDF08`); после перевода перемычек в режим (б)
через SchemKP/CLI выполнено 544 проверки — `PASS: 544/544 lab3 CLI checks`.
На стенде подтверждены `regX`, `regY`, `ZF` и `CF` для всех четырёх кодов
операции; `done` и `busy` проверены моделированием.]

#ind[Отдельный практический вывод: конфигурация ПЛИС в SRAM энергозависима,
а кнопка `RESET` стенда её очищает, поэтому последовательность работы —
прошивка в положении (а), перестановка перемычек в (б), проверка; при потере
конфигурации цикл повторяется.]

#pagebreak(weak: true)
#heading(level: 1, numbering: none)[Приложение А. Отличия от методики]
#ind[Ряд пунктов методики выполнен иначе; отличия не влияют на результат и
связаны с требованием использовать в лабораторных работах SystemVerilog и
работой под Linux.]

#block(breakable: false)[
#tabcap(7, [Отличия реализации от методики])

#table(
  columns: (1fr, 1fr),
  align: (left + top, left + top),
  table.header([*Пункт методики*], [*Реализация в работе*]),
  [Схема в графическом редакторе (`.bdf`)],
  [SystemVerilog: `src/*.sv`],
  [`SchemKP.exe` (Windows)],
  [кроссплатформенный `schemkp-gui`/CLI; прошивка и проверка на стенде выполнены],
  [PLL из MegaWizard],
  [готовый модуль `PLL1` из заготовки (AHDL), без изменений],
  [`USBBridge` из заготовки],
  [использован без изменений (VHDL)],
)
]

#pagebreak(weak: true)
#heading(level: 1, numbering: none)[Приложение Б. Исходный код на SystemVerilog]

#ind[Процессорный элемент и его окружение описаны на SystemVerilog; ниже
приведены полные исходные тексты без сокращений. Комментарии в коде — на
русском языке. Листинги читаются компилятором отчёта прямо из файлов проекта,
поэтому приложение всегда соответствует собранной версии.]

#heading(level: 2, numbering: none)[Б.1 Модуль ячейки]

#ind[Модуль `oa_cell` реализует формулу варианта 19. Члены формулы записаны
раздельно, как в задании; их свёртку к $F = a ∨ b ∨ ¬x ∨ y$ выполняет
синтезатор.]

#lscap([Б.1], [Модуль логической вычислительной ячейки — `src/oa_cell.sv`])
#sv-listing("../src/oa_cell.sv")

#pagebreak(weak: true)
#heading(level: 2, numbering: none)[Б.2 Матричная структура]

#ind[Модуль `oa_matrix` соединяет 64 ячейки в матрицу 8×8 и выполняет свёртку
выходов по строкам и столбцам.]

#lscap([Б.2], [Матричная структура 8×8 — `src/oa_matrix.sv`])
#sv-listing("../src/oa_matrix.sv")

#pagebreak(weak: true)
#heading(level: 2, numbering: none)[Б.3 Управляющий автомат]

#ind[Модуль `pe_ctrl` содержит явное кодирование состояний, таблицу переходов
и выходы разрешения записи.]

#lscap([Б.3], [Управляющий автомат — `src/pe_ctrl.sv`])
#sv-listing("../src/pe_ctrl.sv")

#pagebreak(weak: true)
#heading(level: 2, numbering: none)[Б.4 Процессорный элемент]

#ind[Модуль `pe_core` объединяет входные регистры, матрицу, выходные регистры,
признаки и управляющий автомат.]

#lscap([Б.4], [Процессорный элемент — `src/pe_core.sv`])
#sv-listing("../src/pe_core.sv")

#pagebreak(weak: true)
#heading(level: 2, numbering: none)[Б.5 Верхний уровень проекта]

#ind[Модуль `lr3_top` связывает ПЭ с мостом `USBBridge` и модулем `PLL1`.
Библиотечные модули стенда использованы без изменений.]

#lscap([Б.5], [Верхний уровень проекта — `src/lr3_top.sv`])
#sv-listing("../src/lr3_top.sv")

#pagebreak(weak: true)
#heading(level: 2, numbering: none)[Б.6 Тест-бенч]

#ind[Тест-бенч `tb_pe` перебирает все пары $A$, $B$ для $op = 0$, проверяет
направленные наборы для остальных операций, значения регистров, признаки,
длительность `done` и последовательность `busy`. Моделирование завершается
сообщением `PASS: 657335/657335 checks`.]

#lscap([Б.6], [Самопроверяющийся тест-бенч — `sim/tb_pe.sv`])
#sv-listing("../sim/tb_pe.sv")
