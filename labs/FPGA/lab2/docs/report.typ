// Отчёт по лабораторной работе №2 (вариант 19)
// «Проектирование и реализация на ПЛИС матричной структуры однородных
//  логических вычислительных ячеек»
//
// Сборка (из корня репозитория CompSci):
//   typst compile --root . labs/FPGA/lab2/docs/report.typ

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
  theme: "Проектирование и реализация на ПЛИС матричной структуры однородных логических вычислительных ячеек (вариант 19)",
  num: 2,
  group: group,
  year: 2026,
)

// Нумерация разделов: «1 Цель работы», «2 Постановка задачи» и т. д.
#set heading(numbering: "1")

#let ind(body) = body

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

#let wdot(x, y) = cetz.draw.circle((x, y), radius: 0.07, fill: ink, stroke: none)

#let gate-and(x, y, w: 1.0, h: 0.85) = {
  let r = h / 2
  let cx = x + w - r
  let cy = y + r
  let pts = ((x, y), (x, y + h), (cx, y + h))
  for (dx, dy) in (
    (0.3827, 0.9239), (0.7071, 0.7071), (0.9239, 0.3827),
    (1.0, 0.0), (0.9239, -0.3827), (0.7071, -0.7071),
    (0.3827, -0.9239), (0.0, -1.0),
  ) {
    pts.push((cx + dx * r, cy + dy * r))
  }
  pts.push((cx, y))
  cetz.draw.line(..pts, close: true, fill: white, stroke: wire-stroke)
}

#let gate-or(x, y, w: 1.4, h: 3.2) = {
  let pts = ()
  let n = 10
  for k in range(0, n + 1) {
    let t = k / n
    let u = 1 - t
    pts.push((
      u * u * x + 2 * u * t * (x + 0.32 * w) + t * t * x,
      u * u * y + 2 * u * t * (y + h / 2) + t * t * (y + h),
    ))
  }
  for k in range(1, n + 1) {
    let t = k / n
    let u = 1 - t
    pts.push((
      u * u * x + 2 * u * t * (x + 0.55 * w) + t * t * (x + w),
      u * u * (y + h) + 2 * u * t * (y + h) + t * t * (y + h / 2),
    ))
  }
  for k in range(1, n + 1) {
    let t = k / n
    let u = 1 - t
    pts.push((
      u * u * (x + w) + 2 * u * t * (x + 0.55 * w) + t * t * x,
      u * u * (y + h / 2) + 2 * u * t * y + t * t * y,
    ))
  }
  cetz.draw.line(..pts, close: true, fill: white, stroke: wire-stroke)
}

#let gate-or-down(x, y, w: 0.55, h: 0.5) = {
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
  cetz.draw.line(..pts, close: true, fill: white, stroke: wire-stroke)
}

#let gate-not(x, y, s: 0.68) = {
  cetz.draw.line((x, y), (x, y + s), (x + s, y + s / 2),
    close: true, fill: white, stroke: wire-stroke)
  cetz.draw.circle((x + s + 0.14, y + s / 2), radius: 0.11, fill: white,
    stroke: wire-stroke)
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
на базе ПЛИС: спроектировать матричную структуру 8×8 из однородных логических
вычислительных ячеек по индивидуальному заданию, реализовать её на ПЛИС,
проверить моделированием, сборкой в Quartus II и прошивкой, оформить
результаты в виде отчёта.]

= Постановка задачи
#ind[В соответствии с вариантом 19 (приложение Б методических указаний)
требуется реализовать логическую вычислительную ячейку, вычисляющую функцию
четырёх переменных

$ F(A, B, C, D) = D ∨ (¬C) ∧ (¬D) ∨ A ∨ B ∨ B ∧ D ∨ B ∧ B ∧ ¬C . $]

#ind[Принято соответствие переменных задания и сигналов ячейки:
$A arrow.r a$, $B arrow.r b$, $C arrow.r x$, $D arrow.r y$. Ячейка имеет
информационные входы $a$, $b$, управляющие входы $x$, $y$ и выходы $c$, $d$;
операция 1 даёт $c = x ∧ F$, операция 2 — $d = y ∧ F$.]

#ind[Из таких ячеек нужно собрать однородную матрицу 8×8. Ячейка $(i,j)$
получает $a = A[i]$, $b = B[j]$, а управляющие сигналы $x = X$, $y = Y$ —
общие для всей матрицы. Результаты свёртываются:]

$ "out0"[i] = c_(i,0) ∨ … ∨ c_(i,7), quad
  "out1"[j] = d_(0,j) ∨ … ∨ d_(7,j) . $

#ind[Дополнительно требуется:]

+ собрать матрицу параметрически из одинаковых экземпляров `oa_cell`;
+ встроить матрицу в проект с лабораторным USB-мостом `USBBridge` и `PLL1`;
+ проверить ячейку и матрицу самопроверяющимся тест-бенчем;
+ собрать проект в САПР Quartus II, прошить ПЛИС и оформить отчёт.

= Краткие теоретические сведения
#ind[Матричная структура — регулярный набор однородных вычислительных ячеек,
расположенных в узлах двумерной сетки. В работе используется сетка 8×8:
64 ячейки, 8 строк и 8 столбцов. Каждая ячейка — комбинационный узел с
информационными входами $a$, $b$ и управляющими входами $x$, $y$. Вход $a$
связан со строкой, вход $b$ — со столбцом: ячейка $(i,j)$ получает $A[i]$ и
$B[j]$. Управляющие сигналы $X$ и $Y$ общие для всей матрицы и выбирают
выполняемую операцию.]

#ind[Однородность означает, что все 64 экземпляра — это один и тот же модуль
`oa_cell` с одинаковыми портами и внутренней структурой; различаются только
связи с внешними шинами. Выходы $c$ объединяются по строкам в $"out0"[i]$,
выходы $d$ — по столбцам в $"out1"[j]$. Формула варианта записана в базисе
И/ИЛИ/НЕ и отображается на LUT-таблицы ПЛИС Cyclone III, поэтому важна её
минимальная форма.]

#tabcap(1, [Законы булевой алгебры, использованные при упрощении])

#table(
  columns: (auto, 1fr),
  align: (left + top, left + top),
  table.header([*Закон*], [*Формула*]),
  [Идемпотентность], [$X ∨ X = X$; $X ∧ X = X$],
  [Противоречие], [$X ∧ ¬X = 0$],
  [Исключённое третье], [$X ∨ ¬X = 1$],
  [Поглощение], [$X ∨ X ∧ Y = X$; $X ∧ (X ∨ Y) = X$],
  [Нейтральный элемент], [$X ∨ 0 = X$; $X ∧ 1 = X$],
)

= Упрощение функции варианта 19
#ind[Исходная формула варианта 19 с учётом соответствия переменных:]

$ F = y ∨ (¬x ∧ ¬y) ∨ a ∨ b ∨ (b ∧ y) ∨ (b ∧ b ∧ ¬x) . $

#ind[Упрощение выполняется последовательно:]

+ $b ∧ b = b$, поэтому $b ∧ b ∧ ¬x = b ∧ ¬x$;
+ члены $b ∧ y$ и $b ∧ ¬x$ поглощаются членом $b$:
  $b ∨ b ∧ y = b$, $b ∨ b ∧ ¬x = b$;
+ $y ∨ (¬x ∧ ¬y) = (y ∨ ¬x) ∧ (y ∨ ¬y) = y ∨ ¬x$ — раскрытие по
  дистрибутивности и закон исключённого третьего.

#ind[Окончательно: $F = a ∨ b ∨ ¬x ∨ y$. Подстановка в формулы операций
даёт]

$ c = x ∧ (a ∨ b ∨ y), quad d = y ∧ (a ∨ b ∨ ¬x ∨ y) = y . $

#ind[Выход операции 2 совпадает с управляющим сигналом $y$ — это следствие
поглощения $y ∧ (y ∨ …) = y$, а не упрощение «под ответ».]

= Ручной расчёт контрольного примера
#ind[Пример 1: $a = 0$, $b = 0$, $x = 1$, $y = 0$. По минимальной форме
$F = 0$, $c = x ∧ F = 0$, $d = y ∧ F = 0$. Это единственный набор из 16,
на котором $F = 0$.]

#ind[Пример 2: $a = 1$, $b = 0$, $x = 1$, $y = 0$. Тогда $F = 1$,
$c = 1$, $d = 0$.]

#ind[Пример 3: $a = 0$, $b = 0$, $x = 0$, $y = 0$. Член $¬x ∧ ¬y = 1$,
поэтому $F = 1$, но $c = x ∧ F = 0$ и $d = y ∧ F = 0$. Пример показывает,
что значения $F$ и выходов различаются: управляющие сигналы $x$, $y$
разрешают соответствующие операции.]

= Таблица истинности ячейки
#ind[Полная таблица истинности содержит 16 наборов. Значения $F$ вычислены по
минимизированной формуле, значения выходов — по формулам $c = x ∧ F$ и
$d = y ∧ F$.]

#tabcap(2, [Таблица истинности ячейки (вариант 19)])

#let tt = range(16).map(i => {
  let a = calc.rem(calc.floor(i / 8), 2)
  let b = calc.rem(calc.floor(i / 4), 2)
  let x = calc.rem(calc.floor(i / 2), 2)
  let y = calc.rem(i, 2)
  let f = if x == 0 { 1 } else if a + b + y > 0 { 1 } else { 0 }
  (str(i), str(a), str(b), str(x), str(y), str(f), str(x * f), str(y * f))
})

#align(center)[
  #table(
    columns: 8,
    align: center + horizon,
    table.header(
      [*№*], [*a*], [*b*], [*x*], [*y*], [*F*], [*c*], [*d*],
    ),
    ..tt.flatten(),
  )
]

#ind[Таблица проверена автоматически исчерпывающим тест-бенчем
(`sim/tb_lr2.sv`): прямая проверка ячейки даёт 16/16 наборов, проверка
матрицы — 262144/262144 векторов. Для матрицы справедливо
$"out0"[i] = X ∧ (A[i] ∨ Y ∨ B[0] ∨ … ∨ B[7])$, $"out1"[j] = Y$: это
следствие $c = X ∧ (A[i] ∨ B[j] ∨ Y)$ и $d = Y$.]

#pagebreak(weak: true)
= Функциональная и принципиальная схемы ячейки
#ind[На рисунке 1 показана функциональная схема по исходной формуле:
шесть членов дизъюнкции реализуются вентилями И и объединяются вентилем ИЛИ.]

#figure(
  cetz.canvas(length: 1cm, {
    ctxt(0.2, 9.15, text(size: 8pt, weight: "bold",
      [Исходная формула: F = y ∨ (¬x ∧ ¬y) ∨ a ∨ b ∨ (b ∧ y) ∨ (b ∧ b ∧ ¬x)]),
      anchor: "west")
    // t1 = y (одновходовый член — прямой провод)
    wline((1.9, 8.20), (7.35, 8.20))
    ctxt(1.8, 8.20, text(size: 5.5pt, font: "DejaVu Sans Mono", [y]), anchor: "east")
    ctxt(3.0, 8.38, text(size: 4.6pt, fill: faint, font: "DejaVu Sans Mono", [t1]))
    // t2 = ¬x ∧ ¬y
    wline((1.9, 6.995), (3.3, 6.995))
    wline((1.9, 7.305), (3.3, 7.305))
    ctxt(1.8, 6.995, text(size: 5.5pt, font: "DejaVu Sans Mono", [¬x]), anchor: "east")
    ctxt(1.8, 7.305, text(size: 5.5pt, font: "DejaVu Sans Mono", [¬y]), anchor: "east")
    gate-and(3.3, 6.775, w: 0.95, h: 0.75)
    wline((4.25, 7.15), (7.35, 7.15))
    ctxt(3.0, 7.60, text(size: 4.6pt, fill: faint, font: "DejaVu Sans Mono", [t2]))
    // t3 = a
    wline((1.9, 6.10), (7.35, 6.10))
    ctxt(1.8, 6.10, text(size: 5.5pt, font: "DejaVu Sans Mono", [a]), anchor: "east")
    ctxt(3.0, 6.28, text(size: 4.6pt, fill: faint, font: "DejaVu Sans Mono", [t3]))
    // t4 = b
    wline((1.9, 5.05), (7.35, 5.05))
    ctxt(1.8, 5.05, text(size: 5.5pt, font: "DejaVu Sans Mono", [b]), anchor: "east")
    ctxt(3.0, 5.23, text(size: 4.6pt, fill: faint, font: "DejaVu Sans Mono", [t4]))
    // t5 = b ∧ y
    wline((1.9, 3.845), (3.3, 3.845))
    wline((1.9, 4.155), (3.3, 4.155))
    ctxt(1.8, 3.845, text(size: 5.5pt, font: "DejaVu Sans Mono", [b]), anchor: "east")
    ctxt(1.8, 4.155, text(size: 5.5pt, font: "DejaVu Sans Mono", [y]), anchor: "east")
    gate-and(3.3, 3.625, w: 0.95, h: 0.75)
    wline((4.25, 4.00), (7.35, 4.00))
    ctxt(3.0, 4.45, text(size: 4.6pt, fill: faint, font: "DejaVu Sans Mono", [t5]))
    // t6 = (b ∧ b) ∧ ¬x — два двухвходовых вентиля И
    wline((1.9, 2.785), (3.3, 2.785))
    wline((1.9, 3.095), (3.3, 3.095))
    ctxt(1.8, 2.785, text(size: 5.5pt, font: "DejaVu Sans Mono", [b]), anchor: "east")
    ctxt(1.8, 3.095, text(size: 5.5pt, font: "DejaVu Sans Mono", [b]), anchor: "east")
    gate-and(3.3, 2.63, w: 0.75, h: 0.64)
    wline((4.05, 2.95), (4.45, 2.95), (4.45, 2.80), (5.00, 2.80))
    wline((4.55, 3.10), (5.00, 3.10))
    ctxt(4.47, 3.10, text(size: 5.5pt, font: "DejaVu Sans Mono", [¬x]), anchor: "east")
    gate-and(5.00, 2.575, w: 0.90, h: 0.75)
    wline((5.90, 2.95), (7.35, 2.95))
    ctxt(3.0, 3.35, text(size: 4.6pt, fill: faint, font: "DejaVu Sans Mono", [t6]))
    // общий вентиль ИЛИ и разветвление F
    gate-or(6.9, 2.55, w: 1.5, h: 6.15)
    let fy = 2.55 + 6.15 / 2
    wline((8.4, fy), (9.4, fy))
    wdot(9.4, fy)
    ctxt(8.55, fy + 0.20, text(size: 8pt, weight: "bold", [F]), anchor: "west")
    wline((9.4, 4.46), (9.4, 6.64))
    // выходные вентили И: c = x & F, d = y & F
    wline((9.4, 6.64), (10.4, 6.64))
    wline((10.0, 6.37), (10.4, 6.37))
    ctxt(9.9, 6.37, text(size: 6pt, font: "DejaVu Sans Mono", [x]), anchor: "east")
    gate-and(10.4, 6.15, w: 0.95, h: 0.75)
    wline((11.35, 6.525), (11.9, 6.525))
    ctxt(12.0, 6.525, text(size: 7.5pt, weight: "bold", [c = x ∧ F]), anchor: "west")
    wline((9.4, 4.46), (10.4, 4.46))
    wline((10.0, 4.12), (10.4, 4.12))
    ctxt(9.9, 4.12, text(size: 6pt, font: "DejaVu Sans Mono", [y]), anchor: "east")
    gate-and(10.4, 3.85, w: 0.95, h: 0.75)
    wline((11.35, 4.225), (11.9, 4.225))
    ctxt(12.0, 4.225, text(size: 7.5pt, weight: "bold", [d = y ∧ F]), anchor: "west")
  }),
  caption: [Функциональная схема ячейки по исходной формуле варианта 19],
)

#ind[После минимизации (рисунок 2) остаётся один вентиль ИЛИ на четыре входа
($a$, $b$, $¬x$, $y$) и два выходных вентиля И; выход $d$ совпадает с $y$.]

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
  caption: [Принципиальная схема ячейки после минимизации: $F = a ∨ b ∨ ¬x ∨ y$,
    $c = x ∧ F$, $d = y ∧ F$],
)

= Структурная схема проекта
#ind[Матрица 8×8 (рисунок 3) состоит из 64 одинаковых блоков `oa_cell`.
Ячейка $(i,j)$ получает $A[i]$ по строке и $B[j]$ по столбцу; выходы $c$
собираются вентилями ИЛИ по строкам, выходы $d$ — по столбцам. Управляющие
сигналы $X$ и $Y$ общие для всех ячеек.]

#figure(
  cetz.canvas(length: 1cm, {
    let n = 8
    let gx = 2.6
    let gy = 1.5
    let cw = 1.05
    let ch = 0.95
    let gw = n * cw
    let gh = n * ch
    ctxt(0.2, 11.15, text(size: 9pt, weight: "bold", [Матричная структура]), anchor: "west")
    ctxt(0.2, 10.8, text(size: 6pt, fill: rgb("#444444"), [в каждой ячейке: a = A[i], b = B[j], x = X, y = Y]), anchor: "west")
    ctxt(0.2, 10.5, text(size: 6pt, fill: rgb("#444444"), [out0[i] = ∨ⱼ c(i,j),  out1[j] = ∨ᵢ d(i,j)]), anchor: "west")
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
          text(size: 3.6pt, fill: faint, font: "DejaVu Sans Mono", [#(i)#(j)]))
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
  caption: [Однородная матричная структура 8×8 со свёрткой результатов
    по строкам и столбцам],
)

#ind[Верхний уровень проекта (рисунок 4) повторяет структуру ЛР1. ПК связан с
микросхемой FT245R по USB; мост `USBBridge` принимает данные и управляющие
сигналы, выдаёт их на шины `BusIn` и `Y`, а результат возвращает в `BusOut` и
`P`. Тактирование выполняется от генератора 25 МГц через `PLL1`, который делит
частоту на 25 и формирует 1 МГц для моста и регистров результата.]

#figure(
  cetz.canvas(length: 1cm, {
    scheme-box(0.4, 5.2, 2.2, 2.0, [ПК], sub: [USB host])
    scheme-box(3.2, 5.2, 2.3, 2.0, [FT245R], sub: [USB 2.0])
    scheme-box(6.1, 5.2, 2.6, 2.0, [USBBridge], sub: [VHDL])
    scheme-box(9.4, 5.2, 3.1, 2.0, [oa_matrix 8×8], sub: [64 × oa_cell])
    scheme-box(3.2, 2.2, 2.3, 1.4, [Генератор], sub: [25 МГц])
    scheme-box(6.1, 2.2, 2.6, 1.4, [PLL1], sub: [делитель 25])
    scheme-box(9.4, 2.2, 3.1, 1.4, [LED0..7], sub: [active-low])
    // интерфейс ПК — FT245R — USBBridge
    warrow(2.6, 6.4, 3.2, 6.4)
    ctxt(2.9, 6.62, text(size: 5.5pt, fill: rgb("#333333"), [USB]))
    warrow(5.5, 6.65, 6.1, 6.65)
    ctxt(5.8, 6.86, text(size: 5.2pt, font: "DejaVu Sans Mono", [D[7:0]]))
    warrow(6.1, 5.85, 5.5, 5.85)
    ctxt(5.8, 5.62, text(size: 5.2pt, font: "DejaVu Sans Mono", [WR, RDn]))
    // мост <-> матрица
    warrow(8.7, 6.78, 9.4, 6.78)
    ctxt(9.05, 6.98, text(size: 5pt, font: "DejaVu Sans Mono", [A[7:0]]))
    warrow(8.7, 6.34, 9.4, 6.34)
    ctxt(9.05, 6.54, text(size: 5pt, font: "DejaVu Sans Mono", [B[7:0]]))
    warrow(8.7, 5.90, 9.4, 5.90)
    ctxt(9.05, 6.08, text(size: 5pt, font: "DejaVu Sans Mono", [X, Y]))
    warrow(9.4, 5.48, 8.7, 5.48)
    ctxt(9.05, 5.26, text(size: 5pt, font: "DejaVu Sans Mono", [out0, out1]))
    // тактирование и светодиоды
    warrow(5.5, 2.9, 6.1, 2.9)
    ctxt(5.8, 3.10, text(size: 5pt, font: "DejaVu Sans Mono", [clk_25mhz]))
    warrow(7.4, 3.6, 7.4, 5.2)
    ctxt(7.55, 4.35, text(size: 5pt, font: "DejaVu Sans Mono", [CLKIN 1 МГц]), anchor: "west")
    warrow(11.0, 5.2, 11.0, 3.6)
    ctxt(11.15, 4.35, text(size: 5pt, font: "DejaVu Sans Mono", [out0[0], out1[0]]), anchor: "west")
    ctxt(11.15, 4.05, text(size: 5pt, font: "DejaVu Sans Mono", [и стробы]), anchor: "west")
  }),
  caption: [Структурная схема проекта `lr2_top`],
)

#ind[Соответствие выводов матрицы и шин проекта приведено в таблице 3.]

#block(breakable: false)[
#tabcap(3, [Подключение матрицы к шинам проекта])

#table(
  columns: (auto, auto, 1fr),
  align: (center + horizon, left + horizon, left + top),
  table.header([*Сигнал матрицы*], [*Источник / приёмник*], [*Назначение*]),
  [`A[7:0]`], [`BusIn[7:0]`], [информационные входы строк],
  [`B[7:0]`], [`BusIn[15:8]`], [информационные входы столбцов],
  [`X`], [`Y[0]`], [управляющий вход, выбор операции 1],
  [`Y`], [`Y[1]`], [управляющий вход, выбор операции 2],
  [`out0[7:0]`], [`BusOut[7:0]`, `P[7:0]`, `LED0`], [результаты $c$, ИЛИ по строкам;
    на `LED0` — младший бит],
  [`out1[7:0]`], [`BusOut[15:8]`, `P[15:8]`, `LED1`], [результаты $d$, ИЛИ по столбцам;
    на `LED1` — младший бит],
)
]

#ind[Результат фиксируется по фронту тактовой частоты 1 МГц, пока сигнал
`OClk` находится в единице, и хранится до следующего строба: мост запоминает
шину `BusOut` по спаду сигнала `Z`. Светодиодная индикация повторяет проверки
методики: `led0` и `led1` показывают младшие биты `out0` и `out1`, `led3` —
`OClk`, `led4` — `Reset`, `led5` — `Z`, `led6` — `X`, `led7` — `Mode`.]

= Временные диаграммы
#ind[Диаграммы (рисунок 5) получены моделированием матрицы в Icarus Verilog;
трасса `build/matrix_trace.csv` автоматически преобразуется в SVG скриптом
`scripts/wave_svg.py`. Шины $A$, $B$, $"out0"$, $"out1"$ показаны в
шестнадцатеричном виде, сигналы $X$ и $Y$ — логическими уровнями.]

#figure(
  image("waveform.svg", width: 100%),
  caption: [Временные диаграммы работы матрицы 8×8],
)

#ind[Сценарий показывает: при $A = B = 0$ результаты нулевые; при $A = 04$,
$X = 1$ активна строка 2 (`out0 = 04`); при $B = 02$, $X = 1$ все строки
включены (`out0 = FF`); при $X = 0$, $Y = 1$ — `out0 = 00`, `out1 = FF`;
при $X = Y = 1$ — `out0 = out1 = FF`; $A = 81$ даёт `out0 = 81`, а
$A = AA$, $B = 55$ — `out0 = FF`.]

= Реализация на ПЛИС
#ind[Проект собран в САПР Quartus II 13.1 для ПЛИС Cyclone III
EP3C5E144C8N. Матрица и верхний уровень описаны на SystemVerilog, библиотечные
модули стенда (`USBBridge.vhd`, вспомогательные модули USB и `PLL1.tdf`)
использованы без изменений. Сборка выполняется командой:]

```bash
source ../.env
cd fpga && quartus_sh --flow compile lr2
```

#ind[Сборка завершилась успешно: 0 ошибок. Основные результаты приведены в
таблице 4.]

#block(breakable: false)[
#tabcap(4, [Результаты компиляции проекта])

#table(
  columns: (1fr, auto),
  align: (left + horizon, right + horizon),
  table.header([*Параметр*], [*Значение*]),
  [Семейство / ПЛИС], [Cyclone III / EP3C5E144C8N],
  [Тактирование], [PLL1: 25 МГц / 25 = 1 МГц],
  [Логических элементов], [224 / 5136 (4 %)],
  [Комбинационных функций], [174 / 5136 (3 %)],
  [Триггеров], [143],
  [Выводов], [22 / 95 (23 %)],
  [PLL], [1 / 2 (50 %)],
  [Ошибок компиляции], [0],
)
]

#ind[Получен файл `lr2.sof`; прошивка ПЛИС и проверка на стенде описаны ниже.]

= Лабораторный интерфейс
#ind[Битстрим `lr2.sof` прошит на стенде miniDiLaB-CIII через встроенный
USB-Blaster: `Configuration succeeded - 1 device(s) configured`, JTAG ID
`0x020F10DD`, checksum `0x000B9786`, 0 ошибок и 0 предупреждений
(`docs/evidence/program.log`).]

#figure(
  image("evidence/program_terminal_lab2.png", width: 100%),
  caption: [Прошивка ПЛИС: вывод `quartus_pgm` (JTAG ID `0x020F10DD`,
    `Configuration succeeded`)],
)

#ind[Функциональная проверка ячейки и матрицы выполнена исчерпывающим
моделированием: `PASS: 16/16 cell vectors, 262144/262144 matrix vectors`.
Для проверки через лабораторный интерфейс SchemKP/CLI перемычки переводятся
в состояние (б) без отключения USB и без нажатия `RESET`; при потере
SRAM-конфигурации `lr2.sof` загружается повторно.]

= Выводы
#ind[В ходе лабораторной работы спроектирована однородная матричная структура
8×8 из логических вычислительных ячеек по варианту 19. Исходная формула
после минимизации сведена к $F = a ∨ b ∨ ¬x ∨ y$; для ячейки получены
$c = x ∧ (a ∨ b ∨ y)$ и $d = y$. Все 64 ячейки — один и тот же модуль
`oa_cell`, поэтому структура однородна и параметрически масштабируема
(`oa_matrix` с параметром `N`).]

#ind[Ручной расчёт контрольных примеров, таблица истинности и исчерпывающее
моделирование подтверждают логику: тест-бенч прошёл 16/16 наборов ячейки и
262144/262144 векторов матрицы (все $2^18$ комбинаций $A$, $B$, $X$, $Y$).
Проект собран в Quartus II 13.1 без ошибок: 224 логических элемента (4 %),
174 комбинационные функции, 143 триггера, 22 вывода, 1 PLL. Битстрим `lr2.sof`
прошит на стенде miniDiLaB-CIII (`Configuration succeeded`, JTAG ID
`0x020F10DD`, checksum `0x000B9786`).]

#ind[Отдельный практический вывод: конфигурация ПЛИС в SRAM энергозависима,
а кнопка `RESET` стенда её очищает, поэтому последовательность работы —
прошивка в положении (а), перестановка перемычек в (б), проверка; при потере
конфигурации цикл повторяется.]

#pagebreak(weak: true)
#heading(level: 1, numbering: none)[Приложение А. Отличия от методики]
#ind[Ряд пунктов методики выполнен иначе; отличия не влияют на логику работы
и связаны с требованием использовать SystemVerilog и работой под Linux.]

#block(breakable: false)[
#tabcap(5, [Отличия реализации от методики])

#table(
  columns: (1fr, 1.15fr),
  align: (left + top, left + top),
  table.header([*Пункт методики*], [*Реализация в работе*]),
  [Схема в редакторе `.bdf`],
  [SystemVerilog-модули в каталоге `src/`],
  [Ручная сборка 64 блоков],
  [параметрический `oa_matrix` с generate-циклами; все экземпляры — `oa_cell`],
  [`SchemKP.exe` и интерфейс стенда],
  [исчерпывающий тест-бенч в Icarus Verilog; `lr2.sof` прошит на стенде],
  [PLL из MegaWizard],
  [готовый модуль `PLL1` из заготовки (AHDL), без изменений],
  [`USBBridge` из заготовки],
  [использован без изменений (VHDL)],
)
]

#pagebreak(weak: true)
#heading(level: 1, numbering: none)[Приложение Б. Исходный код на SystemVerilog]

#ind[Ячейка, матрица, верхний уровень и тест-бенч описаны на SystemVerilog;
ниже приведены полные исходные тексты без сокращений. Комментарии в коде — на
русском языке. Листинги читаются компилятором отчёта прямо из файлов проекта,
поэтому приложение всегда соответствует собранной версии.]

#heading(level: 2, numbering: none)[Б.1 Модуль ячейки]

#ind[Модуль `oa_cell` реализует формулу варианта 19. Члены исходной формулы
записаны раздельно, как в задании; для выходов используется минимизированная
форма $F = a ∨ b ∨ ¬x ∨ y$.]

#lscap([Б.1], [Модуль логической вычислительной ячейки — `src/oa_cell.sv`])
#sv-listing("../src/oa_cell.sv")

#heading(level: 2, numbering: none)[Б.2 Модуль матрицы 8×8]

#ind[Модуль `oa_matrix` параметризован размером $N$ (по умолчанию 8). Циклы
`generate` создают $N^2$ одинаковых экземпляров `oa_cell`; комбинационные
блоки сворачивают выходы $c$ по строкам, а $d$ — по столбцам.]

#lscap([Б.2], [Модуль однородной матрицы — `src/oa_matrix.sv`])
#sv-listing("../src/oa_matrix.sv")

#heading(level: 2, numbering: none)[Б.3 Верхний уровень проекта]

#ind[Модуль `lr2_top` связывает матрицу с мостом `USBBridge`: тактирование
25 МГц делится модулем `PLL1` до 1 МГц, входы матрицы берутся с шин `BusIn` и
`Y`, результаты возвращаются в `BusOut` и `P` и дублируются на светодиоды.]

#lscap([Б.3], [Верхний уровень проекта — `src/lr2_top.sv`])
#sv-listing("../src/lr2_top.sv")

#heading(level: 2, numbering: none)[Б.4 Тест-бенч]

#ind[Тест-бенч `tb_lr2` перебирает все 16 наборов входов отдельной ячейки и
все $2^18$ наборов входов матрицы, сверяя их с эталонной функцией,
записанной по исходной формуле. Моделирование завершается сообщением
`PASS: 16/16 cell vectors, 262144/262144 matrix vectors`.]

#lscap([Б.4], [Самопроверяющийся тест-бенч — `sim/tb_lr2.sv`])
#sv-listing("../sim/tb_lr2.sv")
