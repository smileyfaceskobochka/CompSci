// Общий стилевой модуль для отчётов по лабораторным работам.
//
// Порт преамбулы из LaTeX-отчётов репозитория на Typst:
//   extarticle 14pt, A4, поля 20/20/30/15 мм, межстрочный интервал 1.5,
//   красная строка 1.25 см, T2A + babel russian, заголовки \normalsize\bfseries,
//   подписи "Рисунок N --- ..." / "Таблица N --- ...", minted, hyperref.
//
// Использование:
//   #import "/labs/style/lab-style.typ": lab-doc
//   #show: lab-doc.with(title: "...", author: "...")
//
// Компиляция (корень задаётся, чтобы работали абсолютные импорты):
//   typst compile --root . labs/OSArch/lab2/report.typ

// Liberation Serif — свободная метрически совместимая замена Times New
// Roman (SIL OFL), которую подставляет fontconfig по умолчанию для «Times New
// Roman». Nimbus Roman No. 9 L даёт тот же результат.
#let serif = "Liberation Serif"
#let mono = "DejaVu Sans Mono"

#let blue = rgb("#0000ff")

// Горячие клавиши и имена полей — моноширинным, без заливки.
#let key(body) = text(font: mono, size: 0.92em, body)

// Отступ красной строки и поля страницы — как в оригинальных отчётах.
#let red-line = 1.25cm
#let page-margin = (top: 20mm, bottom: 20mm, left: 30mm, right: 15mm)

// --- заголовки -------------------------------------------------------------
// titlesec: \titleformat{\section}{\normalsize\bfseries}{\thesection}{1em}{}
// то есть все уровни одинакового кегля, полужирные, с номером и зазором 1em.

#let heading-typography(it) = {
  set text(weight: "bold", size: 14pt * 0.88)
  set block(above: 1.7em, below: 0.9em)
  it
}

// --- отступ первой строки после заголовка ---------------------------------
// Эквивалент пакета `indentfirst` из LaTeX-преамбулы.
//
// Typst 0.15 сбрасывает `par.first-line-indent` после *любого* блочного
// элемента (заголовка, блока, рисунка, таблицы), поэтому абзац, идущий сразу
// после заголовка, автоматически остаётся без красной строки. Обойти это
// нельзя ни set-правилом, ни show-правилом на `heading` — сброс заложен в сам
// элемент. Поэтому после заголовка первый абзац оборачивается в `#ind[...]`.

#let par-spacing = 0.85em

// `above` = `below` = par-spacing: каждый `ind` — самостоятельный блок, и
// промежуток нужен с обеих сторон. Внутри блока par.spacing тоже равен
// par-spacing. Нулевые отступы (как было раньше) приводят к наложению строк
// друг на друга: при кегле 14pt и leading 1.5em глифы выше, чем шаг блоков.
#let ind(body) = block(
  width: 100%,
  breakable: true,
  above: par-spacing,
  below: par-spacing,
  stroke: none,
  inset: 0pt,
)[
  #set par(first-line-indent: red-line, spacing: par-spacing)
  #body
]

// --- подписи к рисункам и таблицам ----------------------------------------
// caption: labelsep=endash, name=Рисунок / Таблица

#let figure-caption(it) = align(center)[
  #v(0.35em)
  #block(above: 0.3em, below: 0.9em, width: 100%)[
    #set text(size: 12pt)
    *Рисунок #counter(figure).get().first()* --- #it.body
  ]
]

// У таблиц в Typst нет отдельного элемента `table.caption`, поэтому номер
// подписи передаётся явно — так же, как в отчётах, где использовался
// \caption*{Таблица N --- ...}.
#let tabcap(number, body) = {
  v(0.3em)
  block(above: 0.9em, below: 0.3em, width: 100%)[
    #set text(size: 12pt)
    *Таблица #number* --- #body
  ]
}

// --- оформление титульного листа ------------------------------------------

#let ministry-lines = [
  МИНИСТЕРСТВО НАУКИ И ВЫСШЕГО ОБРАЗОВАНИЯ РОССИЙСКОЙ ФЕДЕРАЦИИ \
  ФЕДЕРАЛЬНОЕ ГОСУДАРСТВЕННОЕ БЮДЖЕТНОЕ ОБРАЗОВАТЕЛЬНОЕ УЧРЕЖДЕНИЕ ВЫСШЕГО ОБРАЗОВАНИЯ \
  «ВЯТСКИЙ ГОСУДАРСТВЕННЫЙ УНИВЕРСИТЕТ» \
  Институт математики и информационных систем \
  Факультет автоматики и вычислительной техники \
  Кафедра электронных вычислительных машин
]

// Линия для подписи/даты. Элемент `line` в Typst блочный и разрывает строку,
// поэтому черта рисуется заливкой `box` — он строчный и не ломает абзац.
#let underline(width: 30mm) = box(
  width: width,
  height: 0.4pt,
  fill: luma(0),
  inset: 0pt,
)

// Строка подписи: черта, затем Ф.И.О. в косых чертах.
// `box` с шириной — блочный элемент, поэтому длинное Ф.И.О. переносится на
// следующую строку и «(подпись)» съезжает. `box(width: auto)` — строчный.
// Ф.И.О. набирается единым «словом»: и пробелы, и переносы внутри строки
// запрещены, иначе длинное имя переносится и подпись съезжает на строку ниже.
#let sigline(name, width: 22mm) = box(width: auto)[
  #h(4mm)
  #box(width: width, height: 0.4pt, fill: luma(0), inset: 0pt)
  /#box[#name.replace(" ", "\u{00a0}")]/
]

// Блок подписей. Вторая колонка фиксированной ширины, иначе «(подпись)»
// наезжает на Ф.И.О. — колонки `auto` подстраиваются под содержимое.
#let sigblock(student, group, teacher) = grid(
  columns: (1fr, 58mm),
  column-gutter: 4mm,
  row-gutter: 5pt,
  align: (left + horizon, left + horizon),
  [Разработал студент гр. #group],
  [#sigline(student)],
  [],
  [#h(3mm) #text(size: 10pt)[(подпись)]],
  [Преподаватель],
  [#sigline(teacher)],
  [],
  [#h(3mm) #text(size: 10pt)[(подпись)]],
)

// `title-page` — титульный лист по образцу существующих отчётов.
// Аргументы: subject (тема), lab-number, discipline, student, group,
// teacher, year, city.
#let title-page(
  subject: "",
  lab-number: 1,
  discipline: "",
  student: "",
  group: "",
  teacher: "",
  year: 2026,
  city: "Киров",
  submit-year: none,
) = {
  let sy = if submit-year == none { year } else { submit-year }
  page(
    numbering: none,
    margin: page-margin,
    [// верхний блок
      #align(center)[#text(size: 12pt)[#ministry-lines]]

      #v(10mm)

      // дата сдачи / проверки — прижато вправо
      #align(right)[
        #text(size: 10pt)[
          Дата сдачи на проверку: \
          «#underline(width: 5mm) / #underline(width: 20mm)» #sy г. \
          Проверено: \
          «#underline(width: 5mm) / #underline(width: 20mm)» #sy г.
        ]
      ]

      #v(1fr)

      // тема работы
      #align(center)[
        #text(size: 14pt)[
          Отчёт по лабораторной работе №#lab-number \
          по дисциплине \
          «#discipline» \
          #subject
        ]
      ]

      #v(20mm)

      // подписи
      #sigblock(student, group, teacher)

      #v(6mm)

      #grid(
        columns: (auto, 1fr, auto),
        column-gutter: 4mm,
        align: (left + horizon, left + horizon, right + horizon),
        [Работа защищена],
        [],
        [«#underline(width: 5mm) / #underline(width: 30mm)» #year г.],
      )

      #v(1fr)

      #align(center)[#city \ #year]
    ],
  )
}

// --- основной документ -----------------------------------------------------

#let lab-doc(title: none, author: none, body) = {
  set document(title: title, author: author)
  set page(paper: "a4", margin: page-margin, numbering: "1")
  set text(font: serif, size: 14pt, lang: "ru")
  set par(
    first-line-indent: red-line,
    justify: true,
    spacing: par-spacing,
    leading: 1.5em,
  )

  // заголовки: все уровни \normalsize\bfseries с номером и зазором 1em
  show heading.where(level: 1): heading-typography
  show heading.where(level: 2): heading-typography
  show heading.where(level: 3): heading-typography

  // подписи
  show figure.caption: figure-caption

  // minted -> моноширинный блок
  show raw: set text(font: mono, size: 10pt)
  show raw.where(block: true): it => block(
    width: 100%,
    fill: luma(245),
    inset: 8pt,
    radius: 3pt,
    above: 0.7em,
    below: 0.7em,
    it,
  )

  // hyperref: colorlinks, linkcolor=black, urlcolor=blue.
  // Set-правило (а не show-функция) — иначе заливка «утекает» на соседний текст.
  show link: set text(fill: blue)

  // списки: itemize с меткой "--", enumerate с "1."
  // spacing 0.25em при leading 1.5em склеивал пункты вплотную — 0.9em даёт
  // такой же промежуток, как между обычными абзацами.
  set list(indent: red-line, marker: [--], spacing: 0.9em, body-indent: 0.6em)
  set enum(indent: red-line, numbering: "1.", spacing: 0.9em, body-indent: 0.6em)

  // выключные формулы — отдельные блоки, им нужен воздух сверху и снизу
  show math.equation.where(block: true): set block(above: 0.9em, below: 0.9em)

  // таблицы
  set table(
    stroke: 0.4pt + luma(120),
    inset: 5pt,
    align: center + horizon,
  )

  body
}
