// -----------------------------------------------------------------------------
// Лабораторная работа №1 (ЛР-1), вариант 4 — верхний уровень проекта
//
// Структура (по методическим указаниям «Первый цикл лабораторных работ ПЛИС»):
//
//   clk_25mhz --> PLL1 (25 МГц / 25 = 1 МГц) --> USBBridge.CLKIN
//
//   FT245R (USB) <--> USBBridge <--> ячейка пользователя (oa_cell)
//
// Входы ячейки: информационные a, b — от шины входных данных BusIn[1:0],
// управляющие x, y — от шины управления Y[1:2] (как в примере из методики,
// где ячейка подключалась к проводам шин).
//     BusIn[0] -> a    (информационный A)
//     BusIn[1] -> b    (информационный B)
//     Y[1]     -> x    (выбор операции 1)
//     Y[2]     -> y    (выбор операции 2)
//
// Результат ячейки читается с ПК через BusOut[1:0]:
//     BusOut[0] = c, BusOut[1] = d
// и дублируется на P[1:0] (осведомительные сигналы).
//
// Индикация на светодиодах (на стенде светодиоды активны низким уровнем):
//     led0 = c        led1 = d
//     led2 = выключен
//     led3 = OClk     led4 = Reset
//     led5 = Z        led6 = X
//     led7 = Mode
// Это повторяет проверки методики (шаг 19: Reset -> led4, OCLK -> led3,
// X -> led6, Z -> led5, режим «Генератор» -> led7).
// -----------------------------------------------------------------------------
module lr1_top (
    input  logic        clk_25mhz,
    input  logic        mode_usb_n,
    input  logic        usb_txen,
    input  logic        usb_rxfn,
    inout  wire  [7:0]  usb_d,
    output logic        usb_wr,
    output logic        usb_rdn,
    output logic [7:0]  led
);

    logic        clk_1mhz;
    logic        reset, oclk, mode, x, z;
    logic [31:0] busin;
    logic [31:0] busout;
    logic [63:0] y;
    logic [7:0]  p8;

    // Шина Y внутри USBBridge стробируется сигналом OCLK: Y = DOY & OCLK.
    // Поэтому ячейка фиксируется по тактовой частоте 1 МГц, пока OCLK = 1,
    // и результат хранится до следующего строба (мост запоминает шину BusOut
    // по спаду сигнала Z).
    logic c_r, d_r;
    logic a, b, xs, ys, c, d;

    PLL1 pll1 (
        .inclk0 (clk_25mhz),
        .c0     (clk_1mhz)
    );

    USBBridge bridge (
        .CLKIN      (clk_1mhz),
        .mode_usb_n (mode_usb_n),
        .USB_TXEn   (usb_txen),
        .USB_RXFn   (usb_rxfn),
        .RDY        (1'b0),
        .ZF         (1'b0),
        .SF         (1'b0),
        .CF         (1'b0),
        .DIV0       (1'b0),
        .PRS        (1'b0),
        .BusOut     (busout),
        .P          ({56'b0, p8}),
        .USB_Data   (usb_d),
        .USB_WR     (usb_wr),
        .USB_RDn    (usb_rdn),
        .Mode       (mode),
        .OClk       (oclk),
        .Reset      (reset),
        .X          (x),
        .Z          (z),
        .BusIn      (busin),
        .Y          (y)
    );

    assign a  = busin[0];
    assign b  = busin[1];
    assign xs = y[1];
    assign ys = y[2];

    oa_cell u_cell (
        .a (a),
        .b (b),
        .x (xs),
        .y (ys),
        .c (c),
        .d (d)
    );

    always_ff @(posedge clk_1mhz or posedge reset) begin
        if (reset) begin
            c_r <= 1'b0;
            d_r <= 1'b0;
        end else if (oclk) begin
            c_r <= c;
            d_r <= d;
        end
    end

    assign busout = {30'b0, d_r, c_r};
    assign p8     = {6'b0, d_r, c_r};

    // 1 — светодиод горит; на стенде светодиоды активны низким уровнем,
    // поэтому инверсия.
    assign led = ~{mode, x, z, reset, oclk, 1'b0, d_r, c_r};

endmodule
