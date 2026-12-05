// -----------------------------------------------------------------------------
// Лабораторная работа №2 (ЛР-2), вариант 19 — верхний уровень проекта
//
// Структура (по методическим указаниям «Первый цикл лабораторных работ ПЛИС»):
//
//   clk_25mhz --> PLL1 (25 МГц / 25 = 1 МГц) --> USBBridge.CLKIN
//
//   FT245R (USB) <--> USBBridge <--> матрица 8x8 (oa_matrix)
//
// Подключение матрицы к шинам моста:
//   BusIn[7:0]  -> A[7:0]   (информационные входы строк)
//   BusIn[15:8] -> B[7:0]   (информационные входы столбцов)
//   Y[0]        -> X        (выбор операции 1)
//   Y[1]        -> Y        (выбор операции 2)
//   BusOut[7:0]  = out0[7:0]   (результаты c, ИЛИ по строкам)
//   BusOut[15:8] = out1[7:0]   (результаты d, ИЛИ по столбцам)
//   P[15:0]      = {out1, out0}
//
// Индикация на светодиодах (на стенде светодиоды активны низким уровнем):
//   led0 = out0[0]   led1 = out1[0]
//   led2 = выключен
//   led3 = OClk      led4 = Reset
//   led5 = Z         led6 = X
//   led7 = Mode
// Это повторяет проверки методики для лабораторного интерфейса.
// -----------------------------------------------------------------------------
module lr2_top (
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
    logic        reset, oclk, mode, xs, z;
    logic [31:0] busin;
    logic [31:0] busout;
    logic [63:0] y;
    logic [15:0] p16;
    logic [7:0]  out0, out1;
    logic [7:0]  out0_r, out1_r;

    // Тактирование моста и регистров результата: 25 МГц / 25 = 1 МГц.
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
        .P          ({48'b0, p16}),
        .USB_Data   (usb_d),
        .USB_WR     (usb_wr),
        .USB_RDn    (usb_rdn),
        .Mode       (mode),
        .OClk       (oclk),
        .Reset      (reset),
        .X          (xs),
        .Z          (z),
        .BusIn      (busin),
        .Y          (y)
    );

    // Шина Y внутри USBBridge стробируется сигналом OCLK: Y = DOY & OCLK.
    // Y[0] и Y[1] — управляющие входы матрицы; они общие для всех ячеек.
    oa_matrix u_matrix (
        .A    (busin[7:0]),
        .B    (busin[15:8]),
        .X    (y[0]),
        .Y    (y[1]),
        .out0 (out0),
        .out1 (out1)
    );

    // Результат фиксируется по фронту 1 МГц, пока OCLK = 1, и хранится до
    // следующего строба: мост запоминает BusOut по спаду сигнала Z.
    always_ff @(posedge clk_1mhz or posedge reset) begin
        if (reset) begin
            out0_r <= {8{1'b0}};
            out1_r <= {8{1'b0}};
        end else if (oclk) begin
            out0_r <= out0;
            out1_r <= out1;
        end
    end

    assign busout = {16'b0, out1_r, out0_r};
    assign p16    = {out1_r, out0_r};

    // 1 — светодиод горит; на стенде светодиоды активны низким уровнем,
    // поэтому инверсия. Младшие биты результатов дублируются на led0/led1.
    assign led = ~{mode, xs, z, reset, oclk, 1'b0, out1_r[0], out0_r[0]};

endmodule
