// -----------------------------------------------------------------------------
// Лабораторная работа №3 (ЛР-3), вариант 19 — верхний уровень проекта
//
// Структура:
//   clk_25mhz --> PLL1 (25 МГц / 25 = 1 МГц) --> USBBridge.CLKIN
//   FT245R (USB) <--> USBBridge <--> процессорный элемент pe_core
//
// Карта шин лабораторного интерфейса:
//   BusIn[7:0]   -> A          (операнд A)
//   BusIn[15:8]  -> B          (операнд B)
//   Y[0]         -> op[0]      (младший разряд кода операции)
//   Y[1]         -> op[1]      (старший разряд кода операции)
//   Y[2]         -> start      (запуск ПЭ; шина Y стробируется OClk)
//   BusOut[7:0]  -> regX       (результат операции 1)
//   BusOut[15:8] -> regY       (результат операции 2)
//   P[0]         -> ZF         (признак нуля)
//   P[1]         -> CF         (признак знака, regX[7])
//   P[2]         -> busy       (ПЭ занят)
//   P[3]         -> done       (импульс готовности результата)
//
// Так как USBBridge формирует Y = DOY & OClk, сигнал start действует только
// при OClk = 1. Автомат ПЭ запускается один раз на каждое удержание start и
// после завершения ждёт его снятия (состояние WAIT), поэтому удержание OClk
// не вызывает повторных запусков.
//
// Индикация на светодиодах (на стенде светодиоды активны низким уровнем):
//   led0 = regX[0]   led1 = regY[0]
//   led2 = ZF        led3 = CF
//   led4 = busy      led5 = done
//   led6 = OClk      led7 = Mode
// -----------------------------------------------------------------------------
module lr3_top (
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

    logic [7:0]  regX, regY;
    logic        zf, cf, busy, done;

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

    // Процессорный элемент.
    pe_core u_pe (
        .clk   (clk_1mhz),
        .reset (reset),
        .start (y[2]),
        .a     (busin[7:0]),
        .b     (busin[15:8]),
        .op    (y[1:0]),
        .regX  (regX),
        .regY  (regY),
        .ZF    (zf),
        .CF    (cf),
        .busy  (busy),
        .done  (done)
    );

    assign busout = {16'b0, regY, regX};
    assign p8     = {4'b0, done, busy, cf, zf};

    // 1 — светодиод горит; на стенде светодиоды активны низким уровнем,
    // поэтому инверсия.
    assign led = ~{mode, oclk, done, busy, cf, zf, regY[0], regX[0]};

endmodule
