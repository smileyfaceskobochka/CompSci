// -----------------------------------------------------------------------------
// Сквозной тест полного тракта: хост (как schemkp-gui / SchemKP.exe)
//   -> модель FT245R -> USBBridge (штатный VHDL) -> lr1_top -> oa_cell.
//
// Проверяется:
//   1) протокол моста: [0x80|N, val] — запись, [N, 0x00] — чтение, пары
//      ответов (порядок байтов фиксируется симуляцией и печатается);
//   2) таблица истинности ячейки (16 наборов a,b,x,y) через реальный тракт:
//      BusIn выводится мостом только при OCLK&X, результат защёлкивается
//      по стробу Z и читается из регистра 0x04;
//   3) чтение флагов (0x12), режима (0x13), стробов (0x11), шины P (0x08);
//   4) строб Reset (0x01) обнуляет результат;
//   5) ручной режим стробов (Mode=0) на контрольных наборах.
//
// Запуск: scripts/sim_full.sh
// -----------------------------------------------------------------------------
`timescale 1ns/1ps
module tb_usb;

    // --- такты -----------------------------------------------------------------
    logic clk_25mhz = 1'b0;
    always #20 clk_25mhz = ~clk_25mhz; // 25 МГц

    logic mode_usb_n = 1'b0;           // мост включён (не в сбросе)

    wire logic usb_txen, usb_rxfn, usb_wr, usb_rdn;
    wire [7:0] usb_d;

    // --- тракт -----------------------------------------------------------------
    lr1_top top (
        .clk_25mhz  (clk_25mhz),
        .mode_usb_n (mode_usb_n),
        .usb_txen   (usb_txen),
        .usb_rxfn   (usb_rxfn),
        .usb_d      (usb_d),
        .usb_wr     (usb_wr),
        .usb_rdn    (usb_rdn),
        .led        ()
    );

    // --- модель FT245R (асинхронные FIFO) ---------------------------------------
    // RX-очередь: байты из ПК в ПЛИС. RXF# = 1, когда пусто (мост ждёт).
    // TX-очередь: байты из ПЛИС в ПК; байт защёлкивается по фронту WR#.
    localparam int QN = 1024;
    logic [7:0] rx_q [QN]; integer rx_head = 0, rx_tail = 0;
    logic [7:0] tx_q [QN]; integer tx_head = 0, tx_tail = 0;

    assign usb_txen = 1'b0;                    // TX не переполнен
    assign usb_rxfn = (rx_head == rx_tail);    // 1 = нет данных, мост ждёт

    logic [7:0] rx_front;
    always @(*) rx_front = rx_q[rx_head % QN];
    assign usb_d = ((rx_head != rx_tail) && usb_rdn == 1'b0) ? rx_front : 8'bz;

    // мост забрал байт — снять с шины после фронта RD#
    always @(posedge usb_rdn) begin
        #2;
        if (rx_head != rx_tail) rx_head = rx_head + 1;
    end

    // мост передал байт в ПК: взять данные спустя 2 нс после фронта WR#
    always @(posedge usb_wr) begin
        #2;
        if (usb_d !== 8'bz) begin
            tx_q[tx_tail % QN] = usb_d;
            tx_tail = tx_tail + 1;
        end
    end

    // --- служебное ---------------------------------------------------------------
    int  errors = 0, checked = 0;
    string reply_order = "не определён";

    task automatic push_rx(input logic [7:0] b);
        rx_q[rx_tail % QN] = b;
        rx_tail++;
    endtask

    task automatic pop_tx(output logic [7:0] b);
        b = tx_q[tx_head % QN];
        tx_head++;
    endtask

    function automatic int tx_count();
        return tx_tail - tx_head;
    endfunction

    // запись регистра N — как в инструменте: два байта [0x80|N, val]
    task automatic wr_reg(input logic [7:0] n, input logic [7:0] v);
        push_rx(8'h80 | n);
        push_rx(v);
    endtask

    // чтение регистра N — как в инструменте: [N, 0x00]; возвращает данные
    task automatic rd_reg(input logic [7:0] n, output logic [7:0] data,
                          input int timeout_us = 20);
        int guard = 0;
        logic [7:0] b0, b1;
        push_rx(n);
        push_rx(8'h00);
        do begin
            #1000;
            guard++;
        end while (tx_count() < 2 && guard < timeout_us);
        if (tx_count() < 2) begin
            errors++;
            $display("[%0t] FAIL: нет ответа на чтение 0x%02x", $time, n);
            data = 8'hxx;
            return;
        end
        pop_tx(b0);
        pop_tx(b1);
        if (b0 == n) begin
            data = b1;
            if (reply_order == "не определён") begin
                reply_order = "echo,data";
                $display("[%0t] порядок ответа: [echo, data]", $time);
            end
        end else if (b1 == n) begin
            data = b0;
            if (reply_order == "не определён") begin
                reply_order = "data,echo";
                $display("[%0t] порядок ответа: [data, echo]", $time);
            end
        end else begin
            errors++;
            checked++;
            $display("[%0t] FAIL: чтение 0x%02x — пара %02x %02x",
                     $time, n, b0, b1);
            return;
        end
        checked++;
    endtask

    // ожидание, пока мост разгребёт очередь, + запас
    task automatic drain(input int extra_half_us);
        int guard = 0;
        do begin
            #500;
            guard++;
        end while (rx_head != rx_tail && guard < 200);
        if (rx_head != rx_tail) begin
            errors++;
            $display("[%0t] FAIL: мост не разгребает очередь", $time);
        end
        repeat (extra_half_us) #500;
    endtask

    // --- пакеты как в инструменте --------------------------------------------------
    // ШиВх: 4 регистра (32 бита); bit0=a, bit1=b
    task automatic wr_busin(input logic [31:0] v);
        wr_reg(8'h00, v[7:0]);
        wr_reg(8'h01, v[15:8]);
        wr_reg(8'h02, v[23:16]);
        wr_reg(8'h03, v[31:24]);
        drain(10);
    endtask

    // шина Y: 8 регистров DOY; в байте 0 — Y[0..7]
    task automatic wr_y0(input logic [7:0] y0);
        wr_reg(8'h14, y0);
        for (int i = 1; i < 8; i++) wr_reg(8'h14 + i, 8'h00);
        drain(10);
    endtask

    // --- сценарии --------------------------------------------------------------------

    // начальный сброс: строб Reset, обнуление Y (пакет из 16 байт)
    task automatic init_bridge();
        wr_reg(8'h11, 8'h01);  // Reset = 1
        drain(6);
        wr_reg(8'h11, 8'h00);  // Reset = 0
        drain(6);
        wr_y0(8'h00);          // «Y reset» — пакет из 16 байт, как в инструменте
    endtask

    // контрольный вектор в режиме генератора (Mode=1):
    // данные в BusIn/Y, ячейка фиксирует по тактам, защёлка стробом Z,
    // чтение результата из 0x04 и P(байт 0) из 0x08
    task automatic vector_auto(input bit a, input bit b,
                               input bit x, input bit y);
        logic [7:0] out04, out08;
        wr_busin({28'd0, 2'd0, b, a});       // bit0=a, bit1=b
        wr_y0((x << 1) | (y << 2));          // Y[1]=x, Y[2]=y
        drain(6);
        wr_reg(8'h11, 8'h08);                // строб Z (самоочищается)
        drain(6);
        rd_reg(8'h04, out04);                // ШиВых байт 0: bit0=c, bit1=d
        rd_reg(8'h08, out08);                // P байт 0 — то же значение
        if ((out04 & 3) !== ((x & b) | ((y & b) << 1))) begin
            errors++;
            $display("[%0t] FAIL: a=%b b=%b x=%b y=%b — ШиВых биты=%b",
                     $time, a, b, x, y, out04 & 3);
        end
        if ((out08 & 3) !== (out04 & 3)) begin
            errors++;
            $display("[%0t] FAIL: P != ШиВых (%02x против %02x)",
                     $time, out08, out04);
        end
        checked += 2;
    endtask

    // ручной режим стробов (Mode=0): X/OCLK/Z — как в методике
    task automatic vector_manual(input bit a, input bit b,
                                 input bit x, input bit y);
        logic [7:0] out04;
        wr_busin({28'd0, 2'd0, b, a});
        wr_y0((x << 1) | (y << 2));
        wr_reg(8'h11, 8'h04);                // X взведён, OCLK = 0
        drain(4);
        wr_reg(8'h11, 8'h06);                // OCLK = 1 (X ещё не разрешён)
        drain(4);
        wr_reg(8'h11, 8'h04);                // OCLK = 0 -> по спаду OCLK X=1
        drain(4);
        wr_reg(8'h11, 8'h06);                // OCLK = 1 -> BusIn выводится
        drain(6);
        wr_reg(8'h11, 8'h04);                // OCLK = 0 -> X самоочищается
        drain(4);
        wr_reg(8'h11, 8'h0A);                // OCLK = 1, Z взведён
        drain(6);
        wr_reg(8'h11, 8'h04);                // OCLK = 0 -> Z стреляет, защёлка
        drain(6);
        rd_reg(8'h04, out04);
        if (out04[1:0] !== (((y & b) << 1) | (x & b))) begin
            errors++;
            $display("[%0t] FAIL (ручной): a=%b b=%b x=%b y=%b — биты=%b",
                     $time, a, b, x, y, out04[1:0]);
        end
        checked++;
    endtask

    // ---- основной сценарий -----------------------------------------------------------
    initial begin
        logic [7:0] probe, rb;

        #1000;
        init_bridge();

        // -- генератор (Mode=1) — основной поток инструмента --------------------------
        wr_reg(8'h13, 8'h01);                // DOMode(0) = 1
        drain(6);

        for (int i = 0; i < 16; i++) begin
            vector_auto(i[0], i[1], i[2], i[3]);
        end

        // чтение служебных регистров (как «Стробы/Флаги/Режим» в GUI)
        rd_reg(8'h12, probe);
        if (probe !== 8'h00) begin
            errors++;
            $display("[%0t] FAIL: флаги=%02x, ожидалось 00", $time, probe);
        end
        rd_reg(8'h13, probe);
        if (probe !== 8'h01) begin
            errors++;
            $display("[%0t] FAIL: режим=%02x, ожидалось 01", $time, probe);
        end
        rd_reg(8'h11, probe);
        if (probe !== 8'h00) begin
            errors++;
            $display("[%0t] FAIL: стробы=%02x, ожидалось 00", $time, probe);
        end
        checked += 3;

        // эхо ШиВх: запись известных значений и чтение обратно (0x00..0x03)
        for (int i = 0; i < 4; i++) wr_reg(8'h00 + i, 8'hA5 + i * 3);
        drain(10);
        for (int i = 0; i < 4; i++) begin
            rd_reg(8'h00 + i, rb);
            if (rb !== 8'hA5 + i * 3) begin
                errors++;
                $display("[%0t] FAIL: эхо ШиВх 0x%02x = %02x", $time, i, rb);
            end
        end
        checked += 4;

        // -- строб Reset обнуляет результат -------------------------------------------
        wr_busin(32'h0000_000B);             // a=1,b=1,x=1,y=1: c=1, d=1
        wr_y0(8'h06);
        drain(6);
        wr_reg(8'h11, 8'h08);
        drain(6);
        rd_reg(8'h04, probe);
        if (probe[1:0] !== 2'b11) begin
            errors++;
            $display("[%0t] FAIL: до Reset биты=%b", $time, probe[1:0]);
        end
        checked++;
        wr_reg(8'h11, 8'h01);                // Reset = 1
        drain(6);
        wr_reg(8'h11, 8'h00);                // Reset = 0
        drain(6);
        rd_reg(8'h04, probe);
        if (probe[1:0] !== 2'b00) begin
            errors++;
            $display("[%0t] FAIL: после Reset биты=%b", $time, probe[1:0]);
        end
        checked++;

        // -- ручной режим стробов (Mode=0) ----------------------------------------------
        wr_reg(8'h13, 8'h00);                // DOMode(0) = 0
        drain(6);
        init_bridge();
        vector_manual(1, 1, 1, 0);           // c=1, d=0
        vector_manual(0, 1, 1, 1);           // c=1, d=1
        vector_manual(1, 0, 1, 1);           // c=0, d=0

        #2000;
        $display("---");
        $display("проверок: %0d, ошибок: %0d, порядок ответа: %s",
                 checked, errors, reply_order);
        if (errors == 0) $display("SIM RESULT: PASS");
        else             $display("SIM RESULT: FAIL");
        $finish;
    end

    // страховка по времени
    initial begin
        #30_000_000;
        $display("SIM RESULT: FAIL — таймаут симуляции");
        $finish;
    end
endmodule
