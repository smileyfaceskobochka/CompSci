// -----------------------------------------------------------------------------
// Лабораторная работа №3 (ЛР-3), вариант 19
// Самопроверяющийся тест-бенч процессорного элемента pe_core
//
// Проверяется:
//   * исчерпывающий перебор всех пар A, B (256 x 256) для op = 0;
//   * направленные наборы для op = 1, 2, 3;
//   * значения regX, regY, признаки ZF и CF;
//   * последовательность busy: LOAD -> CALC -> DONE -> IDLE;
//   * ровно один такт done на запуск и отсутствие повторного запуска при
//     удержании start (состояние WAIT).
//
// Дополнительно в build/pe_trace.csv записывается читаемый сценарий для
// построения временных диаграмм.
// -----------------------------------------------------------------------------
`timescale 1ns/1ns

module tb_pe;

    logic       clk;
    logic       reset;
    logic       start;
    logic [7:0] a, b;
    logic [1:0] op;
    logic [7:0] regX, regY;
    logic       ZF, CF, busy, done;

    int checks;
    int errors;
    int fd;
    logic trace_en;

    // Тактовый генератор 100 МГц (период 10 нс).
    initial clk = 1'b0;
    always #5 clk = ~clk;

    pe_core dut (
        .clk   (clk),
        .reset (reset),
        .start (start),
        .a     (a),
        .b     (b),
        .op    (op),
        .regX  (regX),
        .regY  (regY),
        .ZF    (ZF),
        .CF    (CF),
        .busy  (busy),
        .done  (done)
    );

    // Эталонная модель матрицы: F = A[i] | B[j] | ~X | Y.
    function automatic [7:0] ref_out0(input [7:0] av, input [7:0] bv,
                                      input logic xv, input logic yv);
        integer i, j;
        logic f;
        begin
            ref_out0 = 8'h00;
            for (i = 0; i < 8; i = i + 1) begin
                for (j = 0; j < 8; j = j + 1) begin
                    f = av[i] | bv[j] | (~xv) | yv;
                    ref_out0[i] = ref_out0[i] | (xv & f);
                end
            end
        end
    endfunction

    function automatic [7:0] ref_out1(input [7:0] av, input [7:0] bv,
                                      input logic xv, input logic yv);
        integer i, j;
        logic f;
        begin
            ref_out1 = 8'h00;
            for (i = 0; i < 8; i = i + 1) begin
                for (j = 0; j < 8; j = j + 1) begin
                    f = av[i] | bv[j] | (~xv) | yv;
                    ref_out1[j] = ref_out1[j] | (yv & f);
                end
            end
        end
    endfunction

    task automatic fail(input string msg);
        begin
            errors = errors + 1;
            $display("FAIL: %s (A=%02h B=%02h op=%0d)", msg, a, b, op);
        end
    endtask

    // Один запуск ПЭ и полная проверка последовательности.
    // hold_start = 1 — оставить start высоким после done (проверка WAIT).
    task automatic run(input [7:0] av, input [7:0] bv, input [1:0] ov,
                       input logic hold_start);
        logic       xv, yv;
        logic [7:0] ex, ey;
        int         k;
        begin
            xv = (ov == 2'd1) ? 1'b0 : 1'b1;
            yv = (ov == 2'd0) ? 1'b0 : 1'b1;
            ex = ref_out0(av, bv, xv, yv);
            ey = ref_out1(av, bv, xv, yv);

            @(negedge clk);
            a = av;
            b = bv;
            op = ov;
            start = 1'b1;

            // Такт LOAD: автомат должен выработать busy.
            @(posedge clk); #1;
            checks = checks + 1;
            if (!busy) fail("busy не поднялся в LOAD");
            if (done)  fail("done поднялся слишком рано (LOAD)");

            // Такт CALC: busy удерживается.
            @(posedge clk); #1;
            checks = checks + 1;
            if (!busy) fail("busy не удерживается в CALC");
            if (done)  fail("done поднялся слишком рано (CALC)");

            // Такт DONE: ready, результаты и признаки.
            @(posedge clk); #1;
            checks = checks + 4;
            if (!done) fail("done не поднялся в DONE");
            if (!busy) fail("busy не удерживается в DONE");
            if (regX !== ex) fail($sformatf("regX=%02h, ожидалось %02h", regX, ex));
            if (regY !== ey) fail($sformatf("regY=%02h, ожидалось %02h", regY, ey));
            checks = checks + 2;
            if (ZF !== (ex == 8'h00))
                fail($sformatf("ZF=%b, ожидалось %b", ZF, (ex == 8'h00)));
            if (CF !== ex[7])
                fail($sformatf("CF=%b, ожидалось %b", CF, ex[7]));

            if (hold_start) begin
                // start остаётся высоким: автомат уходит в WAIT и не должен
                // запускаться повторно.
                for (k = 0; k < 3; k = k + 1) begin
                    @(posedge clk); #1;
                    checks = checks + 2;
                    if (done) fail("повторный done при удержании start");
                    if (busy) fail("busy не снят в WAIT");
                end
                start = 1'b0;
                @(posedge clk); #1;
                checks = checks + 1;
                if (done || busy) fail("ПЭ не вернулся в IDLE после снятия start");
            end else begin
                // Снимаем start ещё в DONE; следующий такт — IDLE.
                start = 1'b0;
                @(posedge clk); #1;
                checks = checks + 2;
                if (done) fail("done длится больше одного такта");
                if (busy) fail("busy не снят после завершения");
            end
        end
    endtask

    // Запись трассы для временных диаграмм (по фронту, после обновления).
    initial begin
        fd = $fopen("build/pe_trace.csv", "w");
        if (fd == 0) begin
            $display("FAIL: не удалось открыть build/pe_trace.csv");
            $finish;
        end
        $fwrite(fd, "t,start,op,a,b,regA,regB,regX,regY,zf,cf,busy,done\n");
        forever begin
            @(posedge clk);
            #1;
            if (trace_en)
                $fwrite(fd, "%0t,%b,%0d,%02x,%02x,%02x,%02x,%02x,%02x,%b,%b,%b,%b\n",
                        $time, start, op, a, b, dut.regA, dut.regB,
                        regX, regY, ZF, CF, busy, done);
        end
    end

    integer iv, jv;
    logic [7:0] values [0:7];

    initial begin
        checks   = 0;
        errors   = 0;
        trace_en = 1'b0;
        reset    = 1'b1;
        start    = 1'b0;
        a        = 8'h00;
        b        = 8'h00;
        op       = 2'b00;

        // Сброс.
        #25 reset = 1'b0;
        #10;

        // ---- читаемый сценарий для временных диаграмм -----------------------
        trace_en = 1'b1;
        run(8'hA5, 8'h00, 2'd0, 1'b0);   // regX = A5, regY = 00
        run(8'h00, 8'h5A, 2'd1, 1'b0);   // regX = 00, regY = FF
        run(8'h0F, 8'hF0, 2'd2, 1'b0);   // regX = FF, regY = FF
        run(8'h00, 8'h00, 2'd3, 1'b0);   // regX = FF, regY = FF
        run(8'h5A, 8'h00, 2'd0, 1'b1);   // проверка WAIT при удержании start
        trace_en = 1'b0;

        // ---- исчерпывающая проверка op = 0: все 256 x 256 пар ---------------
        for (iv = 0; iv < 256; iv = iv + 1) begin
            for (jv = 0; jv < 256; jv = jv + 1)
                run(iv[7:0], jv[7:0], 2'd0, 1'b0);
        end

        // ---- направленные наборы для op = 1, 2, 3 ---------------------------
        values[0] = 8'h00;
        values[1] = 8'hFF;
        values[2] = 8'h55;
        values[3] = 8'hAA;
        values[4] = 8'h0F;
        values[5] = 8'hF0;
        values[6] = 8'h3C;
        values[7] = 8'hC3;

        for (iv = 0; iv < 8; iv = iv + 1)
            for (jv = 0; jv < 8; jv = jv + 1) begin
                run(values[iv], values[jv], 2'd1, 1'b0);
                run(values[iv], values[jv], 2'd2, 1'b0);
                run(values[iv], values[jv], 2'd3, 1'b0);
            end

        $fclose(fd);

        if (errors == 0)
            $display("PASS: %0d/%0d checks", checks, checks);
        else
            $display("FAIL: %0d/%0d checks, ошибок %0d", checks - errors,
                     checks, errors);

        $finish;
    end

endmodule
