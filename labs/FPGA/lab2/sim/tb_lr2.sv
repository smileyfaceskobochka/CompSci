// -----------------------------------------------------------------------------
// Лабораторная работа №2, вариант 19 — самопроверяющийся тест-бенч
//   * исчерпывающая проверка ячейки по всем 16 наборам a, b, x, y;
//   * исчерпывающая проверка матрицы 8x8 по всем 2^18 наборам A, B, X, Y;
//   * запись build/matrix_trace.csv для построения временных диаграмм.
//
// Эталонная функция записана по исходной (неупрощённой) формуле варианта 19.
// Тем самым проверяется не только матрица, но и корректность минимизации,
// выполненной в oa_cell.sv.
// -----------------------------------------------------------------------------
`timescale 1ns/1ns

module tb_lr2;

    logic [7:0] A, B;
    logic       X, Y;
    logic [7:0] out0, out1;

    // Отдельный экземпляр ячейки для прямой проверки её таблицы истинности.
    logic ca, cb, cx, cy, cc, cd;

    int checks, errors;
    int cell_checks, cell_errors;
    int fd;

    logic       f;
    logic [7:0] e0, e1;

    oa_matrix dut (
        .A    (A),
        .B    (B),
        .X    (X),
        .Y    (Y),
        .out0 (out0),
        .out1 (out1)
    );

    oa_cell u_cell (
        .a (ca),
        .b (cb),
        .x (cx),
        .y (cy),
        .c (cc),
        .d (cd)
    );

    // Эталонная функция по исходной формуле варианта 19:
    // F = D | ~C & ~D | A | B | B & D | B & B & ~C.
    function automatic logic f_ref(input logic a, b, x, y);
        logic t1, t2, t3, t4, t5, t6;
        begin
            t1 = y;
            t2 = ~x & ~y;
            t3 = a;
            t4 = b;
            t5 = b & y;
            t6 = b & b & ~x;
            f_ref = t1 | t2 | t3 | t4 | t5 | t6;
        end
    endfunction

    // Один шаг сценария для временных диаграмм: установить входы, дать
    // комбинационной схеме установиться и записать строку трассы.
    task automatic trace_step(
        input logic [7:0] av,
        input logic [7:0] bv,
        input logic       xv,
        input logic       yv
    );
        begin
            A = av;
            B = bv;
            X = xv;
            Y = yv;
            #1;
            $fwrite(fd, "%0t,%02X,%02X,%b,%b,%02X,%02X\n",
                    $time, A, B, X, Y, out0, out1);
            #39;
        end
    endtask

    initial begin
        checks      = 0;
        errors      = 0;
        cell_checks = 0;
        cell_errors = 0;

        A = 8'h00;
        B = 8'h00;
        X = 1'b0;
        Y = 1'b0;
        ca = 1'b0;
        cb = 1'b0;
        cx = 1'b0;
        cy = 1'b0;

        fd = $fopen("build/matrix_trace.csv", "w");
        if (fd == 0) begin
            $display("ERROR: не удалось открыть build/matrix_trace.csv");
            $finish;
        end
        $fwrite(fd, "t,A,B,X,Y,out0,out1\n");
        $fwrite(fd, "0,00,00,0,0,00,00\n");

        // ---- сценарий для временных диаграмм -------------------------------
        // Показываем влияние A, B, X и Y на результаты матрицы.
        trace_step(8'h00, 8'h00, 1'b0, 1'b0);  // исходное состояние
        trace_step(8'h04, 8'h00, 1'b1, 1'b0);  // активна строка 2 -> out0 = 04
        trace_step(8'h00, 8'h02, 1'b1, 1'b0);  // B включает все строки -> FF
        trace_step(8'h00, 8'h00, 1'b0, 1'b1);  // X = 0: c = 0, d = 1 -> out1 = FF
        trace_step(8'h00, 8'h00, 1'b1, 1'b1);  // обе операции -> FF, FF
        trace_step(8'h81, 8'h00, 1'b1, 1'b0);  // две строки -> out0 = 81
        trace_step(8'hAA, 8'h55, 1'b1, 1'b0);  // ненулевой B -> все строки
        trace_step(8'h00, 8'h00, 1'b0, 1'b0);  // возврат в исходное состояние

        // Последняя точка, чтобы диаграмма дорисовала заключительный участок.
        #20;
        $fwrite(fd, "%0t,%02X,%02X,%b,%b,%02X,%02X\n",
                $time, A, B, X, Y, out0, out1);
        $fclose(fd);

        // ---- исчерпывающая проверка ячейки: 16 наборов ----------------------
        for (int av = 0; av < 2; av++)
            for (int bv = 0; bv < 2; bv++)
                for (int xv = 0; xv < 2; xv++)
                    for (int yv = 0; yv < 2; yv++) begin
                        ca = av[0];
                        cb = bv[0];
                        cx = xv[0];
                        cy = yv[0];
                        #1;
                        cell_checks++;
                        f = f_ref(ca, cb, cx, cy);
                        if ((cc !== (cx & f)) || (cd !== (cy & f))) begin
                            cell_errors++;
                            $display("FAIL cell a=%b b=%b x=%b y=%b: c=%b d=%b, ожидалось c=%b d=%b",
                                     ca, cb, cx, cy, cc, cd, cx & f, cy & f);
                        end
                    end

        // ---- исчерпывающая проверка матрицы: 2^18 наборов -------------------
        // Эталон считается по каждой из 64 ячеек независимо, затем выполняется
        // свёртка по строкам и столбцам — так проверяется и структура связей.
        for (int av = 0; av < 256; av++)
            for (int bv = 0; bv < 256; bv++)
                for (int xv = 0; xv < 2; xv++)
                    for (int yv = 0; yv < 2; yv++) begin
                        A = av[7:0];
                        B = bv[7:0];
                        X = xv[0];
                        Y = yv[0];
                        #1;

                        e0 = 8'h00;
                        e1 = 8'h00;
                        for (int i = 0; i < 8; i++)
                            for (int j = 0; j < 8; j++) begin
                                f = f_ref(A[i], B[j], X, Y);
                                e0[i] = e0[i] | (X & f);
                                e1[j] = e1[j] | (Y & f);
                            end

                        checks++;
                        if ((out0 !== e0) || (out1 !== e1)) begin
                            errors++;
                            if (errors <= 10)
                                $display("FAIL A=%02X B=%02X X=%b Y=%b: out0=%02X out1=%02X, ожидалось %02X %02X",
                                         A, B, X, Y, out0, out1, e0, e1);
                        end
                    end

        if ((cell_errors == 0) && (errors == 0))
            $display("PASS: %0d/%0d cell vectors, %0d/%0d matrix vectors",
                     cell_checks, cell_checks, checks, checks);
        else
            $display("FAIL: cell %0d/%0d, matrix %0d/%0d",
                     cell_checks - cell_errors, cell_checks,
                     checks - errors, checks);

        $finish;
    end

endmodule
