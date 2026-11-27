// -----------------------------------------------------------------------------
// Лабораторная работа №1, вариант 4 — самопроверяющийся тест-бенч ячейки
//   * исчерпывающая проверка всех 16 наборов входов;
//   * запись build/oa_trace.csv для построения временных диаграмм.
// -----------------------------------------------------------------------------
`timescale 1ns/1ns

module tb_oa;

    logic a, b, x, y;
    logic c, d;

    int checks, errors;
    int fd;

    oa_cell dut (
        .a (a),
        .b (b),
        .x (x),
        .y (y),
        .c (c),
        .d (d)
    );

    // Непрерывная запись трассы для временных диаграмм.
    initial begin
        fd = $fopen("build/oa_trace.csv", "w");
        $fwrite(fd, "t,a,b,x,y,c,d\n");
        forever begin
            #5 $fwrite(fd, "%0t,%b,%b,%b,%b,%b,%b\n", $time, a, b, x, y, c, d);
        end
    end

    initial begin
        checks = 0;
        errors = 0;
        a = 0; b = 0; x = 0; y = 0;

        // ---- сценарий для временных диаграмм (как в методике) ---------------
        #20 a = 0; b = 0; x = 0; y = 0;
        #20 b = 1;                       // F = b -> 1
        #20 b = 0;                       // F = b -> 0
        #20 b = 1;
        #20 x = 1;                       // операция 1: c = b = 1
        #20 x = 0; y = 1;                // операция 2: d = b = 1
        #20 y = 0; a = 1;                // вход a не влияет на F
        #20 x = 1; y = 1;                // активны обе операции
        #20 a = 0; b = 0; x = 0; y = 0;  // исходное состояние
        #20 ;

        // ---- исчерпывающая проверка таблицы истинности ----------------------
        for (int av = 0; av < 2; av++)
            for (int bv = 0; bv < 2; bv++)
                for (int xv = 0; xv < 2; xv++)
                    for (int yv = 0; yv < 2; yv++) begin
                        a = av[0];
                        b = bv[0];
                        x = xv[0];
                        y = yv[0];
                        #10;
                        checks++;
                        if ((c !== (x & b)) || (d !== (y & b))) begin
                            errors++;
                            $display("FAIL a=%b b=%b x=%b y=%b: c=%b d=%b",
                                     a, b, x, y, c, d);
                            $display("     ожидалось c=%b d=%b", x & b, y & b);
                        end
                    end

        if (errors == 0)
            $display("PASS: %0d/%0d checks", checks, checks);
        else
            $display("FAIL: %0d/%0d checks", checks - errors, checks);

        $finish;
    end

endmodule
