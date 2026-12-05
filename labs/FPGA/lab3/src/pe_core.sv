// -----------------------------------------------------------------------------
// Лабораторная работа №3 (ЛР-3), вариант 19
// Процессорный элемент на основе матричной структуры 8x8
//
// Состав:
//   * входные регистры regA, regB (защёлкивают операнды по load_a/load_b);
//   * регистр кода операции reg_op (фиксируется вместе с операндами);
//   * комбинационная матрица oa_matrix 8x8;
//   * выходные регистры regX, regY (фиксируют результат по load_out);
//   * управляющий автомат pe_ctrl;
//   * признаки ZF и CF.
//
// Выбор операции (op[1:0]):
//   op = 0 (00): X=1, Y=0 — работает операция 1;
//   op = 1 (01): X=0, Y=1 — работает операция 2;
//   op = 2 (10): X=1, Y=1 — работают обе операции;
//   op = 3 (11): X=1, Y=1 — обе операции (резерв).
//
// Признаки:
//   ZF = 1, если regX == 0 (признак нуля результата операции 1);
//   CF = regX[7] — признак знака (старший разряд результата).
// Матрица выполняет только логические операции, поэтому арифметический
// перенос не формируется; CF в данной работе трактуется как знаковый разряд.
// -----------------------------------------------------------------------------
module pe_core (
    input  logic       clk,
    input  logic       reset,
    input  logic       start,
    input  logic [7:0] a,
    input  logic [7:0] b,
    input  logic [1:0] op,
    output logic [7:0] regX,
    output logic [7:0] regY,
    output logic       ZF,
    output logic       CF,
    output logic       busy,
    output logic       done
);

    logic       load_a, load_b, load_out;
    logic [7:0] regA, regB;
    logic [1:0] reg_op;
    logic [7:0] matrix_out0, matrix_out1;

    // Управляющие сигналы матрицы, соответствующие коду операции.
    //   X = 1 для op = 00, 10, 11; X = 0 только для op = 01.
    //   Y = 1 для op = 01, 10, 11; Y = 0 только для op = 00.
    logic ctrl_x, ctrl_y;
    assign ctrl_x = reg_op[1] | ~reg_op[0];
    assign ctrl_y = reg_op[1] | reg_op[0];

    // Входные регистры и регистр операции.
    always @(posedge clk or posedge reset) begin
        if (reset) begin
            regA   <= 8'h00;
            regB   <= 8'h00;
            reg_op <= 2'b00;
        end else begin
            if (load_a) begin
                regA   <= a;
                reg_op <= op;
            end
            if (load_b)
                regB <= b;
        end
    end

    // Комбинационная матрица 8x8.
    oa_matrix u_matrix (
        .a    (regA),
        .b    (regB),
        .x    (ctrl_x),
        .y    (ctrl_y),
        .out0 (matrix_out0),
        .out1 (matrix_out1)
    );

    // Выходные регистры результата.
    always @(posedge clk or posedge reset) begin
        if (reset) begin
            regX <= 8'h00;
            regY <= 8'h00;
        end else if (load_out) begin
            regX <= matrix_out0;
            regY <= matrix_out1;
        end
    end

    // Признаки результата.
    assign ZF = (regX == 8'h00);
    assign CF = regX[7];

    // Управляющий автомат.
    pe_ctrl u_ctrl (
        .clk      (clk),
        .reset    (reset),
        .start    (start),
        .load_a   (load_a),
        .load_b   (load_b),
        .load_out (load_out),
        .done     (done),
        .busy     (busy)
    );

endmodule
