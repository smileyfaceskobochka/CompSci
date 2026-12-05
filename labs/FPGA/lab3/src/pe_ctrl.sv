// -----------------------------------------------------------------------------
// Лабораторная работа №3 (ЛР-3), вариант 19
// Управляющий автомат процессорного элемента (конечный автомат Мура)
//
// Кодирование состояний (3 бита):
//   IDLE = 3'b000  — ожидание сигнала start;
//   LOAD = 3'b001  — загрузка входных регистров regA, regB;
//   CALC = 3'b010  — фиксация результата матрицы в regX, regY;
//   DONE = 3'b011  — результат готов, импульс done;
//   WAIT = 3'b100  — ожидание снятия start (защита от повторного запуска).
//
// Таблица переходов и выходов:
//   состояние | условие   | следующее | load_a load_b load_out done busy
//   ----------+-----------+-----------+-----------------------------------
//   IDLE      | start=1   | LOAD      |   0      0       0      0    0
//   IDLE      | start=0   | IDLE      |   0      0       0      0    0
//   LOAD      | —         | CALC      |   1      1       0      0    1
//   CALC      | —         | DONE      |   0      0       1      0    1
//   DONE      | start=1   | WAIT      |   0      0       0      1    1
//   DONE      | start=0   | IDLE      |   0      0       0      1    1
//   WAIT      | start=0   | IDLE      |   0      0       0      0    0
//   WAIT      | start=1   | WAIT      |   0      0       0      0    0
//
// Выходы load_a, load_b, load_out — разрешения записи входных и выходных
// регистров; они вырабатываются автоматом, а не подключаются к константам.
// -----------------------------------------------------------------------------
module pe_ctrl (
    input  logic clk,
    input  logic reset,
    input  logic start,
    output logic load_a,
    output logic load_b,
    output logic load_out,
    output logic done,
    output logic busy
);

    typedef enum logic [2:0] {
        IDLE = 3'b000,
        LOAD = 3'b001,
        CALC = 3'b010,
        DONE = 3'b011,
        WAIT = 3'b100
    } state_t;

    state_t state, next;

    // Регистр состояния: асинхронный сброс в IDLE.
    always @(posedge clk or posedge reset) begin
        if (reset)
            state <= IDLE;
        else
            state <= next;
    end

    // Комбинационная часть: переходы и управляющие сигналы.
    always @(*) begin
        next     = state;
        load_a   = 1'b0;
        load_b   = 1'b0;
        load_out = 1'b0;
        done     = 1'b0;
        busy     = 1'b0;

        case (state)
            IDLE: begin
                if (start)
                    next = LOAD;
            end

            LOAD: begin
                load_a = 1'b1;
                load_b = 1'b1;
                busy   = 1'b1;
                next   = CALC;
            end

            CALC: begin
                load_out = 1'b1;
                busy     = 1'b1;
                next     = DONE;
            end

            DONE: begin
                done = 1'b1;
                busy = 1'b1;
                if (start)
                    next = WAIT;
                else
                    next = IDLE;
            end

            WAIT: begin
                if (!start)
                    next = IDLE;
            end

            default: next = IDLE;
        endcase
    end

endmodule
