// Лабораторная работа №3 (ЛР-3), вариант 19
// Матричная структура 8x8 однородных логических вычислительных ячеек
//
// Ячейка (i, j) получает:
//   a = A[i]  — свой разряд операнда A (строка матрицы);
//   b = B[j]  — свой разряд операнда B (столбец матрицы);
//   x = X, y = Y — общие управляющие сигналы всей матрицы.
//
// Выходы матрицы:
//   out0[i] = ИЛИ по j от c(i,j)  — результат операции 1 по строкам;
//   out1[j] = ИЛИ по i от d(i,j)  — результат операции 2 по столбцам.

module oa_matrix (
    input  logic [7:0] a,     // операнд A (по строкам)
    input  logic [7:0] b,     // операнд B (по столбцам)
    input  logic       x,     // общий выбор операции 1
    input  logic       y,     // общий выбор операции 2
    output logic [7:0] out0,  // результат операции 1
    output logic [7:0] out1   // результат операции 2
);

    // Плоские векторы выходов ячеек: индекс [i*8 + j] соответствует ячейке (i,j).
    logic [63:0] c_flat;
    logic [63:0] d_flat;

    genvar i, j;
    generate
        for (i = 0; i < 8; i = i + 1) begin : g_row
            for (j = 0; j < 8; j = j + 1) begin : g_col
                oa_cell u_cell (
                    .a (a[i]),
                    .b (b[j]),
                    .x (x),
                    .y (y),
                    .c (c_flat[i*8 + j]),
                    .d (d_flat[i*8 + j])
                );
            end
        end
    endgenerate

    // Свертка выходов ячеек по строкам и столбцам.
    integer r, s;
    always @(*) begin
        out0 = 8'h00;
        out1 = 8'h00;
        for (r = 0; r < 8; r = r + 1) begin
            for (s = 0; s < 8; s = s + 1) begin
                out0[r] = out0[r] | c_flat[r*8 + s];
                out1[s] = out1[s] | d_flat[r*8 + s];
            end
        end
    end

endmodule
