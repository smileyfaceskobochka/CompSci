-- -----------------------------------------------------------------------------
-- Симуляционная копия src/oa_cell.sv (ModelSim-ASE не смешивает языки).
-- Изменять только синхронно исходному SystemVerilog-файлу.
-- -----------------------------------------------------------------------------
library ieee;
use ieee.std_logic_1164.all;

entity oa_cell_sim is
    port (
        a : in  std_logic;  -- информационный вход A
        b : in  std_logic;  -- информационный вход B
        x : in  std_logic;  -- управляющий вход C (выбор операции 1)
        y : in  std_logic;  -- управляющий вход D (выбор операции 2)
        c : out std_logic;  -- результат операции 1
        d : out std_logic   -- результат операции 2
    );
end oa_cell_sim;

architecture v4 of oa_cell_sim is
    signal t1, t2, t3, t4, t5, f : std_logic;
begin
    -- Формула варианта 4 по членам задания (минимизацию делает синтезатор)
    t1 <= b and (not y) and (not y);  -- (B) & (~D) & ~D
    t2 <= b;                          -- B
    t3 <= b and (not b) and b;        -- B & ~B & B  (всегда 0)
    t4 <= b;                          -- B
    t5 <= (not a) and b;              -- ~A & B

    f <= t1 or t2 or t3 or t4 or t5;

    c <= x and f;   -- операция 1
    d <= y and f;   -- операция 2
end v4;
