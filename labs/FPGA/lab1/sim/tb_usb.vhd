-- -----------------------------------------------------------------------------
-- Сквозной тест (хост-протокол -> модель FT245R -> USBBridge -> ячейка).
-- VHDL-копия замысла sim/tb_usb.sv: ModelSim-ASE не смешивает языки.
--
-- Протокол моста: [0x80|N, val] — запись, [N, 0x00] — чтение; пары ответов.
-- Проверяются: таблица истинности ячейки (16 наборов) через мост,
-- флаги/режим/стробы/ШиВх, строб Reset, ручной режим стробов.
-- Запуск: scripts/sim_full.sh
-- -----------------------------------------------------------------------------
library ieee;
use ieee.std_logic_1164.all;
use ieee.std_logic_arith.all;

entity tb_usb is
end tb_usb;

architecture beh of tb_usb is

    constant QN : integer := 256;  -- глубина FIFO

    type byte_arr is array (0 to QN - 1) of std_logic_vector(7 downto 0);

    shared variable rx_q : byte_arr;
    shared variable tx_q : byte_arr;
    shared variable rx_head  : integer := 0;
    shared variable rx_tail  : integer := 0;
    shared variable tx_head  : integer := 0;
    shared variable tx_tail  : integer := 0;
    shared variable errors   : integer := 0;
    shared variable checked  : integer := 0;

    signal clk_25mhz : std_logic := '0';
    signal mode_usb_n : std_logic := '0';
    signal usb_txen   : std_logic;
    signal usb_rxfn   : std_logic;
    signal usb_wr     : std_logic;
    signal usb_rdn    : std_logic;
    signal usb_d      : std_logic_vector(7 downto 0);
    signal led        : std_logic_vector(7 downto 0);

    component lr1_top_sim
        port (
            clk_25mhz  : in    std_logic;
            mode_usb_n : in    std_logic;
            usb_txen   : in    std_logic;
            usb_rxfn   : in    std_logic;
            usb_d      : inout std_logic_vector(7 downto 0);
            usb_wr     : out   std_logic;
            usb_rdn    : out   std_logic;
            led        : out   std_logic_vector(7 downto 0)
        );
    end component;

    -- строка hexadecimal байта
    function h2(b : std_logic_vector(3 downto 0)) return string is
    begin
        case b is
            when "0000" => return "0"; when "0001" => return "1";
            when "0010" => return "2"; when "0011" => return "3";
            when "0100" => return "4"; when "0101" => return "5";
            when "0110" => return "6"; when "0111" => return "7";
            when "1000" => return "8"; when "1001" => return "9";
            when "1010" => return "A"; when "1011" => return "B";
            when "1100" => return "C"; when "1101" => return "D";
            when "1110" => return "E"; when others => return "F";
        end case;
    end h2;

    function hex8(b : std_logic_vector(7 downto 0)) return string is
    begin
        return h2(b(7 downto 4)) & h2(b(3 downto 0));
    end hex8;

    -- одиночный bit в число (для печати сообщений)
    function bi(s : std_logic) return integer is
    begin
        if s = '1' then return 1; else return 0; end if;
    end bi;

begin

    top : lr1_top_sim
        port map (
            clk_25mhz  => clk_25mhz,
            mode_usb_n => mode_usb_n,
            usb_txen   => usb_txen,
            usb_rxfn   => usb_rxfn,
            usb_d      => usb_d,
            usb_wr     => usb_wr,
            usb_rdn    => usb_rdn,
            led        => led
        );

    clk_25mhz <= not clk_25mhz after 20 ns;   -- 25 МГц

    -- --- модель FT245R ----------------------------------------------------
    usb_txen <= '0';                          -- TX не переполнен

    usb_rxfn <= '1' when rx_head = rx_tail else '0';   -- 1 = пусто, мост ждёт

    -- выдача байта в мост по RD# (опрос каждые 40 нс — шаг мал против такта)
    poll : process (clk_25mhz)
    begin
        if rx_head /= rx_tail and usb_rdn = '0' then
            usb_d <= rx_q(rx_head mod QN);
        else
            usb_d <= (others => 'Z');
        end if;
    end process;

    -- мост взял байт — снять по фронту RD#
    rd_pop : process
    begin
        wait until usb_rdn'event and usb_rdn = '1';
        wait for 2 ns;
        if rx_head /= rx_tail then
            rx_head := rx_head + 1;
        end if;
    end process;

    -- мост передал байт в ПК: взять данные через 2 нс после фронта WR#
    wr_cap : process
    begin
        wait until usb_wr'event and usb_wr = '1';
        wait for 2 ns;
        if usb_d /= "ZZZZZZZZ" then
            tx_q(tx_tail mod QN) := usb_d;
            tx_tail := tx_tail + 1;
        end if;
    end process;

    -- --- протокол хоста -----------------------------------------------------
    main : process
        variable n, v, data   : std_logic_vector(7 downto 0);
        variable b0, b1       : std_logic_vector(7 downto 0);
        variable exp          : std_logic_vector(1 downto 0);
        variable guard        : integer;
        variable order_set    : boolean := false;

        -- запись регистра N: два байта [0x80|N, val]
        procedure wr_reg(constant rn : in std_logic_vector(7 downto 0);
                         constant rv : in std_logic_vector(7 downto 0)) is
        begin
            rx_q(rx_tail mod QN) := '1' & rn(6 downto 0);
            rx_tail := rx_tail + 1;
            rx_q(rx_tail mod QN) := rv;
            rx_tail := rx_tail + 1;
        end;

        -- чтение регистра N: [N, 0x00], ждём пару ответа, из неё данные
        procedure rd_reg(constant rn : in std_logic_vector(7 downto 0);
                         variable data : out std_logic_vector(7 downto 0)) is
        begin
            rx_q(rx_tail mod QN) := rn;
            rx_tail := rx_tail + 1;
            rx_q(rx_tail mod QN) := "00000000";
            rx_tail := rx_tail + 1;
            guard := 0;
            while tx_tail - tx_head < 2 and guard < 40 loop
                wait for 1 us;
                guard := guard + 1;
            end loop;
            if tx_tail - tx_head < 2 then
                errors := errors + 1;
                report "FAIL: no reply for read 0x" & hex8(rn)
                    severity error;
                data := (others => 'X');
                return;
            end if;
            b0 := tx_q(tx_head mod QN); tx_head := tx_head + 1;
            b1 := tx_q(tx_head mod QN); tx_head := tx_head + 1;
            if b0 = rn then
                data := b1;
                if not order_set then
                    order_set := true;
                    report "reply order: [echo, data]" severity note;
                end if;
            elsif b1 = rn then
                data := b0;
                if not order_set then
                    order_set := true;
                    report "reply order: [data, echo]" severity note;
                end if;
            else
                errors := errors + 1;
                report "FAIL: read 0x" & hex8(rn) & " pair "
                       & hex8(b0) & " " & hex8(b1) severity error;
                return;
            end if;
            checked := checked + 1;
        end;

        -- разгрести очередь (+ запас)
        procedure drain(constant extra : in integer) is
        begin
            guard := 0;
            while rx_head /= rx_tail and guard < 400 loop
                wait for 500 ns;
                guard := guard + 1;
            end loop;
            if rx_head /= rx_tail then
                errors := errors + 1;
                report "FAIL: bridge does not drain queue" severity error;
            end if;
            wait for 500 ns * extra;
        end;

        -- ШиВх: 4 регистра (bit0=a, bit1=b)
        procedure wr_busin(constant va : in std_logic;
                           constant vb : in std_logic) is
        begin
            wr_reg("00000000", "000000" & vb & va);
            wr_reg("00000001", "00000000");
            wr_reg("00000010", "00000000");
            wr_reg("00000011", "00000000");
            drain(10);
        end;

        -- шина Y: 8 регистров; в байте 0 — Y[1]=x, Y[2]=y
        procedure wr_y0(constant vx : in std_logic;
                        constant vy : in std_logic) is
        begin
            wr_reg("00010100", "00000" & vy & vx & '0');
            for i in 1 to 7 loop
                wr_reg(conv_std_logic_vector(20 + i, 8), "00000000");
            end loop;
            drain(10);
        end;

        -- начальный сброс: строб Reset и обнуление Y (пакет 16 байт)
        procedure init_bridge is
        begin
            wr_reg("00010001", "00000001");  -- Reset = 1
            drain(6);
            wr_reg("00010001", "00000000");  -- Reset = 0
            drain(6);
            wr_y0('0', '0');                 -- Y reset
        end;

        -- контрольный вектор (Mode = 1, генератор)
        procedure vector_auto(va, vb, vx, vy : in std_logic) is
        begin
            wr_busin(va, vb);
            wr_y0(vx, vy);
            drain(6);
            wr_reg("00010001", "00001000");  -- строб Z (самоочищается)
            drain(6);
            rd_reg("00000100", data);        -- ШиВых байт 0
            exp(1) := vy and vb;
            exp(0) := vx and vb;
            if data(1 downto 0) /= exp then
                errors := errors + 1;
                report "FAIL: a=" & integer'image(bi(va))
                     & " b=" & integer'image(bi(vb))
                     & " x=" & integer'image(bi(vx))
                     & " y=" & integer'image(bi(vy))
                     & " exp=" & integer'image(bi(exp(1)))
                               & integer'image(bi(exp(0)))
                     & " got=" & integer'image(bi(data(1)))
                               & integer'image(bi(data(0)))
                    severity error;
            end if;
            rd_reg("00001000", data);        -- P байт 0 — то же значение
            if data(1 downto 0) /= exp then
                errors := errors + 1;
                report "FAIL: P != bus out" severity error;
            end if;
            checked := checked + 2;
        end;

        -- ручной режим стробов (Mode = 0)
        procedure vector_manual(va, vb, vx, vy : in std_logic) is
        begin
            wr_busin(va, vb);
            wr_y0(vx, vy);
            wr_reg("00010001", "00000100");  -- X взведён, OCLK = 0
            drain(4);
            wr_reg("00010001", "00000110");  -- OCLK = 1
            drain(4);
            wr_reg("00010001", "00000100");  -- OCLK = 0 -> по спаду X = 1
            drain(4);
            wr_reg("00010001", "00000110");  -- OCLK = 1 -> BusIn выводится
            drain(6);
            wr_reg("00010001", "00000100");  -- OCLK = 0 -> X самоочищается
            drain(4);
            wr_reg("00010001", "00001010");  -- OCLK = 1, Z взведён
            drain(6);
            wr_reg("00010001", "00000100");  -- OCLK = 0 -> Z, защёлка
            drain(6);
            rd_reg("00000100", data);
            exp(1) := vy and vb;
            exp(0) := vx and vb;
            if data(1 downto 0) /= exp then
                errors := errors + 1;
                report "FAIL (manual): a=" & integer'image(bi(va))
                     & " b=" & integer'image(bi(vb))
                     & " x=" & integer'image(bi(vx))
                     & " y=" & integer'image(bi(vy))
                     & " exp=" & integer'image(bi(exp(1)))
                               & integer'image(bi(exp(0)))
                     & " got=" & integer'image(bi(data(1)))
                               & integer'image(bi(data(0)))
                    severity error;
            end if;
            checked := checked + 1;
        end;

    begin
        wait for 1 us;
        init_bridge;

        -- режим генератора
        wr_reg("00010011", "00000001");
        drain(6);

        -- 16 наборов таблицы истинности
        for i in 0 to 15 loop
            vector_auto(
                conv_std_logic_vector(i rem 2, 1)(0),
                conv_std_logic_vector((i / 2) rem 2, 1)(0),
                conv_std_logic_vector((i / 4) rem 2, 1)(0),
                conv_std_logic_vector((i / 8) rem 2, 1)(0));
        end loop;

        -- служебные регистры: флаги, режим, стробы
        rd_reg("00010010", data);
        if data /= "00000000" then
            errors := errors + 1;
            report "FAIL: flags = " & hex8(data) severity error;
        end if;
        rd_reg("00010011", data);
        if data /= "00000001" then
            errors := errors + 1;
            report "FAIL: mode = " & hex8(data) severity error;
        end if;
        rd_reg("00010001", data);
        if data /= "00000000" then
            errors := errors + 1;
            report "FAIL: strobes = " & hex8(data) severity error;
        end if;
        checked := checked + 3;

        -- эхо ШиВх
        for i in 0 to 3 loop
            wr_reg(conv_std_logic_vector(i, 8),
                   conv_std_logic_vector(165 + i * 3, 8));
        end loop;
        drain(10);
        for i in 0 to 3 loop
            rd_reg(conv_std_logic_vector(i, 8), data);
            if data /= conv_std_logic_vector(165 + i * 3, 8) then
                errors := errors + 1;
                report "FAIL: BusIn echo 0x" & integer'image(i) & " = "
                       & hex8(data) severity error;
            end if;
        end loop;
        checked := checked + 4;

        -- строб Reset обнуляет результат
        wr_busin('1', '1');
        wr_y0('1', '1');
        drain(6);
        wr_reg("00010001", "00001000");
        drain(6);
        rd_reg("00000100", data);
        if data(1 downto 0) /= "11" then
            errors := errors + 1;
            report "FAIL: before Reset bits = "
                   & integer'image(bi(data(1))) & integer'image(bi(data(0)))
                  severity error;
        end if;
        checked := checked + 1;
        wr_reg("00010001", "00000001");
        drain(6);
        wr_reg("00010001", "00000000");
        drain(6);
        rd_reg("00000100", data);
        if data(1 downto 0) /= "00" then
            errors := errors + 1;
            report "FAIL: after Reset bits = "
                   & integer'image(bi(data(1))) & integer'image(bi(data(0)))
                  severity error;
        end if;
        checked := checked + 1;

        -- ручной режим
        wr_reg("00010011", "00000000");
        drain(6);
        init_bridge;
        vector_manual('1', '1', '1', '0');
        vector_manual('0', '1', '1', '1');
        vector_manual('1', '0', '1', '1');

        wait for 2 us;
        report "checks: " & integer'image(checked) & ", errors: "
               & integer'image(errors) severity note;
        if errors = 0 then
            report "SIM RESULT: PASS" severity note;
        else
            report "SIM RESULT: FAIL" severity error;
        end if;
        wait;  -- симуляция «мягко» доходит до конца (нет событий)
    end process;

    -- страховка по времени
    guard : process
    begin
        wait for 30 ms;
        report "SIM RESULT: FAIL - sim timeout" severity error;
        wait;
    end process;
end beh;
