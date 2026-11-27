-- -----------------------------------------------------------------------------
-- Симуляционная копия src/lr1_top.sv (ModelSim-ASE не смешивает языки).
-- PLL1 — мегафункция из PLL1.tdf; для симуляции должна быть дана модель
-- (в Quartus используется .tdf, в ModelSim — Verilog-стаб sim/pll1_sim.vhd).
-- Изменять только синхронно исходному SystemVerilog-файлу.
-- -----------------------------------------------------------------------------
library ieee;
use ieee.std_logic_1164.all;

entity lr1_top_sim is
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
end lr1_top_sim;

architecture v4 of lr1_top_sim is
    component PLL1
        port (inclk0 : in std_logic; c0 : out std_logic);
    end component;

    component USBBridge
        port (
            mode_usb_n : in  std_logic;
            USB_TXEn   : in  std_logic;
            USB_RXFn   : in  std_logic;
            CLKIN      : in  std_logic;
            RDY        : in  std_logic;
            ZF         : in  std_logic;
            SF         : in  std_logic;
            CF         : in  std_logic;
            DIV0       : in  std_logic;
            PRS        : in  std_logic;
            BusOut     : in  std_logic_vector(31 downto 0);
            P          : in  std_logic_vector(63 downto 0);
            USB_Data   : inout std_logic_vector(7 downto 0);
            USB_WR     : out std_logic;
            USB_RDn    : out std_logic;
            Mode       : out std_logic;
            OClk       : out std_logic;
            Reset      : out std_logic;
            X          : out std_logic;
            Z          : out std_logic;
            BusIn      : out std_logic_vector(31 downto 0);
            Y          : out std_logic_vector(63 downto 0)
        );
    end component;

    component oa_cell_sim
        port (a, b, x, y : in std_logic; c, d : out std_logic);
    end component;

    signal clk_1mhz              : std_logic;
    signal reset, oclk, mode_l, x_l, z_l : std_logic;
    signal busin, busout         : std_logic_vector(31 downto 0);
    signal y                     : std_logic_vector(63 downto 0);
    signal p8                    : std_logic_vector(7 downto 0);

    signal c_r, d_r              : std_logic;
    signal a, b, xs, ys, c, d    : std_logic;
    signal p_bus                 : std_logic_vector(63 downto 0);
begin
    pll : PLL1 port map (inclk0 => clk_25mhz, c0 => clk_1mhz);

    bridge : USBBridge
        port map (
            CLKIN    => clk_1mhz,
            mode_usb_n => mode_usb_n,
            USB_TXEn => usb_txen,
            USB_RXFn => usb_rxfn,
            RDY      => '0',
            ZF       => '0',
            SF       => '0',
            CF       => '0',
            DIV0     => '0',
            PRS      => '0',
            BusOut   => busout,
            P        => p_bus,
            USB_Data => usb_d,
            USB_WR   => usb_wr,
            USB_RDn  => usb_rdn,
            Mode     => mode_l,
            OClk     => oclk,
            Reset    => reset,
            X        => x_l,
            Z        => z_l,
            BusIn    => busin,
            Y        => y
        );

    a  <= busin(0);
    b  <= busin(1);
    xs <= y(1);
    ys <= y(2);

    cell : oa_cell_sim port map (a => a, b => b, x => xs, y => ys,
                                 c => c, d => d);

    -- ячейка фиксирует по тактам, пока OCLK = 1
    latch : process (clk_1mhz, reset)
    begin
        if reset = '1' then
            c_r <= '0';
            d_r <= '0';
        elsif rising_edge(clk_1mhz) then
            if oclk = '1' then
                c_r <= c;
                d_r <= d;
            end if;
        end if;
    end process;

    busout <= (29 downto 0 => '0') & d_r & c_r;
    p_bus  <= (63 downto 8 => '0') & p8;
    p8     <= (5 downto 0 => '0') & d_r & c_r;

    -- светодиоды активны низким уровнем
    led <= not (mode_l & x_l & z_l & reset & oclk & '0' & d_r & c_r);
end v4;
