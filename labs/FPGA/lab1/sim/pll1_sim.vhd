-- -----------------------------------------------------------------------------
-- Симуляционная модель PLL1 (мегафункция из PLL1.tdf, только для симуляции).
-- 25 МГц / 25 = ровно 1 МГц, тактирование моста USBBridge.CLKIN на стенде.
-- -----------------------------------------------------------------------------
library ieee;
use ieee.std_logic_1164.all;
use ieee.std_logic_unsigned.all;

entity PLL1 is
    port (inclk0 : in std_logic; c0 : out std_logic);
end PLL1;

architecture sim of PLL1 is
    signal d : std_logic_vector(5 downto 0) := "000000";
begin
    process (inclk0)
    begin
        if rising_edge(inclk0) then
            if d = "011001" then   -- 25
                d <= "000000";
            else
                d <= d + 1;
            end if;
        end if;
    end process;

    c0 <= '1' when d < "001101" else '0';   -- 13
end sim;
