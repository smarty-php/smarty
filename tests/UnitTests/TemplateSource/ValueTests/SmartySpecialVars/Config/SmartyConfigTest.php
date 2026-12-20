<?php
/**
 * Smarty PHPunit tests {$smarty.config.foo}
 */

/**
 * class for {$smarty.config.foo} tests
 */
class SmartyConfigTest extends PHPUnit_Smarty
{
    public function setUp(): void
    {
        $this->setUpSmarty(__DIR__);
    }

    /**
     * test {$smarty.config.foo}
     */
    public function testSmartyConfig() {
        $this->smarty->configLoad('test.conf');
        $this->assertEquals('bar', $this->smarty->fetch('string:{$smarty.config.foo}'));
    }
    /**
     * A {$smarty.config} name whose single-quoted literal contains "][" must stay one
     * string literal, not be torn into fragments and spliced raw into the
     * compiled template (PHP code injection, CWE-94).
     */
    public function testSmartyConfigIndexInjection() {
        $this->smarty->enableSecurity();
        $this->assertEquals('', $this->smarty->fetch("string:{\$smarty.config['x][phpinfo()][y']}"));
    }
}
