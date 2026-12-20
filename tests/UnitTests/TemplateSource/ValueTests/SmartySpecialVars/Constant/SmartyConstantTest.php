<?php
/**
 * Smarty PHPunit tests {$smarty.constant.foo}
 *
 * @package PHPunit
 * @author  Uwe Tews
 */

/**
 * class for {$smarty.constant.foo} tests
 *
 * @runTestsInSeparateProcess
 * @preserveGlobalState disabled
 * @backupStaticAttributes enabled
 */
class SmartyConstantTest extends PHPUnit_Smarty
{
    public function setUp(): void
    {
        $this->setUpSmarty(__DIR__);
    }

    public function testInit()
    {
        $this->cleanDirs();
    }
    /**
     * test {$smarty.constant.foo}
     *
     */
    public function testSmartyConstant() {
        define('MY_CONST_VAL','MyConstant');

        $this->assertEquals('MyConstant', $this->smarty->fetch('constant.tpl'));
    }
    /**
     * test {$smarty.constant.foo}
     *
     */
    public function testSmartyConstantVariable() {
        define('MY_CONST_VAL2','MyConstantVar');
        $this->smarty->assign('foo', 'MY_CONST_VAL2');
        $this->assertEquals('MyConstantVar', $this->smarty->fetch('constant_variable.tpl'));
    }
    /**
     * A {$smarty.const} name whose single-quoted literal contains "][" must stay one
     * string literal, not be torn into fragments and spliced raw into the
     * compiled template (PHP code injection, CWE-94).
     */
    public function testSmartyConstantNameWithBrackets() {
        define('MY_CONST][VAL3', 'MyConstantBrackets');
        $this->assertEquals('MyConstantBrackets', $this->smarty->fetch("string:{\$smarty.const['MY_CONST][VAL3']}"));
    }
    public function testSmartyConstantIndexInjection() {
        $this->smarty->enableSecurity();
        $this->assertEquals('', $this->smarty->fetch("string:{\$smarty.const['x][phpinfo()][y']}"));
    }
 }
