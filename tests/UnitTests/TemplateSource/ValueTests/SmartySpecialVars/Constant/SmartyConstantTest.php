<?php
/**
 * Smarty PHPunit tests {$smarty.constant.foo}
 *

 * @author  Uwe Tews
 */

/**
 * class for {$smarty.constant.foo} tests
 *
 * 
 * 
 * 
 */
class SmartyConstantTest extends PHPUnit_Smarty
{
    public function setUp(): void
    {
        $this->setUpSmarty(__DIR__);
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
     * keys of an array constant, https://github.com/smarty-php/smarty/issues/1104
     */
    public function testSmartyConstantArray() {
        define('MY_CONST_ARRAY', ['a' => 'A', 'b' => ['c' => 'C']]);
        $this->smarty->assign('key', 'a');
        $this->assertEquals('A C A', $this->smarty->fetch('string:{$smarty.const.MY_CONST_ARRAY.a} {$smarty.const.MY_CONST_ARRAY.b.c} {$smarty.const.MY_CONST_ARRAY[$key]}'));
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
