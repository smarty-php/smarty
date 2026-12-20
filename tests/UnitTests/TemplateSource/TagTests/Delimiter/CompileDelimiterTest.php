<?php
/**
 * Smarty PHPunit tests compilation of delimiter tags
 *
 * @package PHPunit
 * @author  Uwe Tews
 */

/**
 * class for delimiter tags tests
 *
 * @run TestsInSeparateProcess
 * @preserveGlobalState disabled
 * @backupStaticAttributes enabled
 */
class CompileDelimiterTest extends PHPUnit_Smarty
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
     * test delimiter tag test
     */
     public function testLeftDelimiter()
    {
        $tpl = $this->smarty->createTemplate('string:x{ldelim}x');
        $this->assertEquals('x{x', $this->smarty->fetch($tpl));
    }

    public function testRightDelimiter()
    {
        $tpl = $this->smarty->createTemplate('string:x{rdelim}x');
        $this->assertEquals('x}x', $this->smarty->fetch($tpl));
    }

    public function testLeftDelimiterError()
    {
        $this->expectException('SmartyCompilerException');
        $this->expectExceptionMessage('nocache option not allowed');
        $tpl = $this->smarty->createTemplate('string:x{ldelim nocache}x');
        $this->assertEquals('x{x', $this->smarty->fetch($tpl));
    }

    /**
     * Test that whitespace around the delimiter tags is kept
     */
    public function testDelimiterKeepsNewlines()
    {
        $this->assertEquals("x{\ny}\n\nz", $this->smarty->fetch("string:x{ldelim}\ny{rdelim}\n\nz"));
    }

    /**
     * Test that custom delimiters cannot be used to build an executable PHP tag
     *
     * @dataProvider dataTestCustomDelimiterPhpTag
     */
    public function testCustomDelimiterPhpTag($left, $right, $code, $result)
    {
        $this->smarty->setLeftDelimiter($left);
        $this->smarty->setRightDelimiter($right);
        $this->smarty->enableSecurity();
        $this->smarty->setForceCompile(true);
        $this->assertEquals($result, $this->smarty->fetch('string:' . $code));
    }

    public function dataTestCustomDelimiterPhpTag()
    {
        return array(
            array('<', '>', "<ldelim>?php echo 'hacked'; ?<rdelim>", "<?php echo 'hacked'; ?>"),
            array('<', '>', "<ldelim>?= 'hacked' ?<rdelim>", "<?= 'hacked' ?>"),
            array('<?', '?>', "<?ldelim?>php echo 'hacked'; <?rdelim?>", "<?php echo 'hacked'; ?>"),
            array('{{<', '>}}', "{{<ldelim>}}?php echo 'hacked'; ?{{<rdelim>}}", "{{<?php echo 'hacked'; ?>}}"),
            array("<'", "'>", "<'ldelim'>\\<'rdelim'>", "<'\\'>"),
        );
    }

}
