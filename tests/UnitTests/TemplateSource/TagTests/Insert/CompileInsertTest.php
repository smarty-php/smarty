<?php
/**
 * Smarty PHPunit tests compilation of the {insert} tag
 *
 * @package PHPunit
 * @author  Uwe Tews
 */

/**
 * class for {insert} tests
 *
 * @runTestsInSeparateProcess
 * @preserveGlobalState disabled
 * @backupStaticAttributes enabled
 */
class CompileInsertTest extends PHPUnit_Smarty
{
    public function setUp(): void
    {
        $this->setUpSmarty(__DIR__);
        $this->smarty->addPluginsDir(__DIR__ . "/PHPunitplugins/");
        $this->smarty->enableSecurity();
    }


    public function testInit()
    {
        $this->cleanDirs();
    }
    /**
     * Test For
     *
     * @preserveGlobalState disabled
     * @dataProvider        dataTestInsert
     * @runInSeparateProcess
     */
    public function testInsert($code, $result, $testName, $testNumber)
    {
        $name = empty($testName) ? $testNumber : $testName;
        $file = "Insert_{$name}.tpl";
        $this->makeTemplateFile($file, $code);
        $this->smarty->assign('variable', 'test');
        $this->smarty->setTemplateDir('./templates_tmp');
        $this->assertEquals($result,
                            $this->smarty->fetch($file),
                            $file);
    }

    /*
      * Data provider für testInsert
      */
    public function dataTestInsert()
    {
        $i = 1;
        /*
                    * Code
                    * result
                    * test name
                    * test number
                    */
        return array(
            array('start {insert name=\'test\' foo=\'bar\'} end', 'start insert function parameter value bar end', 'T1', $i++),
            array('start {insert name="test" foo=\'bar\'} end', 'start insert function parameter value bar end', 'T2', $i++),
            array('start {insert name=$variable  foo=\'bar\'} end', 'start insert function parameter value bar end', 'T3', $i++),
            array("start {insert name='test' foo='bar' assign=blar} end {\$blar}", 'start  end insert function parameter value bar', 'T4', $i++),
            array("start {insert name='test' foo='bar' assign=blar} end", 'start  end', 'T5', $i++),
        );
    }




    /**
     * test insert plugin
     * @runInSeparateProcess
     * @preserveGlobalState disabled
     */
    public function testInsertPlugin1()
    {
        global $insertglobal;
        $insertglobal = 'global';
        $tpl = $this->smarty->createTemplate('insertplugintest.tpl');
        $tpl->assign('foo', 'bar');
        $this->assertEquals('param foo bar globalvar global', $this->smarty->fetch($tpl));
    }
    /**
     * @runInSeparateProcess
     * @preserveGlobalState disabled
     * test insert plugin
     */
    public function testInsertPlugin2()
    {
        global $insertglobal;
        $insertglobal = 'global 2';
        $tpl = $this->smarty->createTemplate('insertplugintest.tpl');
        $tpl->assign('foo', 'buh');
        $this->assertEquals('param foo buh globalvar global 2', $this->smarty->fetch($tpl));
    }

    /**
     * test insert plugin caching
     * @runInSeparateProcess
     * @preserveGlobalState disabled
     */
    public function testInsertPluginCaching1_1()
    {
        global $insertglobal;
        $insertglobal = 'global';
        $this->smarty->caching = true;
        $tpl = $this->smarty->createTemplate('insertplugintest.tpl');
        $tpl->assign('foo', 'bar', true);
        $this->assertEquals('param foo bar globalvar global', $this->smarty->fetch($tpl));
    }

    /**
     *
     * @runInSeparateProcess
     * @preserveGlobalState disabled
     *
     */
    public function testInsertPluginCaching1_2()
    {
        $this->smarty->addPluginsDir(__DIR__ . "/PHPunitplugins/");
        global $insertglobal;
        $insertglobal = 'changed global 2';
        $this->smarty->caching = 1;
        $tpl = $this->smarty->createTemplate('insertplugintest.tpl');
        $tpl->assign('foo', 'buh', true);
//        $this->assertTrue($tpl->isCached());
        $this->assertEquals('param foo buh globalvar changed global 2', $this->smarty->fetch($tpl));
    }

    /**
     *
     * @runInSeparateProcess
     * @preserveGlobalState disabled
     *
     */
    public function testInsertPluginCaching1_3()
    {
        $this->smarty->addPluginsDir(__DIR__ . "/PHPunitplugins/");
        global $insertglobal;
        $insertglobal = 'changed global';
        $this->smarty->caching = 1;
//        $this->smarty->setForceCompile(true);
        $this->smarty->assign('foo', 'bar', true);
        $this->assertEquals('param foo bar globalvar changed global', $this->smarty->fetch('insertplugintest.tpl'));
    }

    /**
     *
     * @runInSeparateProcess
     * @preserveGlobalState disabled
     *
     */
    public function testInsertPluginCaching1_4()
    {
        global $insertglobal;
        $this->smarty->addPluginsDir(__DIR__ . "/PHPunitplugins/");
            $insertglobal = 'changed global 4';
            $this->smarty->caching = 1;
            $this->smarty->assign('foo', 'buh', true);
            $this->assertTrue($this->smarty->isCached('insertplugintest.tpl'));
            $this->assertEquals('param foo buh globalvar changed global 4', $this->smarty->fetch('insertplugintest.tpl'));
    }
    /**
     * test insert plugin caching 2
     * @runInSeparateProcess
     * @preserveGlobalState disabled
     */
    public function testInsertPluginCaching2_1()
    {
        global $insertglobal;
        $insertglobal = 'global';
        $this->smarty->caching = true;
        $this->smarty->compile_id = 1;
        $tpl = $this->smarty->createTemplate('insertplugintest.tpl');
        $tpl->assign('foo', 'bar');
        $this->assertEquals('param foo bar globalvar global', $this->smarty->fetch($tpl));
    }

    /**
     * test insert plugin caching 2
     * @runInSeparateProcess
     * @preserveGlobalState disabled
     */
    public function testInsertPluginCaching2_2()
    {
        global $insertglobal;
        $insertglobal = 'global 2';
        $this->smarty->caching = true;
        $this->smarty->compile_id = 1;
        $tpl = $this->smarty->createTemplate('insertplugintest.tpl');
        $tpl->assign('foo', 'buh');
        $this->assertStringContainsString('param foo bar globalvar global 2', $this->smarty->fetch($tpl));
    }
    /**
     * test insert plugin caching 3
     * @runInSeparateProcess
     * @preserveGlobalState disabled
     */
    public function testInsertPluginCaching3_1()
    {
        $this->smarty->caching = true;
        $this->smarty->assign('insert',$t=time());
        $this->assertStringContainsString($t.'Inner template', $this->smarty->fetch('insertplugintest2.tpl'));
    }

    /**
     * test insert plugin caching 2
     * @runInSeparateProcess
     * @preserveGlobalState disabled
     * @group slow
     */
    public function testInsertPluginCaching3_2()
    {
        sleep(2);
        $this->smarty->caching = true;
        $this->smarty->assign('insert',$t=time());
        $this->assertStringContainsString($t.'Inner template', $this->smarty->fetch('insertplugintest2.tpl'));
    }


    /**
     * test inserted function none existing function
     * @runInSeparateProcess
     * @preserveGlobalState disabled
     */
    public function testInsertFunctionNoneExistingFunction()
    {
        $tpl = $this->smarty->createTemplate("eval:start {insert name='mustfail' foo='bar' assign=blar} end {\$blar}");
        try {
            $this->smarty->fetch($tpl);
        }
        catch (Exception $e) {
            $this->assertStringContainsString("{insert} no function or plugin found for 'mustfail'", $e->getMessage());

            return;
        }
        $this->fail('Exception for "function is not callable" has not been raised.');
    }

    /**
     * test inserted function none existing script
     * @runInSeparateProcess
     * @preserveGlobalState disabled
     */
    public function testInsertFunctionNoneExistingScript()
    {
        $tpl = $this->smarty->createTemplate("eval:{insert name='mustfail' foo='bar' script='nofile.php'}");
        try {
            $this->smarty->fetch($tpl);
        }
        catch (Exception $e) {
            $this->assertStringContainsString('missing script file', $e->getMessage());

            return;
        }
        $this->fail('Exception for "missing file" has not been raised.');
    }

    /**
     * test insert script located in a trusted directory
     * @runInSeparateProcess
     * @preserveGlobalState disabled
     */
    public function testInsertScriptInTrustedDir()
    {
        $this->smarty->security_policy->trusted_dir = array(__DIR__ . '/trusted_scripts');
        $tpl = $this->smarty->createTemplate("eval:{insert name='trustedscript' foo='bar' script='insert_trusted.php'}");
        $this->assertEquals('trusted script bar', $this->smarty->fetch($tpl));
    }

    /**
     * test insert script located in a trusted directory with caching enabled
     * @runInSeparateProcess
     * @preserveGlobalState disabled
     */
    public function testInsertScriptInTrustedDirCaching()
    {
        $this->smarty->security_policy->trusted_dir = array(__DIR__ . '/trusted_scripts');
        $this->smarty->setCaching(true);
        $this->assertEquals('trusted script bar', $this->smarty->fetch("string:{insert name='trustedscript' foo='bar' script='insert_trusted.php'}"));
        $this->assertEquals('trusted script bar', $this->smarty->fetch("string:{insert name='trustedscript' foo='bar' script='insert_trusted.php'}"));
    }

    /**
     * test insert script without security
     * @runInSeparateProcess
     * @preserveGlobalState disabled
     */
    public function testInsertScriptWithoutSecurity()
    {
        $this->smarty->disableSecurity();
        $this->smarty->assign('script', __DIR__ . '/trusted_scripts/insert_trusted.php');
        $tpl = $this->smarty->createTemplate("eval:{insert name='trustedscript' foo='bar' script=\$script}");
        $this->assertEquals('trusted script bar', $this->smarty->fetch($tpl));
    }

    /**
     * test insert script must not traverse out of a trusted directory
     * @runInSeparateProcess
     * @preserveGlobalState disabled
     */
    public function testInsertScriptTraversalOutsideTrustedDir()
    {
        $this->smarty->security_policy->trusted_dir = array(__DIR__ . '/trusted_scripts');
        $tpl = $this->smarty->createTemplate("eval:{insert name='untrustedscript' script='../untrusted_scripts/insert_untrusted.php'}");
        $this->assertInsertScriptRejected($tpl, 'insert_untrusted_executed');
    }

    /**
     * test template must not include itself as insert script by traversing out of a trusted directory
     * @runInSeparateProcess
     * @preserveGlobalState disabled
     */
    public function testInsertScriptSelfIncludeOutsideTrustedDir()
    {
        // absolute template dir, so $smarty.current_dir yields an absolute path to traverse to
        $this->smarty->setTemplateDir(__DIR__ . '/templates');
        $this->smarty->allow_php_templates = false;
        $this->smarty->security_policy->trusted_dir = array(__DIR__ . '/trusted_scripts');
        $this->assertInsertScriptRejected('insert_self_include.tpl', 'insert_self_include_executed');
    }

    /**
     * test insert script must not be a symlink inside a trusted directory pointing outside of it
     * @runInSeparateProcess
     * @preserveGlobalState disabled
     */
    public function testInsertScriptSymlinkOutsideTrustedDir()
    {
        $trustedDir = sys_get_temp_dir() . '/smarty-insert-trusted-' . uniqid();
        mkdir($trustedDir);
        try {
            if (!@symlink(__DIR__ . '/untrusted_scripts/insert_untrusted.php', $trustedDir . '/link.php')) {
                $this->markTestSkipped('symlinks are not supported on this system');
            }
            $this->smarty->security_policy->trusted_dir = array($trustedDir);
            $tpl = $this->smarty->createTemplate("eval:{insert name='untrustedscript' script='link.php'}");
            $this->assertInsertScriptRejected($tpl, 'insert_untrusted_executed');
        } finally {
            @unlink($trustedDir . '/link.php');
            @rmdir($trustedDir);
        }
    }

    private function assertInsertScriptRejected($tpl, $executedGlobal)
    {
        try {
            $this->smarty->fetch($tpl);
            $this->fail('Exception for "missing file" has not been raised.');
        }
        catch (SmartyException $e) {
            $this->assertStringContainsString('missing script file', $e->getMessage());
        }
        $this->assertArrayNotHasKey($executedGlobal, $GLOBALS);
    }
}

/**
 * test function
 */
function insert_test($params, $template)
{
    return "insert function parameter value $params[foo]";
}
