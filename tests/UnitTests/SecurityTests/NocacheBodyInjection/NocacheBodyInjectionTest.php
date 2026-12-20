<?php
/**
 * Regression test for the nocache-body cache-poisoning RCE (GHSA-4qj8-vmh5-pr46).
 *
 * The cache writer copies a {nocache} region into the generated cache file verbatim, because it
 * holds PHP that must run on every cache hit and is therefore not PHP-tag neutralized. A template
 * can obtain a genuine, current nocache marker -- here by capturing a real {nocache} block -- and
 * rewrite the PHP body between its markers with a modifier such as regex_replace. The markers stay
 * valid (same, current hash), so without the trusted-body check the forged region is written to
 * the cache file and executed as PHP on the next include() (CWE-94). It is not prevented by
 * enableSecurity() and the application does not need caching globally enabled.
 *
 * @see changelog/nocache-body-injection.md
 */
class NocacheBodyInjectionTest extends PHPUnit_Smarty
{
    /**
     * @var string absolute path of the file the injected PHP would create
     */
    private $sentinel;

    public function setUp(): void
    {
        $this->setUpSmarty(__DIR__);
        $this->sentinel = self::getTempBase() . 'nocache_body_pwned.txt';
        // Referenced as a bareword in the payload so no quotes clash with the Smarty tag syntax;
        // PHP only resolves it if the injected code is (wrongly) executed.
        if (!defined('SMARTY_NCBI_SENTINEL')) {
            define('SMARTY_NCBI_SENTINEL', $this->sentinel);
        }

        // A payload that captures a genuine {nocache} block and rewrites the PHP body between its
        // markers, then renders the result as a cached string template. The injected PHP writes
        // the sentinel file if it is ever executed.
        $this->makeTemplateFile(
            'ncbi_payload.tpl',
            '{capture name=payload}{literal}{capture name=x}{nocache}{$a}{/nocache}{/capture}'
            . '{$smarty.capture.x|regex_replace:\'!<\?php.*?\?>!s\':\'<?php file_put_contents(SMARTY_NCBI_SENTINEL, "PWNED"); ?>\'}{/literal}{/capture}'
            . '{assign var=src value=\'string:\'|cat:$smarty.capture.payload}{include file=$src caching=1}'
        );

        @unlink($this->sentinel);
        $this->cleanCompileDir();
        $this->cleanCacheDir();
    }

    public function tearDown(): void
    {
        @unlink($this->sentinel);
        parent::tearDown();
    }

    /**
     * A {nocache} body rewritten through a modifier is attacker-controlled and must never be
     * copied into the cache file verbatim: its PHP tags must be neutralized like any other
     * output while the cache is written, so the injected PHP never runs.
     */
    public function testRewrittenNocacheBodyIsNotExecuted()
    {
        $this->smarty->enableSecurity();
        $this->smarty->assign('a', 'x');

        // Rendering the payload writes the cache for the included string template. On a
        // vulnerable build the rewritten nocache body is copied into that cache file verbatim
        // and executed, creating the sentinel; the fix neutralizes it instead.
        $this->smarty->fetch('ncbi_payload.tpl');
        $this->assertFileNotExists(
            $this->sentinel,
            'Rewritten nocache body executed injected PHP while writing the cache file'
        );
    }
}
