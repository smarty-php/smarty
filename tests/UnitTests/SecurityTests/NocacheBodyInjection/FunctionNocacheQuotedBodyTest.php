<?php
/**
 * Regression test for the trusted-body nocache change (GHSA-4qj8-vmh5-pr46).
 *
 * {function} now routes its nocache code through \Smarty\Smarty::trustNocacheBody('hash',
 * '<body>'), and the compiler strips that wrapper from the non-cached function variant. The body
 * is an addcslashes-escaped single-quoted PHP string, so a nocache body that itself compiles to
 * PHP containing '); -- e.g. a modifier call like {$v|replace:')':'!'} -- must be matched as a
 * single-quoted string literal. Matching it loosely truncated the body at the first embedded
 * '); and wrote a syntactically broken cache file (PHP ParseError on include).
 *
 * @see changelog/nocache-body-injection.md
 */
class FunctionNocacheQuotedBodyTest extends PHPUnit_Smarty
{
    public function setUp(): void
    {
        $this->setUpSmarty(__DIR__);
        $this->makeTemplateFile(
            'fn_nocache_quote.tpl',
            '{function name=f}X{$v|replace:\')\':\'!\' nocache}Y{/function}{call name=f v=\'a)b)c\'}'
        );
        $this->smarty->setCaching(\Smarty\Smarty::CACHING_LIFETIME_CURRENT);
        $this->cleanCompileDir();
        $this->cleanCacheDir();
    }

    public function testFunctionNocacheBodyWithParenAndQuoteCachesCleanly()
    {
        // Rendering writes the cache file and includes it; a broken body would fatal here.
        $this->assertSame('Xa!b!cY', trim($this->smarty->fetch('fn_nocache_quote.tpl')));
    }
}
