<?php

/**
 * Inline Runtime Methods render, setSourceByUid, setupSubTemplate
 *
 * @package    Smarty
 * @subpackage PluginsInternal
 * @author     Uwe Tews
 **/
class Smarty_Internal_Runtime_UpdateCache
{
    /**
     * check client side cache
     *
     * @param \Smarty_Template_Cached  $cached
     * @param Smarty_Internal_Template $_template
     * @param string                   $content
     */
    public function cacheModifiedCheck(Smarty_Template_Cached $cached, Smarty_Internal_Template $_template, $content)
    {
    }

    /**
     * Cache was invalid , so render from compiled and write to cache
     *
     * @param \Smarty_Template_Cached   $cached
     * @param \Smarty_Internal_Template $_template
     * @param                           $no_output_filter
     *
     * @throws \Exception
     */
    public function updateCache(Smarty_Template_Cached $cached, Smarty_Internal_Template $_template, $no_output_filter)
    {
        ob_start();
        if (!isset($_template->compiled)) {
            $_template->loadCompiled();
        }
        $_template->compiled->render($_template);
        if ($_template->smarty->debugging) {
            $_template->smarty->_debug->start_cache($_template);
        }
        $this->removeNoCacheHash($cached, $_template, $no_output_filter);
        $compile_check = (int)$_template->compile_check;
        $_template->compile_check = Smarty::COMPILECHECK_OFF;
        if ($_template->_isSubTpl()) {
            $_template->compiled->unifunc = $_template->parent->compiled->unifunc;
        }
        if (!$_template->cached->processed) {
            $_template->cached->process($_template, true);
        }
        $_template->compile_check = $compile_check;
        $cached->getRenderedTemplateCode($_template);
        if ($_template->smarty->debugging) {
            $_template->smarty->_debug->end_cache($_template);
        }
    }

    /**
     * Sanitize content and write it to cache resource
     *
     * @param \Smarty_Template_Cached  $cached
     * @param Smarty_Internal_Template $_template
     * @param bool                     $no_output_filter
     *
     * @throws \SmartyException
     */
    public function removeNoCacheHash(
        Smarty_Template_Cached $cached,
        Smarty_Internal_Template $_template,
        $no_output_filter
    ) {
        // Only fixed strings: since PHP 7, <script language="php"> no longer opens PHP code, and a
        // pattern for it could match a quote and backtrack until PCRE gives up.
        $php_pattern = '/(<%|%>|<\?php|<\?|\?>)/';
        $content = ob_get_clean();
        $hash_array = $cached->hashes;
        // Only fold in the top-level nocache hash when it is actually set. A template
        // compiled through the inheritance/component path produces a top-level unifunc
        // that never restores its nocache_hash, leaving it null here. Using that null as
        // an array offset is deprecated (PHP 8.1+), and an empty hash would produce an
        // empty alternative "(realhash|)" in the pattern below, letting attacker-controlled
        // output forge a nocache marker whose raw content is copied verbatim into the cache
        // file (skipping PHP-tag neutralization) and executed as PHP on the next include
        // (CWE-94 code injection).
        if ((string) $_template->compiled->nocache_hash !== '') {
            $hash_array[ $_template->compiled->nocache_hash ] = true;
        }
        // Defensive: never allow an empty hash (hence an empty regex alternative).
        $hash_array = array_filter(array_keys($hash_array), function ($hash) {
            return (string) $hash !== '';
        });
        $_template->cached->has_nocache_code = false;
        if ($hash_array === array()) {
            // No known nocache hashes: there is no legitimate nocache content to extract,
            // so treat the whole buffer as ordinary output (PHP tags are neutralized below).
            $cache_split = array($content);
            $cache_parts = array();
        } else {
            $nocache_hash = '(' . implode('|', $hash_array) . ')';
            // get text between non-cached items
            $cache_split =
                preg_split(
                    "!/\*%%SmartyNocache:{$nocache_hash}%%\*\/(.+?)/\*/%%SmartyNocache:{$nocache_hash}%%\*/!s",
                    $content
                );
            // get non-cached items
            $found = preg_match_all(
                "!/\*%%SmartyNocache:{$nocache_hash}%%\*\/(.+?)/\*/%%SmartyNocache:{$nocache_hash}%%\*/!s",
                $content,
                $cache_parts
            );
            if ($cache_split === false || $found === false) {
                throw new SmartyException(
                    "Unable to write cache for '{$_template->template_resource}': PCRE error " . preg_last_error()
                );
            }
        }
        // Output filters only run on pages without nocache parts. Run them on the raw output, as
        // the uncached path does, so a filter cannot turn escaped output back into a PHP tag.
        if (!$no_output_filter && empty($cache_parts[ 0 ])
            && (isset($_template->smarty->autoload_filters[ 'output' ])
                || isset($_template->smarty->registered_filters[ 'output' ]))
        ) {
            $cache_split = array($_template->smarty->ext->_filterHandler->runFilter('output', $content, $_template));
        }
        $content = '';
        // loop over items, stitch back together
        foreach ($cache_split as $curr_idx => $curr_split) {
            // escape PHP tags in template content so cacheable output can never be executed
            $content .= $this->neutralizePhpTags($curr_split, $php_pattern, $_template);
            if (isset($cache_parts[ 0 ][ $curr_idx ])) {
                $nocache_body = $cache_parts[ 2 ][ $curr_idx ];
                if (isset(Smarty::$trustedNocacheBodies[ hash('sha256', $nocache_body) ])) {
                    // Genuine nocache code emitted by a trusted nocache emitter during this
                    // render: it is PHP that must run on every cache hit, so it is copied into
                    // the cache file verbatim.
                    $_template->cached->has_nocache_code = true;
                    $content .= $nocache_body;
                } else {
                    // A marker-delimited region whose body was not produced by a trusted
                    // emitter. A template can forge one by rewriting the PHP body of a
                    // genuine, current {nocache} marker it captured (e.g. with regex_replace),
                    // so this body is attacker-controlled. Neutralize its PHP tags like any
                    // other cacheable output instead of copying it verbatim (CWE-94).
                    $content .= $this->neutralizePhpTags($nocache_body, $php_pattern, $_template);
                }
            }
        }
        // write cache file content
        $this->writeCachedContent($_template, $content);
    }

    /**
     * Neutralize PHP opening/closing tags in cacheable content so it cannot be executed when the
     * cache file is later include()d: every tag is replaced by an inert echo of its literal text.
     *
     * @param string                   $text      content to neutralize
     * @param string                   $php_pattern delimiter-capturing PHP-tag pattern
     * @param Smarty_Internal_Template $_template
     *
     * @return string
     * @throws \SmartyException
     */
    private function neutralizePhpTags($text, $php_pattern, Smarty_Internal_Template $_template)
    {
        // odd entries are the captured PHP tags
        $php_split = preg_split($php_pattern, $text, -1, PREG_SPLIT_DELIM_CAPTURE);
        if ($php_split === false) {
            throw new SmartyException(
                "Unable to write cache for '{$_template->template_resource}': PCRE error " . preg_last_error()
            );
        }
        $out = '';
        foreach ($php_split as $idx_php => $curr_php) {
            if ($idx_php % 2 === 1) {
                $out .= '<?php echo ' . var_export($curr_php, true) . "; ?>\n";
            } else {
                $out .= $curr_php;
            }
        }
        return $out;
    }

    /**
     * Writes the content to cache resource
     *
     * @param Smarty_Internal_Template $_template
     * @param string                   $content
     *
     * @return bool
     */
    public function writeCachedContent(Smarty_Internal_Template $_template, $content)
    {
        if ($_template->source->handler->recompiled || !$_template->caching
        ) {
            // don't write cache file
            return false;
        }
        if (!isset($_template->cached)) {
            $_template->loadCached();
        }
        $content = $_template->smarty->ext->_codeFrame->create($_template, $content, '', true);
        return $this->write($_template, $content);
    }

    /**
     * Write this cache object to handler
     *
     * @param Smarty_Internal_Template $_template template object
     * @param string                   $content   content to cache
     *
     * @return bool success
     */
    public function write(Smarty_Internal_Template $_template, $content)
    {
        if (!$_template->source->handler->recompiled) {
            $cached = $_template->cached;
            if ($cached->handler->writeCachedContent($_template, $content)) {
                $cached->content = null;
                $cached->timestamp = time();
                $cached->exists = true;
                $cached->valid = true;
                $cached->cache_lifetime = $_template->cache_lifetime;
                $cached->processed = false;
                if ($_template->smarty->cache_locking) {
                    $cached->handler->releaseLock($_template->smarty, $cached);
                }
                return true;
            }
            $cached->content = null;
            $cached->timestamp = false;
            $cached->exists = false;
            $cached->valid = false;
            $cached->processed = false;
        }
        return false;
    }
}
