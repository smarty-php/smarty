<?php

// must never be loaded through a trusted_dir of the security policy
$GLOBALS['insert_untrusted_executed'] = true;

function smarty_insert_untrustedscript($params, $template)
{
    return 'untrusted script';
}
