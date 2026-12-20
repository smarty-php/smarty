{insert name='selfinclude' script='../../../../../../../../../../../../../../../../../../../../../../../../../../../../../../../../../../../../../../../../../../../../../../../../../../../../../../../../../../../../../../../../'|cat:$smarty.current_dir|cat:'/insert_self_include.tpl'}
<?php
$GLOBALS['insert_self_include_executed'] = true;
function smarty_insert_selfinclude($params, $template)
{
    return 'self include';
}
?>
