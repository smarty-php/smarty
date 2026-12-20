<?php
/**
 * Smarty Internal Plugin Compile Ldelim
 * Compiles the {ldelim} tag
 *
 * @package    Smarty
 * @subpackage Compiler
 * @author     Uwe Tews
 */

/**
 * Smarty Internal Plugin Compile Ldelim Class
 *
 * @package    Smarty
 * @subpackage Compiler
 */
class Smarty_Internal_Compile_Ldelim extends Smarty_Internal_CompileBase
{
    /**
     * Compiles code for the {ldelim} tag
     * This tag does output the left delimiter
     *
     * @param array                                 $args     array with attributes from parser
     * @param \Smarty_Internal_TemplateCompilerBase $compiler compiler object
     *
     * @return string compiled code
     * @throws \SmartyCompilerException
     */
    public function compile($args, Smarty_Internal_TemplateCompilerBase $compiler)
    {
        $_attr = $this->getAttributes($compiler, $args);
        if ($_attr[ 'nocache' ] === true) {
            $compiler->trigger_template_error('nocache option not allowed', null, true);
        }
        return $this->compileDelimiter($compiler->smarty->left_delimiter);
    }

    /**
     * Compiles the output of a delimiter as a PHP string, never as raw text in the compiled template: a delimiter
     * such as '<' or '?>' could otherwise combine with the surrounding template text into an executable PHP tag.
     *
     * @param string $delimiter
     *
     * @return string compiled code
     */
    protected function compileDelimiter($delimiter)
    {
        // PHP swallows a newline directly after a closing tag, the extra one keeps a newline in the template intact
        return '<?php echo ' . var_export((string)$delimiter, true) . ";?>\n";
    }
}
