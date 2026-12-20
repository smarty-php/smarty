<?php
/**
 * Smarty Internal Plugin Compile Ldelim
 * Compiles the {ldelim} tag
 *


 * @author     Uwe Tews
 */

namespace Smarty\Compile\Tag;

use Smarty\Compile\Base;

/**
 * Smarty Internal Plugin Compile Ldelim Class
 *


 */
class Ldelim extends Base {

	/**
	 * Compiles code for the {ldelim} tag
	 * This tag does output the left delimiter
	 *
	 * @param array $args array with attributes from parser
	 * @param \Smarty\Compiler\Template $compiler compiler object
	 *
	 * @return string compiled code
	 * @throws \Smarty\CompilerException
	 */
	public function compile($args, \Smarty\Compiler\Template $compiler, $parameter = [], $tag = null, $function = null): string
	{
		$_attr = $this->getAttributes($compiler, $args);
		if ($_attr['nocache'] === true) {
			$compiler->trigger_template_error('nocache option not allowed', null, true);
		}
		return $this->compileDelimiter($compiler->getTemplate()->getLeftDelimiter());
	}

	/**
	 * Compiles the output of a delimiter as a PHP string, never as raw text in the compiled template: a delimiter
	 * such as '<' or '?>' could otherwise combine with the surrounding template text into an executable PHP tag.
	 *
	 * @param string $delimiter
	 *
	 * @return string compiled code
	 */
	protected function compileDelimiter($delimiter): string
	{
		// PHP swallows a newline directly after a closing tag, the extra one keeps a newline in the template intact
		return '<?php echo ' . var_export((string) $delimiter, true) . ";?>\n";
	}
}
