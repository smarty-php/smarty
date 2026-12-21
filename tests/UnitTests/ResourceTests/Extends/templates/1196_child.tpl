{function name=withAssign}{assign var="x" value="inner"}{$x}{/function}
{function name=withParameter}{$x}{/function}
{block name=content}{assign var="x" value="outer"}{withAssign} {$x} {withParameter x="parameter"} {$x}{/block}
