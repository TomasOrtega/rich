{* Smarty template *}
<h1>{$title|escape}</h1>
{if $items}
  <ul>
  {foreach $items as $item}
    <li>{$item.name} - {$item.price|string_format:"%.2f"}</li>
  {/foreach}
  </ul>
{else}
  <p>No items</p>
{/if}
{php}echo strlen("x");{/php}
