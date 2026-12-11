<!DOCTYPE html>
<html>
<body>
<?php
namespace App;

/** Greets people. */
class Greeter {
    private string $name;
    public function __construct(string $name) { $this->name = $name; }
    public function greet(): string {
        $n = strlen($this->name);
        return sprintf("Hello, %s (%d)", strtoupper($this->name), $n) . "\n";
    }
}
$g = new Greeter("world");
echo $g->greet(), "Total: {$g->count} items", 'single $x';
array_map(fn($x) => $x * 2, [1, 2, 3]);
?>
<p><?= htmlspecialchars($title) ?></p>
</body>
</html>
