// Blink
const int LED = LED_BUILTIN;

void setup() {
  pinMode(LED, OUTPUT);
  Serial.begin(9600);
}

void loop() {
  digitalWrite(LED, HIGH);
  delay(1000);
  digitalWrite(LED, LOW);
  boolean on = true;
  byte b = sizeof(int);
  Serial.println(analogRead(A0));
}
