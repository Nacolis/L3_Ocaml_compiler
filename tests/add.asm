.text
.globl main
main:
  li $v0, 1
  addi $sp, $sp, -4
  sw $v0, 0($sp)
  li $v0, 2
  lw $t0, 0($sp)
  addi $sp, $sp, 4
  add $v0, $t0, $v0
  move $a0, $v0
  li $v0, 1
  syscall
  jr $ra

.data
