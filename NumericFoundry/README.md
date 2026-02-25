Numeric Foundry — arithmetic-core
Numeric Foundry is an on-chain math utility library built as a reusable Clarity smart contract. The arithmetic-core contract exposes a comprehensive set of pure mathematical operations — from basic arithmetic and integer exponentiation to statistical helpers, percentage calculations, and number theory utilities — all implemented as read-only functions that any other contract can contract-call? into, making it a composable building block for DeFi protocols, governance systems, game engines, or any on-chain application that requires reliable numeric computation.

Features:
Safe arithmetic with overflow and division-by-zero guards
Integer exponentiation and square root approximation (Babylonian method)
Min, max, clamp, and absolute difference utilities
Percentage and basis-point calculations
Greatest Common Divisor (GCD) and Least Common Multiple (LCM)
Weighted average and proportional share computation
Even/odd, sign detection, and divisibility checks
All functions are read-only and stateless — zero storage cost