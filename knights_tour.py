from enum import Enum


class KnightMove(Enum):
    UP_RIGHT = (2, 1)
    RIGHT_UP = (1, 2)
    RIGHT_DOWN = (1, -2)
    DOWN_RIGHT = (2, -1)
    DOWN_LEFT = (-2, -1)
    LEFT_DOWN = (-1, -2)
    LEFT_UP = (-1, 2)
    UP_LEFT = (-2, 1)


all_moves = list(KnightMove)


def solve_knights_tour(n, start_pos):
    visited = [start_pos]
    moves = []

    return tour(n, visited, moves, start_pos)


def tour(n, visited, moves, pos):
    if len(visited) == n * n:
        return moves

    for knight_move in all_moves:
        (row, col) = pos
        (dx, dy) = knight_move.value

        next_row = row + dx
        next_col = col + dy

        next_pos = (next_row, next_col)

        if is_valid(n, visited, next_row, next_col):
            new_visited = visited + [next_pos]
            new_moves = moves + [knight_move]

            result = tour(n, new_visited, new_moves, next_pos)

            if result is not None:
                return result

    return None


def is_valid(n, visited, row, col):
    return 0 <= row < n and 0 <= col < n and (row, col) not in visited


def visualize_tour(n, start_pos, moves):
    """Create visual representation of the knight's tour"""
    pos = start_pos
    positions = [pos]
    for move in moves:
        dx, dy = move.value
        pos = (pos[0] + dx, pos[1] + dy)
        positions.append(pos)

    board = [[-1 for _ in range(n)] for _ in range(n)]
    for i, (row, col) in enumerate(positions):
        board[row][col] = i

    print("\nKnight's Tour (visit order):")
    print("=" * (n * 4 + 1))
    for row in board:
        print("|", end="")
        for cell in row:
            print(f"{cell:3d}", end="|")
        print()
    print("=" * (n * 4 + 1))


if __name__ == "__main__":
    n = 5
    start_pos = (0, 0)
    result = solve_knights_tour(n, start_pos)

    if result:
        visualize_tour(n, start_pos, result)
    else:
        print("No solution found")
