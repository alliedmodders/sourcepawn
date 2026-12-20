#include <shell>

class Player {
    int id;
}

public void main() {
    Player p = new Player();
    Player q = view_as<Player>(p);
    q.id = 4;
    printnum(p.id);
    printnum(q == p ? 1 : 0);

    view_as<Player>(p).id = 7;
    printnum(p.id);
}
